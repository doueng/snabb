//! The digests, MACs and key derivation scripts reach through
//! java.security and javax.crypto (clj/jdk.clj): MessageDigest, Mac with
//! an HMAC, and SecretKeyFactory's PBKDF2, on std.crypto.
//!
//! Streaming MessageDigest and Mac keep their std.crypto state directly inside
//! a GC-managed byte[] ([alg_tag] ++ state_bytes), so updates run in O(1)
//! memory with no heap growth, no handle table, and no native cleanup.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const lib_arr = @import("lib_arr.zig");
const lib_str = @import("lib_str.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.arity;
const Value = value.Value;
const E = err.Error;
const h = std.crypto.hash;
const auth = std.crypto.auth.hmac;

const Alg = enum(u8) { md5, sha1, sha224, sha256, sha384, sha512 };

fn HashType(comptime a: Alg) type {
    return switch (a) {
        .md5 => h.Md5,
        .sha1 => h.Sha1,
        .sha224 => h.sha2.Sha224,
        .sha256 => h.sha2.Sha256,
        .sha384 => h.sha2.Sha384,
        .sha512 => h.sha2.Sha512,
    };
}

fn HmacType(comptime a: Alg) type {
    return switch (a) {
        .md5 => auth.HmacMd5,
        .sha1 => auth.HmacSha1,
        .sha224 => auth.sha2.HmacSha224,
        .sha256 => auth.sha2.HmacSha256,
        .sha384 => auth.sha2.HmacSha384,
        .sha512 => auth.sha2.HmacSha512,
    };
}

/// Compile-time proof that a hash/HMAC state contains only plain data (no
/// pointers), so storing its bytes inside a GC byte[] is always safe.
fn assertPlainData(comptime T: type) void {
    switch (@typeInfo(T)) {
        .int, .float, .bool, .@"enum", .void => {},
        .array => |arr| assertPlainData(arr.child),
        .vector => |vec| assertPlainData(vec.child),
        .@"struct" => |st| inline for (st.field_types) |ft| assertPlainData(ft),
        .@"union" => |un| inline for (un.field_types) |ft| assertPlainData(ft),
        else => @compileError("crypto state type must be plain data: " ++ @typeName(T)),
    }
}

const all_algs = [_]Alg{ .md5, .sha1, .sha224, .sha256, .sha384, .sha512 };

comptime {
    for (all_algs) |a| {
        assertPlainData(HashType(a));
        assertPlainData(HmacType(a));
    }
}

/// A digest name as Java takes it: MD5, SHA-1, SHA1, SHA-256, SHA256 ...,
/// in any case; HMAC names drop their Hmac prefix first.
fn algOf(v: Value, hmac: bool) E!Alg {
    if (!v.is(.string)) return err.throwf(.ClassCastException, "algorithm must be a string", .{});
    var name = str.bytesOf(v);
    if (hmac) {
        if (name.len <= 4 or !std.ascii.eqlIgnoreCase(name[0..4], "hmac")) return unknown(name, hmac);
        name = name[4..];
    }
    var buf: [16]u8 = undefined;
    var n: usize = 0;
    for (name) |c| {
        if (c == '-' or c == '_') continue;
        if (n == buf.len) return unknown(str.bytesOf(v), hmac);
        buf[n] = std.ascii.toUpper(c);
        n += 1;
    }
    const t = buf[0..n];
    const names = [_]struct { n: []const u8, a: Alg }{
        .{ .n = "MD5", .a = .md5 },       .{ .n = "SHA1", .a = .sha1 },     .{ .n = "SHA", .a = .sha1 },
        .{ .n = "SHA224", .a = .sha224 }, .{ .n = "SHA256", .a = .sha256 }, .{ .n = "SHA384", .a = .sha384 },
        .{ .n = "SHA512", .a = .sha512 },
    };
    for (names) |x| if (std.mem.eql(u8, t, x.n)) return x.a;
    return unknown(str.bytesOf(v), hmac);
}

fn unknown(name: []const u8, hmac: bool) E {
    if (hmac) return err.throwf(.NoSuchAlgorithmException, "Algorithm {s} not available", .{name});
    return err.throwf(.NoSuchAlgorithmException, "{s} MessageDigest not available", .{name});
}

fn stateSize(alg: Alg, comptime hmac: bool) usize {
    return switch (alg) {
        inline else => |a| @sizeOf(if (hmac) HmacType(a) else HashType(a)),
    };
}

const StateSlice = struct { alg: Alg, buf: []u8 };

fn stateBuf(v: Value, comptime hmac: bool) E!StateSlice {
    if (!v.is(.array)) return err.throwf(.IllegalArgumentException, "invalid crypto state", .{});
    const arr = v.as(value.Array);
    if (arr.kind != 2) return err.throwf(.IllegalArgumentException, "invalid crypto state", .{});
    const bytes = arr.bytes();
    if (bytes.len < 1) return err.throwf(.IllegalArgumentException, "invalid crypto state", .{});
    const alg: Alg = switch (bytes[0]) {
        0 => .md5,
        1 => .sha1,
        2 => .sha224,
        3 => .sha256,
        4 => .sha384,
        5 => .sha512,
        else => return err.throwf(.IllegalArgumentException, "invalid crypto state", .{}),
    };
    const expected = stateSize(alg, hmac);
    std.debug.assert(bytes.len == 1 + expected);
    if (bytes.len != 1 + expected) return err.throwf(.IllegalArgumentException, "invalid crypto state", .{});
    return .{ .alg = alg, .buf = bytes[1..] };
}

fn allocState(comptime S: type, alg: Alg, initial: S) E!Value {
    const arr = try lib_arr.alloc(.byte, 1 + @sizeOf(S));
    const bytes = arr.bytes();
    std.debug.assert(bytes.len == 1 + @sizeOf(S));
    bytes[0] = @intFromEnum(alg);
    @memcpy(bytes[1..], std.mem.asBytes(&initial));
    return Value.fromObj(arr);
}

fn updateSlice(args: []Value, one_byte: *[1]u8, comptime is_mac: bool) E![]const u8 {
    if (args.len == 2) {
        if (args[1].isFix() or args[1].is(.long) or args[1].is(.bigint)) {
            one_byte[0] = @truncate(@as(u64, @bitCast(try num.toLong(args[1]))));
            return one_byte[0..1];
        }
        return lib_str.bytesArg(args[1]);
    }
    std.debug.assert(args.len == 4);
    const data = try lib_str.bytesArg(args[1]);
    const off = try num.toLong(args[2]);
    const len = try num.toLong(args[3]);
    if (is_mac) {
        if (off < 0 or len < 0) return err.throwf(.IllegalArgumentException, "Bad arguments", .{});
        const uoff: usize = @intCast(off);
        const ulen: usize = @intCast(len);
        if (uoff > data.len or data.len - uoff < ulen) {
            return err.throwf(.IllegalArgumentException, "Bad arguments", .{});
        }
        return data[uoff .. uoff + ulen];
    }
    if (off < 0 or len < 0) {
        return err.throwf(.ArrayIndexOutOfBoundsException, "Range [{d}, {d} + {d}) out of bounds for length {d}", .{ off, off, len, data.len });
    }
    const uoff: usize = @intCast(off);
    const ulen: usize = @intCast(len);
    if (uoff > data.len or data.len - uoff < ulen) {
        return err.throwf(.IllegalArgumentException, "Input buffer too short", .{});
    }
    return data[uoff .. uoff + ulen];
}

fn updateState(comptime S: type, buf: []u8, chunk: []const u8) void {
    std.debug.assert(buf.len == @sizeOf(S));
    var s: S = undefined;
    @memcpy(std.mem.asBytes(&s), buf);
    s.update(chunk);
    @memcpy(buf, std.mem.asBytes(&s));
}

fn resetHashState(comptime H: type, buf: []u8) void {
    std.debug.assert(buf.len == @sizeOf(H));
    const init_state = H.init(.{});
    @memcpy(buf, std.mem.asBytes(&init_state));
}

/// (digest-init* alg): new streaming hash state in a byte[].
fn digestInit(args: []Value) E!Value {
    try arity(args, 1, 1, "digest-init*");
    return switch (try algOf(args[0], false)) {
        inline else => |a| allocState(HashType(a), a, HashType(a).init(.{})),
    };
}

/// (digest-update* state x) or (digest-update* state bytes off len).
fn digestUpdate(args: []Value) E!Value {
    if (args.len != 2 and args.len != 4) {
        return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.impl/digest-update*", .{args.len});
    }
    const st = try stateBuf(args[0], false);
    var one_byte: [1]u8 = undefined;
    const chunk = try updateSlice(args, &one_byte, false);
    switch (st.alg) {
        inline else => |a| updateState(HashType(a), st.buf, chunk),
    }
    return Value.nil;
}

/// (digest-final* state): finish digest, reset state, return digest byte[].
fn digestFinal(args: []Value) E!Value {
    try arity(args, 1, 1, "digest-final*");
    const st = try stateBuf(args[0], false);
    return switch (st.alg) {
        inline else => |a| blk: {
            const H = HashType(a);
            var s: H = undefined;
            @memcpy(std.mem.asBytes(&s), st.buf);
            var out: [H.digest_length]u8 = undefined;
            s.final(&out);
            resetHashState(H, st.buf);
            break :blk lib_str.byteArray(&out);
        },
    };
}

/// (digest-reset* state): reset streaming hash state to initial.
fn digestReset(args: []Value) E!Value {
    try arity(args, 1, 1, "digest-reset*");
    const st = try stateBuf(args[0], false);
    switch (st.alg) {
        inline else => |a| resetHashState(HashType(a), st.buf),
    }
    return Value.nil;
}

fn digestLen(args: []Value) E!Value {
    try arity(args, 1, 1, "digest-length*");
    const n: i64 = switch (try algOf(args[0], false)) {
        inline else => |a| HashType(a).digest_length,
    };
    return Value.makeFix(n);
}

fn hmacLen(args: []Value) E!Value {
    try arity(args, 1, 1, "hmac-length*");
    const n: i64 = switch (try algOf(args[0], true)) {
        inline else => |a| HmacType(a).mac_length,
    };
    return Value.makeFix(n);
}

/// (hmac-init* alg key): new streaming HMAC state in a byte[].
fn hmacInit(args: []Value) E!Value {
    try arity(args, 2, 2, "hmac-init*");
    const key = try lib_str.bytesArg(args[1]);
    return switch (try algOf(args[0], true)) {
        inline else => |a| allocState(HmacType(a), a, HmacType(a).init(key)),
    };
}

/// (hmac-update* state x) or (hmac-update* state bytes off len).
fn hmacUpdate(args: []Value) E!Value {
    if (args.len != 2 and args.len != 4) {
        return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.impl/hmac-update*", .{args.len});
    }
    const st = try stateBuf(args[0], true);
    var one_byte: [1]u8 = undefined;
    const chunk = try updateSlice(args, &one_byte, true);
    switch (st.alg) {
        inline else => |a| updateState(HmacType(a), st.buf, chunk),
    }
    return Value.nil;
}

/// (hmac-final* state): finish HMAC and return tag byte[].
fn hmacFinal(args: []Value) E!Value {
    try arity(args, 1, 1, "hmac-final*");
    const st = try stateBuf(args[0], true);
    return switch (st.alg) {
        inline else => |a| blk: {
            const M = HmacType(a);
            var s: M = undefined;
            @memcpy(std.mem.asBytes(&s), st.buf);
            var out: [M.mac_length]u8 = undefined;
            s.final(&out);
            break :blk lib_str.byteArray(&out);
        },
    };
}

/// (pbkdf2* alg password salt iterations key-bits): PBKDF2 with the HMAC
/// alg names (PBKDF2WithHmacSHA256 ...), the password as UTF-8.
fn pbkdf2F(args: []Value) E!Value {
    try arity(args, 5, 5, "pbkdf2*");
    const pw = try lib_str.bytesArg(args[1]);
    const salt = try lib_str.bytesArg(args[2]);
    const rounds: u32 = @intCast(try num.toLong(args[3]));
    const bits: usize = @intCast(try num.toLong(args[4]));
    const out = (try heap.bytes(bits / 8 + 1))[0 .. bits / 8];
    const pb = std.crypto.pwhash.pbkdf2;
    (switch (try algOf(args[0], true)) {
        inline else => |a| pb(out, pw, salt, rounds, HmacType(a)),
    }) catch return err.throwf(.IllegalArgumentException, "Invalid PBKDF2 parameters", .{});
    return lib_str.byteArray(out);
}

pub const entries = [_]Entry{
    .{ .name = "digest-init*", .f = digestInit, .internal = true },
    .{ .name = "digest-update*", .f = digestUpdate, .internal = true },
    .{ .name = "digest-final*", .f = digestFinal, .internal = true },
    .{ .name = "digest-reset*", .f = digestReset, .internal = true },
    .{ .name = "digest-length*", .f = digestLen, .internal = true },
    .{ .name = "hmac-init*", .f = hmacInit, .internal = true },
    .{ .name = "hmac-update*", .f = hmacUpdate, .internal = true },
    .{ .name = "hmac-final*", .f = hmacFinal, .internal = true },
    .{ .name = "hmac-length*", .f = hmacLen, .internal = true },
    .{ .name = "pbkdf2*", .f = pbkdf2F, .internal = true },
};

test "streaming state round-trip matches one-shot hash and hmac for all algorithms" {
    var msg_buf: [215]u8 = undefined;
    for (&msg_buf, 0..) |*b, i| b.* = @truncate(i * 31 + 7);
    var key_buf: [152]u8 = undefined;
    for (&key_buf, 0..) |*b, i| b.* = @truncate(i * 17 + 3);
    const msg: []const u8 = &msg_buf;
    const key: []const u8 = &key_buf;
    const splits = [_]usize{ 0, 1, 7, 63, 64, 65, 127, 128, msg.len };
    inline for (all_algs) |a| {
        const H = HashType(a);
        var expected_h: [H.digest_length]u8 = undefined;
        H.hash(msg, &expected_h, .{});

        var hbuf: [@sizeOf(H)]u8 = undefined;
        resetHashState(H, &hbuf);
        var prev: usize = 0;
        for (splits) |s| {
            updateState(H, &hbuf, msg[prev..s]);
            prev = s;
        }
        var hs: H = undefined;
        @memcpy(std.mem.asBytes(&hs), &hbuf);
        var got_h: [H.digest_length]u8 = undefined;
        hs.final(&got_h);
        try std.testing.expectEqualSlices(u8, &expected_h, &got_h);

        const M = HmacType(a);
        var expected_m: [M.mac_length]u8 = undefined;
        M.create(&expected_m, msg, key);

        var mbuf: [@sizeOf(M)]u8 = undefined;
        const m_init = M.init(key);
        @memcpy(&mbuf, std.mem.asBytes(&m_init));
        prev = 0;
        for (splits) |s| {
            updateState(M, &mbuf, msg[prev..s]);
            prev = s;
        }
        var ms: M = undefined;
        @memcpy(std.mem.asBytes(&ms), &mbuf);
        var got_m: [M.mac_length]u8 = undefined;
        ms.final(&got_m);
        try std.testing.expectEqualSlices(u8, &expected_m, &got_m);
    }
}
