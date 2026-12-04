//! java.util.zip's streams (clj/jdk.clj) on whole byte arrays, with zlib
//! (build.zig, addZlib) as Java's own Inflater and Deflater are: inflate
//! gives Java's results and messages, deflate at Java's default level gives
//! the bytes Java's Deflater and GZIPOutputStream write. Not Zig 0.15's
//! flate decompressor: a fixed-Huffman block whose match crosses its
//! window's end panics there (reached unreachable code), which some web
//! servers' gzip responses do (T316: Ashby's job boards).
const std = @import("std");
const value = @import("value.zig");
const err = @import("err.zig");
const lib_str = @import("lib_str.zig");
const limits = @import("limits.zig");
const ns = @import("ns.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;
const z = @cImport(@cInclude("zlib.h"));

const gpa = std.heap.page_allocator;

fn arity(args: []Value, n: usize, name: []const u8) E!void {
    if (args.len != n) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: fastbb.impl/{s}", .{ args.len, name });
}

pub const Container = enum { gzip, zlib, raw };

fn container(v: Value) E!Container {
    if (v.is(.keyword)) {
        const n = ns.symName(Value.fromObj(v.as(value.Keyword).sym));
        if (std.mem.eql(u8, n, "gzip")) return .gzip;
        if (std.mem.eql(u8, n, "zlib")) return .zlib;
        if (std.mem.eql(u8, n, "raw")) return .raw;
    }
    return err.throwf(.IllegalArgumentException, "container must be :gzip, :zlib or :raw", .{});
}

/// Why an inflate failed, as Java reports it: an EOFException with or
/// without a message, or a ZipException with zlib's.
pub const Fail = union(enum) {
    eof: ?[]const u8,
    zip: []const u8,
    too_long,
    oom,
};

const unexpected_end = "Unexpected end of ZLIB input stream";

/// Inflates the one zlib (bits 15) or raw (bits -15) stream at input[pos..]
/// onto out, as Java's Inflater does, and moves pos past it; bytes after
/// the stream's end are left, as InflaterInputStream leaves them.
fn zinflate(input: []const u8, pos: *usize, bits: c_int, out: *std.ArrayList(u8), fail: *Fail) error{Failed}!void {
    var s = std.mem.zeroes(z.z_stream);
    if (z.inflateInit2(&s, bits) != z.Z_OK) {
        fail.* = .oom;
        return error.Failed;
    }
    defer _ = z.inflateEnd(&s);
    const rest = input[pos.*..];
    var fed: usize = 0;
    defer pos.* += fed - s.avail_in;
    while (true) {
        if (s.avail_in == 0 and fed < rest.len) {
            const n = @min(rest.len - fed, std.math.maxInt(u32));
            s.next_in = @constCast(rest[fed..].ptr);
            s.avail_in = @intCast(n);
            fed += n;
        }
        out.ensureUnusedCapacity(gpa, 64 << 10) catch {
            fail.* = .oom;
            return error.Failed;
        };
        const room = out.unusedCapacitySlice();
        const avail: c_uint = @intCast(@min(room.len, std.math.maxInt(u32)));
        s.next_out = room.ptr;
        s.avail_out = avail;
        const rc = z.inflate(&s, z.Z_NO_FLUSH);
        out.items.len += avail - s.avail_out;
        if (out.items.len > limits.http_body_max) {
            fail.* = .too_long;
            return error.Failed;
        }
        switch (rc) {
            z.Z_STREAM_END => return,
            z.Z_OK => {},
            // No progress: output has room, so the input ran out.
            z.Z_BUF_ERROR => if (s.avail_in == 0 and fed == rest.len) {
                fail.* = .{ .eof = unexpected_end };
                return error.Failed;
            },
            // Java's InflaterInputStream ends where a dictionary is wanted.
            z.Z_NEED_DICT => return,
            z.Z_MEM_ERROR => {
                fail.* = .oom;
                return error.Failed;
            },
            else => {
                fail.* = .{ .zip = if (s.msg != null) std.mem.span(s.msg) else "Invalid ZLIB data format" };
                return error.Failed;
            },
        }
    }
}

/// Moves pos past the gzip member header at input[pos..], checked as
/// GZIPInputStream's readHeader checks it.
fn gzipHeader(input: []const u8, pos: *usize, fail: *Fail) error{Failed}!void {
    const h = input[pos.*..];
    const eof: Fail = .{ .eof = null };
    if (h.len < 2) {
        fail.* = eof;
        return error.Failed;
    }
    if (h[0] != 0x1f or h[1] != 0x8b) {
        fail.* = .{ .zip = "Not in GZIP format" };
        return error.Failed;
    }
    if (h.len < 3) {
        fail.* = eof;
        return error.Failed;
    }
    if (h[2] != 8) {
        fail.* = .{ .zip = "Unsupported compression method" };
        return error.Failed;
    }
    if (h.len < 10) {
        fail.* = eof;
        return error.Failed;
    }
    const flg = h[3];
    var i: usize = 10;
    if (flg & 4 != 0) { // FEXTRA
        if (h.len < i + 2) {
            fail.* = eof;
            return error.Failed;
        }
        i += 2 + @as(usize, std.mem.readInt(u16, h[i..][0..2], .little));
        if (h.len < i) {
            fail.* = eof;
            return error.Failed;
        }
    }
    inline for (.{ 8, 16 }) |bit| { // FNAME, FCOMMENT: zero-terminated
        if (flg & bit != 0) {
            const nul = std.mem.indexOfScalarPos(u8, h, i, 0) orelse {
                fail.* = eof;
                return error.Failed;
            };
            i = nul + 1;
        }
    }
    if (flg & 2 != 0) { // FHCRC
        if (h.len < i + 2) {
            fail.* = eof;
            return error.Failed;
        }
        if (@as(u16, @truncate(std.hash.Crc32.hash(h[0..i]))) != std.mem.readInt(u16, h[i..][0..2], .little)) {
            fail.* = .{ .zip = "Corrupt GZIP header" };
            return error.Failed;
        }
        i += 2;
    }
    pos.* += i;
}

/// Inflates input, framed as c, onto out with Java's semantics: a gzip
/// stream's later members are read too, and bytes after its last member
/// that are no member's header are ignored.
pub fn inflateInto(input: []const u8, c: Container, out: *std.ArrayList(u8), fail: *Fail) error{Failed}!void {
    var pos: usize = 0;
    switch (c) {
        .zlib => return zinflate(input, &pos, 15, out, fail),
        .raw => return zinflate(input, &pos, -15, out, fail),
        .gzip => {},
    }
    try gzipHeader(input, &pos, fail);
    while (true) {
        const start = out.items.len;
        try zinflate(input, &pos, -15, out, fail);
        if (input.len - pos < 8) {
            fail.* = .{ .eof = null };
            return error.Failed;
        }
        const t = input[pos..][0..8];
        const data = out.items[start..];
        if (std.mem.readInt(u32, t[0..4], .little) != std.hash.Crc32.hash(data) or
            std.mem.readInt(u32, t[4..8], .little) != @as(u32, @truncate(data.len)))
        {
            fail.* = .{ .zip = "Corrupt GZIP trailer" };
            return error.Failed;
        }
        pos += 8;
        if (pos == input.len) return;
        var next = pos;
        var ignored: Fail = undefined;
        gzipHeader(input, &next, &ignored) catch return;
        pos = next;
    }
}

/// (zip-inflate* bytes container) -> the inflated bytes; ZipException on
/// bad data, EOFException when it ends early, with Java's messages.
fn inflate(args: []Value) E!Value {
    try arity(args, 2, "zip-inflate*");
    const input = try lib_str.bytesArg(args[0]);
    const c = try container(args[1]);
    var out = std.ArrayList(u8).empty;
    defer out.deinit(gpa);
    var fail: Fail = undefined;
    inflateInto(input, c, &out, &fail) catch return switch (fail) {
        .eof => |m| if (m) |s| err.throwf(.EOFException, "{s}", .{s}) else err.throwf(.EOFException, "", .{}),
        .zip => |m| err.throwf(.ZipException, "{s}", .{m}),
        .too_long => err.throwf(.ZipException, "inflated data over limits.http_body_max", .{}),
        .oom => err.throwf(.OutOfMemoryError, "inflate", .{}),
    };
    return lib_str.byteArray(out.items);
}

/// Raw deflate of input (zlib framing too when zlib_frame), as Java's
/// Deflater at DEFAULT_COMPRESSION.
fn zdeflate(input: []const u8, zlib_frame: bool, out: *std.ArrayList(u8)) E!void {
    var s = std.mem.zeroes(z.z_stream);
    const bits: c_int = if (zlib_frame) 15 else -15;
    if (z.deflateInit2(&s, z.Z_DEFAULT_COMPRESSION, z.Z_DEFLATED, bits, 8, z.Z_DEFAULT_STRATEGY) != z.Z_OK)
        return err.throwf(.OutOfMemoryError, "deflate", .{});
    defer _ = z.deflateEnd(&s);
    const bound = z.deflateBound(&s, @intCast(input.len));
    const start = out.items.len;
    out.ensureUnusedCapacity(gpa, bound) catch return err.throwf(.OutOfMemoryError, "deflate", .{});
    s.next_in = @constCast(input.ptr);
    s.avail_in = @intCast(input.len);
    s.next_out = out.unusedCapacitySlice().ptr;
    s.avail_out = @intCast(bound);
    if (z.deflate(&s, z.Z_FINISH) != z.Z_STREAM_END) return err.throwf(.ZipException, "deflate did not finish", .{});
    out.items.len = start + s.total_out;
}

/// (zip-deflate* bytes container) -> the bytes deflated, framed as gzip,
/// zlib or raw.
fn deflate(args: []Value) E!Value {
    try arity(args, 2, "zip-deflate*");
    const input = try lib_str.bytesArg(args[0]);
    const c = try container(args[1]);
    var out = std.ArrayList(u8).empty;
    defer out.deinit(gpa);
    const a = &out;
    const put = struct {
        fn f(l: *std.ArrayList(u8), b: []const u8) E!void {
            l.appendSlice(gpa, b) catch return err.throwf(.OutOfMemoryError, "deflate", .{});
        }
    }.f;
    switch (c) {
        // GZIPOutputStream's header: no name, no mtime, OS 255 (unknown).
        .gzip => try put(a, &.{ 0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 0xff }),
        .zlib, .raw => {},
    }
    try zdeflate(input, c == .zlib, a);
    switch (c) {
        .gzip => {
            var t: [8]u8 = undefined;
            std.mem.writeInt(u32, t[0..4], std.hash.Crc32.hash(input), .little);
            std.mem.writeInt(u32, t[4..8], @truncate(input.len), .little);
            try put(a, &t);
        },
        .zlib, .raw => {},
    }
    return lib_str.byteArray(out.items);
}

/// (zip-crc32* crc bytes off len) -> crc, a CRC-32 value as
/// java.util.zip.CRC32's getValue, continued over len bytes of bytes from off.
fn crc32(args: []Value) E!Value {
    try arity(args, 4, "zip-crc32*");
    const seed = try @import("num.zig").toLong(args[0]);
    const bs = try lib_str.bytesArg(args[1]);
    const off = try @import("num.zig").toLong(args[2]);
    const len = try @import("num.zig").toLong(args[3]);
    if (off < 0 or len < 0 or off + len > bs.len) return err.throwf(.IndexOutOfBoundsException, "off {d} len {d} of {d}", .{ off, len, bs.len });
    var c = std.hash.Crc32{ .crc = ~@as(u32, @truncate(@as(u64, @bitCast(seed)))) };
    c.update(bs[@intCast(off)..@intCast(off + len)]);
    return @import("num.zig").makeLong(c.final());
}

pub const entries = [_]Entry{
    .{ .name = "zip-inflate*", .f = inflate, .internal = true },
    .{ .name = "zip-deflate*", .f = deflate, .internal = true },
    .{ .name = "zip-crc32*", .f = crc32, .internal = true },
};
