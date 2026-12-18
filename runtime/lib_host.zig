//! Host value objects: java.util.UUID and java.util.Date (#uuid, #inst).
//! Each is a record of a class of kind 3 whose one field holds the payload,
//! the canonical string for a UUID and epoch milliseconds for a Date, so
//! equality and hashing come from the record machinery.
const std = @import("std");
const sys = @import("sys");
const lib_sim = @import("lib_sim.zig");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const classes = @import("classes.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.arity;
const Value = value.Value;
const E = err.Error;
const B = str.Builder;

pub const kind_host: u8 = 3;

pub var payload_fields: Value = .nil;

pub fn hostClassOf(id: classes.Id) E!*value.Class {
    return hostClass(id);
}

fn hostClass(id: classes.Id) E!*value.Class {
    const c = classes.get(id);
    if (c.kind != kind_host) {
        if (payload_fields == .nil) payload_fields = try coll.vectorFrom(&.{try ns.sym("value")});
        c.kind = kind_host;
        c.fields = payload_fields;
        c.methods = .nil;
    }
    return c;
}

fn make(id: classes.Id, x: Value) E!Value {
    const cls = try hostClass(id);
    const r = try heap.alloc(value.Record, 8);
    r.class = cls;
    r.ext = .nil;
    r.meta = .nil;
    r.len = 1;
    r.fields()[0] = x;
    return Value.fromObj(r);
}

pub fn isHost(v: Value, id: classes.Id) bool {
    return v.is(.record) and v.as(value.Record).class == classes.get(id);
}

pub fn payload(v: Value) Value {
    return v.as(value.Record).fields()[0];
}

// ---------------------------------------------------------------- UUID

fn hexVal(c: u8) ?u8 {
    return switch (c) {
        '0'...'9' => c - '0',
        'a'...'f' => c - 'a' + 10,
        'A'...'F' => c - 'A' + 10,
        else => null,
    };
}

/// A UUID from its 8-4-4-4-12 text, or null when it is not one.
pub fn parseUuid(s: []const u8) E!?Value {
    if (s.len != 36) return null;
    var out: [36]u8 = undefined;
    for (s, 0..) |c, i| {
        if (i == 8 or i == 13 or i == 18 or i == 23) {
            if (c != '-') return null;
            out[i] = '-';
            continue;
        }
        _ = hexVal(c) orelse return null;
        out[i] = std.ascii.toLower(c);
    }
    return try make(.UUID, try str.fromBytes(&out));
}

pub fn randomUuid() E!Value {
    var bytes: [16]u8 = undefined;
    if (lib_sim.isActive()) {
        lib_sim.randUuidBytes(&bytes);
    } else {
        sys.io().random(&bytes);
    }
    bytes[6] = (bytes[6] & 0x0f) | 0x40;
    bytes[8] = (bytes[8] & 0x3f) | 0x80;
    return uuidOfBytes(bytes);
}

/// (java.util.UUID. msb lsb): the UUID of those 128 bits, as given.
pub fn newUuid(args: []Value) E!Value {
    if (args.len != 2) return err.throwf(.IllegalArgumentException, "No matching ctor found for class java.util.UUID", .{});
    var bytes: [16]u8 = undefined;
    std.mem.writeInt(i64, bytes[0..8], try num.toLong(args[0]), .big);
    std.mem.writeInt(i64, bytes[8..16], try num.toLong(args[1]), .big);
    return uuidOfBytes(bytes);
}

fn uuidOfBytes(bytes: [16]u8) E!Value {
    var out: [36]u8 = undefined;
    const hex = "0123456789abcdef";
    var k: usize = 0;
    for (bytes, 0..) |b, i| {
        if (i == 4 or i == 6 or i == 8 or i == 10) {
            out[k] = '-';
            k += 1;
        }
        out[k] = hex[b >> 4];
        out[k + 1] = hex[b & 15];
        k += 2;
    }
    return make(.UUID, try str.fromBytes(&out));
}

// ---------------------------------------------------------------- Date

const Civil = struct { y: i64, m: u32, d: u32 };

/// Days since 1970-01-01 of a proleptic Gregorian date (Howard Hinnant's).
fn daysFromCivil(y0: i64, m: u32, d: u32) i64 {
    const y = if (m <= 2) y0 - 1 else y0;
    const era = @divFloor(y, 400);
    const yoe = y - era * 400;
    const mp: i64 = @intCast((m + 9) % 12);
    const doy = @divFloor(153 * mp + 2, 5) + @as(i64, d) - 1;
    const doe = yoe * 365 + @divFloor(yoe, 4) - @divFloor(yoe, 100) + doy;
    return era * 146097 + doe - 719468;
}

fn civilFromDays(z0: i64) Civil {
    const z = z0 + 719468;
    const era = @divFloor(z, 146097);
    const doe = z - era * 146097;
    const yoe = @divFloor(doe - @divFloor(doe, 1460) + @divFloor(doe, 36524) - @divFloor(doe, 146096), 365);
    const y = yoe + era * 400;
    const doy = doe - (365 * yoe + @divFloor(yoe, 4) - @divFloor(yoe, 100));
    const mp = @divFloor(5 * doy + 2, 153);
    const d: u32 = @intCast(doy - @divFloor(153 * mp + 2, 5) + 1);
    const m: u32 = @intCast(if (mp < 10) mp + 3 else mp - 9);
    return .{ .y = if (m <= 2) y + 1 else y, .m = m, .d = d };
}

fn digits(s: []const u8, at: *usize, n: usize) ?u32 {
    if (at.* + n > s.len) return null;
    var v: u32 = 0;
    for (s[at.* .. at.* + n]) |c| {
        if (c < '0' or c > '9') return null;
        v = v * 10 + (c - '0');
    }
    at.* += n;
    return v;
}

/// Milliseconds of an RFC 3339 timestamp as #inst reads it: a year, then
/// optional -MM, -DD, THH:mm, :ss, .fraction and Z or an offset.
pub fn parseInst(s: []const u8) ?i64 {
    var i: usize = 0;
    const y = digits(s, &i, 4) orelse return null;
    var mo: u32 = 1;
    var d: u32 = 1;
    var h: u32 = 0;
    var mi: u32 = 0;
    var sec: u32 = 0;
    var ms: u32 = 0;
    var off: i64 = 0;
    if (i < s.len and s[i] == '-') {
        i += 1;
        mo = digits(s, &i, 2) orelse return null;
        if (i < s.len and s[i] == '-') {
            i += 1;
            d = digits(s, &i, 2) orelse return null;
            if (i < s.len and s[i] == 'T') {
                i += 1;
                h = digits(s, &i, 2) orelse return null;
                if (i >= s.len or s[i] != ':') return null;
                i += 1;
                mi = digits(s, &i, 2) orelse return null;
                if (i < s.len and s[i] == ':') {
                    i += 1;
                    sec = digits(s, &i, 2) orelse return null;
                    if (i < s.len and s[i] == '.') {
                        i += 1;
                        var n: u32 = 0;
                        var scale: u32 = 100;
                        while (i < s.len and s[i] >= '0' and s[i] <= '9') : (i += 1) {
                            n += (s[i] - '0') * scale;
                            scale /= 10;
                        }
                        ms = n;
                    }
                }
                if (i < s.len and (s[i] == 'Z' or s[i] == 'z')) {
                    i += 1;
                } else if (i < s.len and (s[i] == '+' or s[i] == '-')) {
                    const sign: i64 = if (s[i] == '-') -1 else 1;
                    i += 1;
                    const oh = digits(s, &i, 2) orelse return null;
                    if (i >= s.len or s[i] != ':') return null;
                    i += 1;
                    const om = digits(s, &i, 2) orelse return null;
                    off = sign * (@as(i64, oh) * 60 + om);
                }
            }
        }
    }
    if (i != s.len or mo < 1 or mo > 12 or d < 1 or d > 31 or h > 23 or mi > 59 or sec > 60) return null;
    const days = daysFromCivil(y, mo, d);
    return ((days * 24 + h) * 60 + mi - off) * 60_000 + @as(i64, sec) * 1000 + ms;
}

pub fn makeDate(ms: i64) E!Value {
    return make(.Date, try num.makeLong(ms));
}

const Parts = struct { c: Civil, h: u32, mi: u32, s: u32, ms: u32, wday: u32 };

fn parts(millis: i64) Parts {
    const days = @divFloor(millis, 86_400_000);
    const rem: u64 = @intCast(millis - days * 86_400_000);
    return .{
        .c = civilFromDays(days),
        .h = @intCast(rem / 3_600_000),
        .mi = @intCast(rem / 60_000 % 60),
        .s = @intCast(rem / 1000 % 60),
        .ms = @intCast(rem % 1000),
        .wday = @intCast(@mod(days + 4, 7)),
    };
}

/// #inst "2020-01-02T03:04:05.123-00:00"
pub fn printInst(b: *B, millis: i64) E!void {
    const p = parts(millis);
    try b.print("#inst \"{d:0>4}-{d:0>2}-{d:0>2}T{d:0>2}:{d:0>2}:{d:0>2}.{d:0>3}-00:00\"", .{ @as(u64, @intCast(p.c.y)), p.c.m, p.c.d, p.h, p.mi, p.s, p.ms });
}

/// Date.toString in GMT: Wed Jan 01 00:00:00 GMT 2020
pub fn dateString(b: *B, millis: i64) E!void {
    const p = parts(millis);
    const days = [_][]const u8{ "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" };
    const months = [_][]const u8{ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" };
    try b.print("{s} {s} {d:0>2} {d:0>2}:{d:0>2}:{d:0>2} GMT {d}", .{ days[p.wday], months[p.c.m - 1], p.c.d, p.h, p.mi, p.s, p.c.y });
}

/// pr of a host object; false when v is not one.
// ---------------------------------------------------------------- tagged literals

pub var tagged_fields: Value = .nil;

/// (tagged-literal tag form): a host record with fields tag and form, so
/// (:tag x) and (:form x) work; it prints as #tag form.
fn taggedLiteralF(args: []Value) E!Value {
    try arity(args, 2, 2, "tagged-literal");
    const c = classes.get(.TaggedLiteral);
    if (c.kind != kind_host) {
        if (tagged_fields == .nil) tagged_fields = try coll.vectorFrom(&.{ try ns.sym("tag"), try ns.sym("form") });
        c.kind = kind_host;
        c.fields = tagged_fields;
        c.methods = .nil;
    }
    const r = try heap.alloc(value.Record, 16);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = 2;
    r.fields()[0] = args[0];
    r.fields()[1] = args[1];
    return Value.fromObj(r);
}

pub var conditional_fields: Value = .nil;

/// (reader-conditional form splicing?): a host record with fields form and
/// splicing?; it prints as #?form, or #?@form when splicing.
fn readerConditionalF(args: []Value) E!Value {
    try arity(args, 2, 2, "reader-conditional");
    // splicing? is a Boolean that Java unboxes
    if (args[1] == .nil) return err.throwValue(try err.make(.NullPointerException, .nil, .nil, .nil));
    const c = classes.get(.ReaderConditional);
    if (c.kind != kind_host) {
        if (conditional_fields == .nil) conditional_fields = try coll.vectorFrom(&.{ try ns.sym("form"), try ns.sym("splicing?") });
        c.kind = kind_host;
        c.fields = conditional_fields;
        c.methods = .nil;
    }
    const r = try heap.alloc(value.Record, 16);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = 2;
    r.fields()[0] = args[0];
    r.fields()[1] = Value.bool_(args[1].truthy());
    return Value.fromObj(r);
}

fn readerConditionalP(args: []Value) E!Value {
    try arity(args, 1, 1, "reader-conditional?");
    return Value.bool_(isHost(args[0], .ReaderConditional));
}

fn taggedLiteralP(args: []Value) E!Value {
    try arity(args, 1, 1, "tagged-literal?");
    return Value.bool_(isHost(args[0], .TaggedLiteral));
}

pub fn pr(b: *B, v: Value) E!bool {
    if (isHost(v, .ReaderConditional)) {
        try b.append(if (v.as(value.Record).fields()[1].truthy()) "#?@" else "#?");
        try @import("printer.zig").prStr(b, v.as(value.Record).fields()[0], true);
        return true;
    }
    if (isHost(v, .TaggedLiteral)) {
        const printer = @import("printer.zig");
        try b.byte('#');
        try printer.prStr(b, v.as(value.Record).fields()[0], true);
        try b.byte(' ');
        try printer.prStr(b, v.as(value.Record).fields()[1], true);
        return true;
    }
    if (@import("lib_io.zig").isReader(v)) {
        const name = v.as(value.Record).class.name.as(value.Str).bytes();
        const id = @intFromPtr(v.obj()) >> 3 & 0xffffffff;
        try b.print("#object[{s} 0x{x} \"{s}@{x}\"]", .{ name, id, name, id });
        return true;
    }
    if (isHost(v, .UUID)) {
        try b.append("#uuid \"");
        try b.append(str.bytesOf(payload(v)));
        try b.byte('"');
        return true;
    }
    if (isHost(v, .Date)) {
        try printInst(b, num.longOf(payload(v)));
        return true;
    }
    return false;
}

/// str of a host object; false when v is not one.
pub fn strOf(b: *B, v: Value) E!bool {
    if (isHost(v, .UUID)) {
        try b.append(str.bytesOf(payload(v)));
        return true;
    }
    if (isHost(v, .Date)) {
        try dateString(b, num.longOf(payload(v)));
        return true;
    }
    return false;
}

// ---------------------------------------------------------------- natives

fn randomUuidF(args: []Value) E!Value {
    try arity(args, 0, 0, "random-uuid");
    return randomUuid();
}

fn parseUuidF(args: []Value) E!Value {
    try arity(args, 1, 1, "parse-uuid");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "Expected string, got: {s}", .{"non-string"});
    return (try parseUuid(str.bytesOf(args[0]))) orelse .nil;
}

/// UUID/fromString: like parse-uuid but an invalid string is an error.
fn uuidFromString(args: []Value) E!Value {
    try arity(args, 1, 1, "UUID/fromString");
    const s = str.bytesOf(args[0]);
    return (try parseUuid(s)) orelse err.throwf(.IllegalArgumentException, "Invalid UUID string: {s}", .{s});
}

fn uuidP(args: []Value) E!Value {
    try arity(args, 1, 1, "uuid?");
    return Value.bool_(isHost(args[0], .UUID));
}

fn instMs(args: []Value) E!Value {
    try arity(args, 1, 1, "inst-ms");
    if (!isHost(args[0], .Date)) return err.throwf(.IllegalArgumentException, "No implementation of method: :inst-ms* of protocol: #'clojure.core/Inst found for class: {s}", .{"?"});
    return payload(args[0]);
}

/// (java.util.Date.) or (java.util.Date. ms)
pub fn newDate(args: []Value) E!Value {
    if (args.len == 0) return makeDate(sys.milliTimestamp());
    return makeDate(try num.toLong(args[0]));
}

/// The tagged literal reader for #uuid and #inst; null for other tags.
pub fn readTagged(tag: []const u8, form: Value) E!?Value {
    if (std.mem.eql(u8, tag, "uuid")) {
        if (!form.is(.string)) return err.throwf(.RuntimeException, "UUID literal expects a string as its representation.", .{});
        return (try parseUuid(str.bytesOf(form))) orelse err.throwf(.IllegalArgumentException, "Invalid UUID string: {s}", .{str.bytesOf(form)});
    }
    if (std.mem.eql(u8, tag, "inst")) {
        if (!form.is(.string)) return err.throwf(.RuntimeException, "Instance literal expects a string for its timestamp.", .{});
        const ms = parseInst(str.bytesOf(form)) orelse return err.throwf(.RuntimeException, "Unrecognized date/time syntax: {s}", .{str.bytesOf(form)});
        return try makeDate(ms);
    }
    return null;
}

/// (random-bytes* n): n bytes from the kernel's CSPRNG, for SecureRandom.
fn randomBytes(args: []Value) E!Value {
    try arity(args, 1, 1, "random-bytes*");
    const n = try num.toLong(args[0]);
    if (n < 0 or n > 1 << 20) return err.throwf(.IllegalArgumentException, "random-bytes* of {d}: 0 to 1 MB", .{n});
    const a = try heap.alloc(value.Array, @as(usize, @intCast(n)));
    a.kind = 2;
    a.len = @intCast(n);
    if (lib_sim.isActive()) {
        lib_sim.randCryptoBytes(a.bytes());
    } else {
        sys.io().random(a.bytes());
    }
    return Value.fromObj(a);
}

pub const entries = [_]Entry{
    .{ .name = "random-bytes*", .f = randomBytes, .internal = true },
    .{ .name = "random-uuid", .f = randomUuidF },
    .{ .name = "parse-uuid", .f = parseUuidF },
    .{ .name = "uuid?", .f = uuidP },
    .{ .name = "date-ms*", .f = instMs, .internal = true },
    .{ .name = "tagged-literal", .f = taggedLiteralF },
    .{ .name = "tagged-literal?", .f = taggedLiteralP },
    .{ .name = "reader-conditional", .f = readerConditionalF },
    .{ .name = "reader-conditional?", .f = readerConditionalP },
    .{ .name = "uuid-from-string*", .f = uuidFromString, .internal = true },
    .{ .name = "new-date*", .f = newDate, .internal = true },
};
