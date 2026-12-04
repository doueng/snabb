//! The clock and time zones behind java.time (clj/time.clj): the wall
//! clock to the microsecond, and a zone's UTC offset and abbreviation at
//! an instant, read by musl from the zone's TZif file.
const std = @import("std");
const sys = @import("sys.zig");
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const Entry = @import("builtins.zig").Entry;
const arity = @import("builtins.zig").arity;
const Value = value.Value;
const E = err.Error;

/// musl's struct tm.
const Tm = extern struct {
    sec: c_int,
    min: c_int,
    hour: c_int,
    mday: c_int,
    mon: c_int,
    year: c_int,
    wday: c_int,
    yday: c_int,
    isdst: c_int,
    gmtoff: c_long,
    zone: ?[*:0]const u8,
};

extern "c" fn localtime_r(t: *const i64, tm: *Tm) ?*Tm;
extern "c" fn tzset() void;
extern "c" fn setenv(name: [*:0]const u8, val: [*:0]const u8, overwrite: c_int) c_int;
extern "c" fn unsetenv(name: [*:0]const u8) c_int;

/// (time-now*): [epoch-second nano], the nano to the microsecond as Java's.
fn timeNow(args: []Value) E!Value {
    try arity(args, 0, 0, "time-now*");
    const ns_now = sys.nanoTimestamp();
    const sec: i64 = @intCast(@divFloor(ns_now, std.time.ns_per_s));
    const nano: i64 = @intCast(@mod(ns_now, std.time.ns_per_s));
    return coll.vectorFrom(&.{ try num.makeLong(sec), try num.makeLong(nano - @mod(nano, 1000)) });
}

/// The directory of the zone files: TZDIR, else the one /etc/localtime
/// points into, else /usr/share/zoneinfo.
fn zoneDir(buf: []u8) []const u8 {
    if (sys.getenv("TZDIR")) |d| return d;
    var link: [std.fs.max_path_bytes]u8 = undefined;
    if (std.Io.Dir.realPathFileAbsolute(sys.io(), "/etc/localtime", &link)) |len| {
        const p = link[0..len];
        if (std.mem.indexOf(u8, p, "/zoneinfo/")) |i| {
            const n = i + "/zoneinfo".len;
            if (n <= buf.len) {
                @memcpy(buf[0..n], p[0..n]);
                return buf[0..n];
            }
        }
    } else |_| {}
    return "/usr/share/zoneinfo";
}

/// (tz-offset* "Europe/London" epoch-second): [offset-seconds abbreviation],
/// or nil when there is no such zone.
fn tzOffset(args: []Value) E!Value {
    try arity(args, 2, 2, "tz-offset*");
    const id = str.bytesOf(args[0]);
    if (id.len == 0 or id[0] == '/' or std.mem.indexOf(u8, id, "..") != null) return .nil;
    var dir_buf: [std.fs.max_path_bytes]u8 = undefined;
    const dir = zoneDir(&dir_buf);
    var tz: [std.fs.max_path_bytes + 2]u8 = undefined;
    const spec = std.fmt.bufPrintSentinel(&tz, ":{s}/{s}", .{ dir, id }, 0) catch return .nil;
    std.Io.Dir.cwd().access(sys.io(), spec[1..], .{}) catch return .nil;
    // TZ names the zone for localtime_r; the script's TZ comes back after.
    var saved: [std.fs.max_path_bytes + 1]u8 = undefined;
    const prev: ?[:0]const u8 = if (sys.getenv("TZ")) |p| (std.fmt.bufPrintSentinel(&saved, "{s}", .{p}, 0) catch null) else null;
    defer {
        if (prev) |p| _ = setenv("TZ", p.ptr, 1) else _ = unsetenv("TZ");
        tzset();
    }
    _ = setenv("TZ", spec.ptr, 1);
    tzset();
    const t: i64 = try num.toLong(args[1]);
    var tm: Tm = undefined;
    if (localtime_r(&t, &tm) == null) return .nil;
    const abbr: Value = if (tm.zone) |z| try str.fromBytes(std.mem.span(z)) else .nil;
    return coll.vectorFrom(&.{ try num.makeLong(tm.gmtoff), abbr });
}

/// (tz-default*): the system's zone id: TZ, else where /etc/localtime
/// points, else UTC.
fn tzDefault(args: []Value) E!Value {
    try arity(args, 0, 0, "tz-default*");
    if (sys.getenv("TZ")) |t| {
        const id = if (t.len > 0 and t[0] == ':') t[1..] else t;
        if (id.len > 0 and id[0] != '/') return str.fromBytes(id);
    }
    var link: [std.fs.max_path_bytes]u8 = undefined;
    if (std.Io.Dir.realPathFileAbsolute(sys.io(), "/etc/localtime", &link)) |len| {
        const p = link[0..len];
        if (std.mem.indexOf(u8, p, "/zoneinfo/")) |i| return str.fromBytes(p[i + "/zoneinfo/".len ..]);
    } else |_| {}
    return str.fromBytes("UTC");
}

pub const entries = [_]Entry{
    .{ .name = "time-now*", .f = timeNow, .internal = true },
    .{ .name = "tz-offset*", .f = tzOffset, .internal = true },
    .{ .name = "tz-default*", .f = tzDefault, .internal = true },
};
