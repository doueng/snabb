//! The clock and time zones behind java.time (clj/time.clj): the wall
//! clock to the microsecond, and a zone's UTC offset and abbreviation at
//! an instant, parsed directly from TZif (v1/v2/v3) zoneinfo files in pure Zig.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const Entry = @import("builtins.zig").Entry;
const arity = @import("builtins.zig").arity;
const Value = value.Value;
const E = err.Error;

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

// ---------------------------------------------------------------- TZif parser

const TzResult = struct {
    gmtoff: i64,
    abbr: []const u8,
};

fn readBe32(b: []const u8) u32 {
    return std.mem.readInt(u32, b[0..4], .big);
}

fn readBeI32(b: []const u8) i32 {
    return std.mem.readInt(i32, b[0..4], .big);
}

fn readBeI64(b: []const u8) i64 {
    return std.mem.readInt(i64, b[0..8], .big);
}

fn abbrAt(chars: []const u8, idx: usize) []const u8 {
    if (idx >= chars.len) return "";
    const end = std.mem.indexOfScalarPos(u8, chars, idx, 0) orelse chars.len;
    return chars[idx..end];
}

fn isLeapYear(y: i64) bool {
    return (@mod(y, 4) == 0 and @mod(y, 100) != 0) or @mod(y, 400) == 0;
}

/// Howard Hinnant's civil_from_days: days since 1970-01-01 -> year.
fn yearFromEpochDays(z_in: i64) i64 {
    const z = z_in + 719468;
    const era = @divFloor(z, 146097);
    const doe: u64 = @intCast(z - era * 146097);
    const yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365;
    const y = @as(i64, @intCast(yoe)) + era * 400;
    const doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    const mp = (5 * doy + 2) / 153;
    const m = if (mp < 10) mp + 3 else mp - 9;
    return y + @as(i64, @intFromBool(m <= 2));
}

/// Days since 1970-01-01 for YYYY-01-01.
fn epochDaysOfYearStart(y_in: i64) i64 {
    const y = y_in - 1;
    const era = @divFloor(y, 400);
    const yoe: i64 = y - era * 400;
    const doy: i64 = 306; // Jan 1 when m=1 is month 11 of previous civil year
    const doe = yoe * 365 + @divFloor(yoe, 4) - @divFloor(yoe, 100) + doy;
    return era * 146097 + doe - 719468;
}

/// Day of week (0=Sunday..6=Saturday) for days since 1970-01-01 (Thursday=4).
fn dowFromEpochDays(days: i64) u32 {
    return @intCast(@mod(days + 4, 7));
}

const PosixParser = struct {
    s: []const u8,
    i: usize = 0,

    fn parseName(self: *PosixParser) ?[]const u8 {
        if (self.i >= self.s.len) return null;
        if (self.s[self.i] == '<') {
            self.i += 1;
            const start = self.i;
            while (self.i < self.s.len and self.s[self.i] != '>') self.i += 1;
            if (self.i >= self.s.len) return null;
            const out = self.s[start..self.i];
            self.i += 1;
            return out;
        }
        const start = self.i;
        while (self.i < self.s.len) {
            const c = self.s[self.i];
            if ((c >= 'A' and c <= 'Z') or (c >= 'a' and c <= 'z')) {
                self.i += 1;
            } else break;
        }
        if (self.i == start) return null;
        return self.s[start..self.i];
    }

    fn parseUint(self: *PosixParser) ?i64 {
        const start = self.i;
        var v: i64 = 0;
        while (self.i < self.s.len and std.ascii.isDigit(self.s[self.i])) : (self.i += 1) {
            v = v * 10 + (self.s[self.i] - '0');
        }
        if (self.i == start) return null;
        return v;
    }

    /// Parses `[+|-]hh[:mm[:ss]]` in seconds.
    fn parseHms(self: *PosixParser) ?i64 {
        var sign: i64 = 1;
        if (self.i < self.s.len and (self.s[self.i] == '+' or self.s[self.i] == '-')) {
            if (self.s[self.i] == '-') sign = -1;
            self.i += 1;
        }
        const h = self.parseUint() orelse return null;
        var m: i64 = 0;
        var sec: i64 = 0;
        if (self.i < self.s.len and self.s[self.i] == ':') {
            self.i += 1;
            m = self.parseUint() orelse return null;
            if (self.i < self.s.len and self.s[self.i] == ':') {
                self.i += 1;
                sec = self.parseUint() orelse return null;
            }
        }
        return sign * (h * 3600 + m * 60 + sec);
    }

    const Rule = struct {
        kind: enum { mwd, julian1, julian0 },
        a: u32, // month (1..12) or day
        b: u32 = 0, // week (1..5)
        c: u32 = 0, // dow (0..6)
        time_sec: i64 = 7200, // default 02:00:00
    };

    fn parseRule(self: *PosixParser) ?Rule {
        if (self.i >= self.s.len) return null;
        var r: Rule = undefined;
        if (self.s[self.i] == 'M' or self.s[self.i] == 'm') {
            self.i += 1;
            const mo = self.parseUint() orelse return null;
            if (self.i >= self.s.len or self.s[self.i] != '.') return null;
            self.i += 1;
            const wk = self.parseUint() orelse return null;
            if (self.i >= self.s.len or self.s[self.i] != '.') return null;
            self.i += 1;
            const dw = self.parseUint() orelse return null;
            if (mo < 1 or mo > 12 or wk < 1 or wk > 5 or dw < 0 or dw > 6) return null;
            r = .{ .kind = .mwd, .a = @intCast(mo), .b = @intCast(wk), .c = @intCast(dw) };
        } else if (self.s[self.i] == 'J' or self.s[self.i] == 'j') {
            self.i += 1;
            const d = self.parseUint() orelse return null;
            if (d < 1 or d > 365) return null;
            r = .{ .kind = .julian1, .a = @intCast(d) };
        } else {
            const d = self.parseUint() orelse return null;
            if (d < 0 or d > 365) return null;
            r = .{ .kind = .julian0, .a = @intCast(d) };
        }
        if (self.i < self.s.len and self.s[self.i] == '/') {
            self.i += 1;
            r.time_sec = self.parseHms() orelse return null;
        }
        return r;
    }
};

fn ruleTransitionUtc(rule: PosixParser.Rule, year: i64, prev_utc_off: i64) i64 {
    const leap = isLeapYear(year);
    const ystart = epochDaysOfYearStart(year);
    const day_of_year: i64 = switch (rule.kind) {
        .julian0 => @intCast(rule.a),
        .julian1 => @as(i64, @intCast(rule.a - 1)) + @as(i64, @intFromBool(leap and rule.a >= 60)),
        .mwd => blk: {
            const mdays = [_]u32{ 31, if (leap) 29 else 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };
            var m_start: i64 = 0;
            for (mdays[0 .. rule.a - 1]) |d| m_start += d;
            const first_dow = dowFromEpochDays(ystart + m_start);
            var delta: i64 = @as(i64, @intCast(rule.c)) - @as(i64, @intCast(first_dow));
            if (delta < 0) delta += 7;
            var dom: i64 = delta + @as(i64, @intCast(rule.b - 1)) * 7;
            if (dom >= mdays[rule.a - 1]) dom -= 7;
            break :blk m_start + dom;
        },
    };
    return (ystart + day_of_year) * 86400 + rule.time_sec - prev_utc_off;
}

/// Evaluates an RFC 8536 POSIX TZ footer string (e.g. `GMT0BST,M3.5.0/1,M10.5.0`) at epoch `t`.
fn evalPosixTz(tz: []const u8, t: i64) ?TzResult {
    var p = PosixParser{ .s = tz };
    const std_name = p.parseName() orelse return null;
    // POSIX sign is west-positive, gmtoff is east-positive (negated!).
    const std_off = -(p.parseHms() orelse return null);
    if (p.i >= p.s.len) {
        return .{ .gmtoff = std_off, .abbr = std_name };
    }
    const dst_name = p.parseName() orelse return .{ .gmtoff = std_off, .abbr = std_name };
    const dst_off = if (p.i < p.s.len and p.s[p.i] != ',')
        -(p.parseHms() orelse return null)
    else
        std_off + 3600;
    if (p.i >= p.s.len or p.s[p.i] != ',') {
        return .{ .gmtoff = std_off, .abbr = std_name };
    }
    p.i += 1;
    const start_rule = p.parseRule() orelse return null;
    if (p.i >= p.s.len or p.s[p.i] != ',') return null;
    p.i += 1;
    const end_rule = p.parseRule() orelse return null;

    // Estimate civil year in standard time
    const year = yearFromEpochDays(@divFloor(t + std_off, 86400));
    const dst_start = ruleTransitionUtc(start_rule, year, std_off);
    const dst_end = ruleTransitionUtc(end_rule, year, dst_off);
    const in_dst = if (dst_start < dst_end)
        (t >= dst_start and t < dst_end)
    else
        (t >= dst_start or t < dst_end);
    return if (in_dst) .{ .gmtoff = dst_off, .abbr = dst_name } else .{ .gmtoff = std_off, .abbr = std_name };
}

fn lookupTzif(data: []const u8, t: i64) ?TzResult {
    if (data.len < 44 or !std.mem.eql(u8, data[0..4], "TZif")) return null;
    const ver = data[4];
    var off: usize = 0;
    var is64 = false;

    if (ver >= '2') {
        // Skip v1 header + v1 body to reach v2/v3 64-bit block
        const isutcnt = readBe32(data[20..24]);
        const isstdcnt = readBe32(data[24..28]);
        const leapcnt = readBe32(data[28..32]);
        const timecnt = readBe32(data[32..36]);
        const typecnt = readBe32(data[36..40]);
        const charcnt = readBe32(data[40..44]);
        const v1_body: usize = @as(usize, timecnt) * 5 + @as(usize, typecnt) * 6 +
            @as(usize, charcnt) + @as(usize, leapcnt) * 8 +
            @as(usize, isstdcnt) + @as(usize, isutcnt);
        if (44 + v1_body + 44 <= data.len and std.mem.eql(u8, data[44 + v1_body ..][0..4], "TZif")) {
            off = 44 + v1_body;
            is64 = true;
        }
    }

    const hdr = data[off..];
    if (hdr.len < 44) return null;
    const isutcnt: usize = readBe32(hdr[20..24]);
    const isstdcnt: usize = readBe32(hdr[24..28]);
    const leapcnt: usize = readBe32(hdr[28..32]);
    const timecnt: usize = readBe32(hdr[32..36]);
    const typecnt: usize = readBe32(hdr[36..40]);
    const charcnt: usize = readBe32(hdr[40..44]);
    if (typecnt == 0) return null;

    const time_sz: usize = if (is64) 8 else 4;
    const leap_sz: usize = if (is64) 12 else 8;
    const times_off = off + 44;
    const types_off = times_off + timecnt * time_sz;
    const ttinfo_off = types_off + timecnt;
    const chars_off = ttinfo_off + typecnt * 6;
    const end_off = chars_off + charcnt + leapcnt * leap_sz + isstdcnt + isutcnt;
    if (end_off > data.len) return null;

    const chars = data[chars_off .. chars_off + charcnt];

    const ttinfo = struct {
        fn get(d: []const u8, base: usize, ch: []const u8, idx: usize) TzResult {
            const p = d[base + idx * 6 ..];
            return .{
                .gmtoff = readBeI32(p[0..4]),
                .abbr = abbrAt(ch, p[5]),
            };
        }
    }.get;

    // Extract optional POSIX TZ footer (v2+): "\n<tz>\n"
    var footer: []const u8 = "";
    if (is64 and end_off + 2 <= data.len and data[end_off] == '\n') {
        if (std.mem.indexOfScalarPos(u8, data, end_off + 1, '\n')) |nl| {
            footer = data[end_off + 1 .. nl];
        }
    }

    if (timecnt == 0) {
        if (footer.len > 0) if (evalPosixTz(footer, t)) |r| return r;
        return ttinfo(data, ttinfo_off, chars, 0);
    }

    const timeAt = struct {
        fn f(d: []const u8, base: usize, wide: bool, idx: usize) i64 {
            return if (wide) readBeI64(d[base + idx * 8 ..]) else readBeI32(d[base + idx * 4 ..]);
        }
    }.f;

    if (t < timeAt(data, times_off, is64, 0)) {
        // Before first transition: first non-DST ttinfo, else 0.
        var ti: usize = 0;
        while (ti < typecnt) : (ti += 1) {
            if (data[ttinfo_off + ti * 6 + 4] == 0) return ttinfo(data, ttinfo_off, chars, ti);
        }
        return ttinfo(data, ttinfo_off, chars, 0);
    }

    if (t >= timeAt(data, times_off, is64, timecnt - 1)) {
        if (footer.len > 0) if (evalPosixTz(footer, t)) |r| return r;
        const idx = data[types_off + timecnt - 1];
        if (idx >= typecnt) return null;
        return ttinfo(data, ttinfo_off, chars, idx);
    }

    // Binary search for largest i with timeAt(i) <= t
    var lo: usize = 0;
    var hi: usize = timecnt;
    while (lo + 1 < hi) {
        const mid = lo + (hi - lo) / 2;
        if (timeAt(data, times_off, is64, mid) <= t) {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    const idx = data[types_off + lo];
    if (idx >= typecnt) return null;
    return ttinfo(data, ttinfo_off, chars, idx);
}

/// Cached last loaded zoneinfo file on this thread.
threadlocal var last_id: [128]u8 = undefined;
threadlocal var last_id_len: usize = 0;
threadlocal var last_data: [65536]u8 = undefined;
threadlocal var last_data_len: usize = 0;

/// (tz-offset* "Europe/London" epoch-second): [offset-seconds abbreviation],
/// or nil when there is no such zone.
fn tzOffset(args: []Value) E!Value {
    try arity(args, 2, 2, "tz-offset*");
    const id = str.bytesOf(args[0]);
    if (id.len == 0 or id[0] == '/' or std.mem.indexOf(u8, id, "..") != null) return .nil;

    if (last_id_len == 0 or !std.mem.eql(u8, id, last_id[0..last_id_len])) {
        var dir_buf: [std.fs.max_path_bytes]u8 = undefined;
        const dir = zoneDir(&dir_buf);
        var path_buf: [std.fs.max_path_bytes + 1]u8 = undefined;
        const path = std.fmt.bufPrint(&path_buf, "{s}/{s}", .{ dir, id }) catch return .nil;
        last_id_len = 0;
        last_data_len = 0;
        const f = std.Io.Dir.openFileAbsolute(sys.io(), path, .{}) catch return .nil;
        defer f.close(sys.io());
        const n = f.readPositionalAll(sys.io(), &last_data, 0) catch return .nil;
        if (n < 44) return .nil;
        last_data_len = n;
        if (id.len <= last_id.len) {
            @memcpy(last_id[0..id.len], id);
            last_id_len = id.len;
        }
    }

    const t: i64 = try num.toLong(args[1]);
    const res = lookupTzif(last_data[0..last_data_len], t) orelse return .nil;
    const abbr: Value = if (res.abbr.len > 0) try str.fromBytes(res.abbr) else .nil;
    return coll.vectorFrom(&.{ try num.makeLong(res.gmtoff), abbr });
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

test "posix tz evaluation" {
    // 2045-01-15 12:00:00 UTC (winter in London: GMT+0)
    const jan2045: i64 = 2368104000;
    const r1 = evalPosixTz("GMT0BST,M3.5.0/1,M10.5.0", jan2045).?;
    try std.testing.expectEqual(@as(i64, 0), r1.gmtoff);
    try std.testing.expectEqualStrings("GMT", r1.abbr);

    // 2045-07-15 12:00:00 UTC (summer in London: BST+1)
    const jul2045: i64 = 2383742400;
    const r2 = evalPosixTz("GMT0BST,M3.5.0/1,M10.5.0", jul2045).?;
    try std.testing.expectEqual(@as(i64, 3600), r2.gmtoff);
    try std.testing.expectEqualStrings("BST", r2.abbr);

    // Fixed half-hour offset (Asia/Kolkata: IST-5:30)
    const r3 = evalPosixTz("IST-5:30", jan2045).?;
    try std.testing.expectEqual(@as(i64, 19800), r3.gmtoff);
    try std.testing.expectEqualStrings("IST", r3.abbr);
}
