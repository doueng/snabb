//! Clojure's hashes, bit for bit (clojure.lang.Murmur3 and Util), because
//! the HAMT's iteration order, and so printed maps and sets, follow them.
const std = @import("std");

const c1: u32 = 0xcc9e2d51;
const c2: u32 = 0x1b873593;

inline fn mixK1(k: u32) u32 {
    var k1 = k *% c1;
    k1 = std.math.rotl(u32, k1, 15);
    return k1 *% c2;
}

inline fn mixH1(h: u32, k1: u32) u32 {
    var h1 = h ^ k1;
    h1 = std.math.rotl(u32, h1, 13);
    return h1 *% 5 +% 0xe6546b64;
}

inline fn fmix(h: u32, length: u32) u32 {
    var h1 = h ^ length;
    h1 ^= h1 >> 16;
    h1 *%= 0x85ebca6b;
    h1 ^= h1 >> 13;
    h1 *%= 0xc2b2ae35;
    h1 ^= h1 >> 16;
    return h1;
}

pub fn hashInt(input: u32) u32 {
    if (input == 0) return 0;
    return fmix(mixH1(0, mixK1(input)), 4);
}

pub fn hashLong(input: i64) u32 {
    if (input == 0) return 0;
    const u: u64 = @bitCast(input);
    const low: u32 = @truncate(u);
    const high: u32 = @truncate(u >> 32);
    var h1 = mixH1(0, mixK1(low));
    h1 = mixH1(h1, mixK1(high));
    return fmix(h1, 8);
}

/// Murmur3.hashUnencodedChars over UTF-16 units.
pub fn hashUnits(units: []const u16) u32 {
    var h1: u32 = 0;
    var i: usize = 1;
    while (i < units.len) : (i += 2) {
        const k1: u32 = @as(u32, units[i - 1]) | (@as(u32, units[i]) << 16);
        h1 = mixH1(h1, mixK1(k1));
    }
    if (units.len & 1 == 1) {
        h1 ^= mixK1(units[units.len - 1]);
    }
    return fmix(h1, @intCast(2 * units.len));
}

pub fn mixCollHash(hash: u32, count: u64) u32 {
    return fmix(mixH1(0, mixK1(hash)), @truncate(count));
}

/// Util.hashCombine, with Java's arithmetic shift on int.
pub fn combine(seed: u32, h: u32) u32 {
    const sar: u32 = @bitCast(@as(i32, @bitCast(seed)) >> 2);
    return seed ^ (h +% 0x9e3779b9 +% (seed << 6) +% sar);
}

/// Utf-8 to UTF-16 units into buf; returns the units written. The caller
/// sizes buf from the string's unit count.
pub fn toUnits(utf8: []const u8, buf: []u16) usize {
    var n: usize = 0;
    var view = std.unicode.Utf8View.initUnchecked(utf8);
    var it = view.iterator();
    while (it.nextCodepoint()) |cp| {
        if (cp >= 0x10000) {
            const c = cp - 0x10000;
            buf[n] = @intCast(0xD800 + (c >> 10));
            buf[n + 1] = @intCast(0xDC00 + (c & 0x3FF));
            n += 2;
        } else {
            buf[n] = @intCast(cp);
            n += 1;
        }
    }
    std.debug.assert(n <= buf.len);
    return n;
}

/// Java String.hashCode over the UTF-16 units of a UTF-8 string.
pub fn javaStringHash(utf8: []const u8) u32 {
    var h: u32 = 0;
    var view = std.unicode.Utf8View.initUnchecked(utf8);
    var it = view.iterator();
    while (it.nextCodepoint()) |cp| {
        if (cp >= 0x10000) {
            const c = cp - 0x10000;
            h = h *% 31 +% @as(u32, 0xD800 + (c >> 10));
            h = h *% 31 +% @as(u32, 0xDC00 + (c & 0x3FF));
        } else {
            h = h *% 31 +% @as(u32, cp);
        }
    }
    return h;
}

/// Murmur3.hashUnencodedChars of a UTF-8 string.
pub fn hashChars(utf8: []const u8) u32 {
    var stack_buf: [256]u16 = undefined;
    if (utf8.len <= stack_buf.len) {
        const n = toUnits(utf8, &stack_buf);
        return hashUnits(stack_buf[0..n]);
    }
    // Long names are rare; hash in pairs without a buffer.
    var h1: u32 = 0;
    var pending: ?u16 = null;
    var count: u32 = 0;
    var view = std.unicode.Utf8View.initUnchecked(utf8);
    var it = view.iterator();
    while (it.nextCodepoint()) |cp| {
        var us: [2]u16 = undefined;
        var k: usize = 1;
        if (cp >= 0x10000) {
            const c = cp - 0x10000;
            us[0] = @intCast(0xD800 + (c >> 10));
            us[1] = @intCast(0xDC00 + (c & 0x3FF));
            k = 2;
        } else us[0] = @intCast(cp);
        for (us[0..k]) |u| {
            count += 1;
            if (pending) |p| {
                h1 = mixH1(h1, mixK1(@as(u32, p) | (@as(u32, u) << 16)));
                pending = null;
            } else pending = u;
        }
    }
    if (pending) |p| h1 ^= mixK1(p);
    return fmix(h1, 2 * count);
}
