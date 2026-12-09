//! Strings: UTF-8 bytes with Java's UTF-16 length (docs/index.html#values). ASCII strings index directly; others walk to a unit offset.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const Value = value.Value;
const Str = value.Str;

/// UTF-16 units of UTF-8 bytes; invalid bytes count one each.
pub fn countUnits(b: []const u8) u32 {
    return @import("simd.zig").unitsSimd(b);
}

pub fn countUnitsScalar(b: []const u8) u32 {
    var units: u32 = 0;
    var i: usize = 0;
    while (i < b.len) {
        const c = b[i];
        if (c < 0x80) {
            i += 1;
            units += 1;
            continue;
        }
        const n = std.unicode.utf8ByteSequenceLength(c) catch 1;
        if (n == 4) units += 2 else units += 1;
        i += n;
    }
    return units;
}

pub fn alloc(len: usize) err.Error!*Str {
    const s = try heap.alloc(Str, len);
    s.len = @intCast(len);
    return s;
}

pub fn fromBytes(b: []const u8) err.Error!Value {
    const s = try alloc(b.len);
    @memcpy(s.bytes(), b);
    s.units = countUnits(b);
    return Value.fromObj(s);
}

/// A string object whose bytes the caller fills, then calls finish.
pub fn finish(s: *Str) Value {
    s.units = countUnits(s.bytes());
    return Value.fromObj(s);
}

pub inline fn bytesOf(v: Value) []u8 {
    return v.as(Str).bytes();
}

/// Byte offset of UTF-16 unit index u (u <= units). A unit inside a
/// surrogate pair rounds to the pair's start.
pub fn byteOffset(s: *Str, u: u32) usize {
    std.debug.assert(u <= s.units);
    if (s.ascii()) return u;
    const b = s.bytes();
    var i: usize = 0;
    var k: u32 = 0;
    while (i < b.len and k < u) {
        const n = std.unicode.utf8ByteSequenceLength(b[i]) catch 1;
        k += if (n == 4) 2 else 1;
        i += n;
    }
    return i;
}

/// The UTF-16 unit at index u, as a char value.
pub fn charAt(s: *Str, u: u32) u21 {
    std.debug.assert(u < s.units);
    const b = s.bytes();
    if (s.ascii()) return b[u];
    var i: usize = 0;
    var k: u32 = 0;
    while (i < b.len) {
        const n = std.unicode.utf8ByteSequenceLength(b[i]) catch 1;
        const cp: u21 = std.unicode.utf8Decode(b[i .. i + n]) catch b[i];
        if (n == 4) {
            const c = cp - 0x10000;
            if (k == u) return @intCast(0xD800 + (c >> 10));
            if (k + 1 == u) return @intCast(0xDC00 + (c & 0x3FF));
            k += 2;
        } else {
            if (k == u) return cp;
            k += 1;
        }
        i += n;
    }
    unreachable;
}

/// When text ending in a high surrogate (WTF-8) meets text starting with a
/// low one, the pair as one 4-byte character, as a Java String holds the two
/// chars: (str (char 0xD83D) (char 0xDE00)) is one emoji. Null when the
/// boundary is not such a pair.
pub fn joinSurrogates(tail: []const u8, head: []const u8) ?[4]u8 {
    if (tail.len < 3 or head.len < 3) return null;
    const t = tail[tail.len - 3 ..];
    if (t[0] != 0xED or (t[1] & 0xF0) != 0xA0 or head[0] != 0xED or (head[1] & 0xF0) != 0xB0) return null;
    const hi: u21 = (@as(u21, t[1] & 0x3F) << 6) | (t[2] & 0x3F) | 0xD000;
    const lo: u21 = (@as(u21, head[1] & 0x3F) << 6) | (head[2] & 0x3F) | 0xD000;
    const cp: u21 = 0x10000 + ((hi - 0xD800) << 10) + (lo - 0xDC00);
    var b: [4]u8 = undefined;
    _ = std.unicode.utf8Encode(cp, &b) catch return null;
    return b;
}

/// Encode a char (code point, or a lone surrogate as WTF-8) into buf.
pub fn encodeChar(c: u21, buf: *[4]u8) usize {
    if (c >= 0xD800 and c <= 0xDFFF) {
        buf[0] = @intCast(0xE0 | (c >> 12));
        buf[1] = @intCast(0x80 | ((c >> 6) & 0x3F));
        buf[2] = @intCast(0x80 | (c & 0x3F));
        return 3;
    }
    return std.unicode.utf8Encode(c, buf) catch blk: {
        buf[0] = '?';
        break :blk 1;
    };
}

/// A growable byte buffer for building strings, backed by the heap; the
/// old buffer is abandoned on growth (stage 2 has no collector).
pub const Builder = struct {
    buf: [*]u8 = undefined,
    len: usize = 0,
    cap: usize = 0,

    pub fn ensure(self: *Builder, extra: usize) err.Error!void {
        if (self.len + extra <= self.cap) return;
        var cap = @max(64, self.cap * 2);
        while (cap < self.len + extra) cap *= 2;
        const nb = try heap.bytes(cap);
        if (self.len > 0) @memcpy(nb[0..self.len], self.buf[0..self.len]);
        self.buf = nb;
        self.cap = cap;
    }
    pub fn append(self: *Builder, b: []const u8) err.Error!void {
        if (self.len >= 3) if (joinSurrogates(self.buf[0..self.len], b)) |pair| {
            self.len -= 3;
            try self.append(&pair);
            return self.append(b[3..]);
        };
        try self.ensure(b.len);
        @memcpy(self.buf[self.len .. self.len + b.len], b);
        self.len += b.len;
    }
    /// Bytes as they are, as byte() one at a time would (no surrogate join).
    pub fn raw(self: *Builder, b: []const u8) err.Error!void {
        try self.ensure(b.len);
        @memcpy(self.buf[self.len .. self.len + b.len], b);
        self.len += b.len;
    }
    pub fn byte(self: *Builder, c: u8) err.Error!void {
        try self.ensure(1);
        self.buf[self.len] = c;
        self.len += 1;
    }
    pub fn char(self: *Builder, c: u21) err.Error!void {
        var b: [4]u8 = undefined;
        const n = encodeChar(c, &b);
        try self.append(b[0..n]);
    }
    pub fn print(self: *Builder, comptime fmt: []const u8, args: anytype) err.Error!void {
        var tmp: [512]u8 = undefined;
        const s = std.fmt.bufPrint(&tmp, fmt, args) catch unreachable;
        try self.append(s);
    }
    pub fn slice(self: *Builder) []u8 {
        if (self.cap == 0) return &.{};
        return self.buf[0..self.len];
    }
    pub fn toValue(self: *Builder) err.Error!Value {
        return fromBytes(self.slice());
    }
};
