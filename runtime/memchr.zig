//! memchr for the C code linked in (PCRE2): Zig's bundled musl libc
//! (lib/c/string.zig) exports a byte-at-a-time memchr with weak linkage,
//! so this strong one, on std.mem's vectorised scan, replaces it.
const std = @import("std");

export fn memchr(ptr: ?*const anyopaque, value: c_int, len: usize) callconv(.c) ?*anyopaque {
    if (len == 0) return null;
    const bytes: [*]const u8 = @ptrCast(ptr.?);
    const i = std.mem.indexOfScalar(u8, bytes[0..len], @truncate(@as(c_uint, @bitCast(value)))) orelse return null;
    return @ptrCast(@constCast(bytes + i));
}

test "memchr matches a byte loop" {
    var prng = std.Random.DefaultPrng.init(9);
    const r = prng.random();
    var buf: [300]u8 = undefined;
    for (0..20000) |_| {
        const n = r.uintAtMost(usize, buf.len);
        for (buf[0..n]) |*c| c.* = r.uintLessThan(u8, 8);
        const v: c_int = r.uintLessThan(u8, 9);
        var want: ?usize = null;
        for (buf[0..n], 0..) |c, i| if (c == v) {
            want = i;
            break;
        };
        const got = memchr(&buf, v, n);
        const gi: ?usize = if (got) |g| @intFromPtr(g) - @intFromPtr(&buf) else null;
        try std.testing.expectEqual(want, gi);
    }
}
