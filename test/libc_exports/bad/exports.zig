// test/libc_exports.bb must flag each of these.
export fn memchr(p: ?*const anyopaque, v: c_int, n: usize) callconv(.c) ?*anyopaque {
    _ = v;
    _ = n;
    return @constCast(p);
}
comptime {
    @export(&strlen_impl, .{ .name = "strlen" });
}
fn strlen_impl(s: [*:0]const u8) callconv(.c) usize {
    return std.mem.len(s);
}
const std = @import("std");
