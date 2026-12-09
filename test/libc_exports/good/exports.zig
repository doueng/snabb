// test/libc_exports.bb passes these: names libc does not define.
export fn snabb_memchr(p: ?*const anyopaque, n: usize) callconv(.c) usize {
    _ = p;
    return n;
}
pub fn memchr(bytes: []const u8, b: u8) ?usize {
    return std.mem.indexOfScalar(u8, bytes, b);
}
const std = @import("std");
