//! The core image (docs/index.html#image): the runtime's state right after
//! clojure.core loads, saved at build time and appended to the binary, so
//! a start maps it instead of reading and evaluating core.clj.
//!
//! The heap and the code arena live at fixed addresses (heap.zig) and the
//! binary is static and not position independent, so every pointer in the
//! image is valid as saved: the start maps the heap and code bytes copy on
//! write and copies back the globals below. Pages a script never touches
//! are never read, and untouched ones stay shared with the page cache.
//!
//! Layout, every section aligned to align bytes from the image's start:
//!   header | globals | heap bytes | code bytes | trailer
//! The trailer (the image's length and a magic) ends the file, so the
//! image is found from the end of /proc/self/exe.
const std = @import("std");
const sys = @import("sys.zig");
const heap = @import("heap.zig");
const ns = @import("ns.zig");
const rt = @import("rt.zig");
const coll = @import("coll.zig");
const err = @import("err.zig");
const eval = @import("eval.zig");
const analyze = @import("analyze.zig");
const builtins = @import("builtins.zig");
const classes = @import("classes.zig");
const reader = @import("reader.zig");
const regex = @import("regex.zig");
const lib_host = @import("lib_host.zig");
const lib_io = @import("lib_io.zig");
const interop = @import("interop.zig");
const num = @import("num.zig");
const printer = @import("printer.zig");

const magic = "FBBIMG02".*;
const trailer_magic = "FBBTRLR2".*;
/// Sections start on this boundary, a multiple of any page size in use
/// (4K, 16K on Apple silicon, 64K).
const alignment: u64 = 64 << 10;

/// Every global the runtime holds after boot. A new global that outlives
/// boot must be listed here, or an image start loses it.
const roots = .{
    &analyze.syms,                       &builtins.impl_ns,            &classes.table,
    &coll.empty_list,                    &coll.empty_vector,           &coll.empty_map,
    &coll.empty_set,                     &coll.empty_hash_map,         &coll.empty_vnode,
    &coll.next_edit,                     &err.oom_exception,           &lib_host.payload_fields,
    &lib_host.tagged_fields,             &lib_host.conditional_fields, &lib_io.in_var,
    &ns.syms,                            &ns.syms_count,               &ns.kws,
    &ns.kws_count,                       &ns.nss,                      &ns.ns_count,
    &ns.core,                            &ns.user,                     &reader.gensym_counter,
    &rt.ns_var,                          &rt.print_length_var,         &rt.print_level_var,
    &rt.out_var,                         &rt.file_var,                 &rt.print_ns_maps_var,
    &rt.print_meta_var,                  &rt.print_readably_var,       &rt.flush_on_newline_var,
    &rt.unbound_class,                   &rt.data_readers_var,         &rt.default_reader_var,
    &rt.builtin_meta,                    &rt.record_classes,           &rt.record_count,
    &rt.unbound_cls,                     &rt.loaded,                   &classes.hosts,
    &classes.host_count,                 &interop.builtin_methods,     &ns.var_serial,
    &num.byte_boxes,                     &num.short_boxes,             &classes.host_full_hash,
    &classes.host_short_hash,            &printer.print_hook,          &printer.print_hook_classes,
    // fastbb.watch sets it as it loads (ns_image.zig).
    &@import("lib_proc.zig").watch_hook, &eval.prims_intact,
};

pub fn globalsLen() usize {
    var n: usize = 0;
    inline for (roots) |r| n += @sizeOf(@TypeOf(r.*));
    return n;
}

const Header = extern struct {
    magic: [8]u8,
    /// Ties the image to this binary: the address of save and the size of
    /// the globals both change when the code does.
    check: u64,
    globals_len: u64,
    heap_off: u64,
    heap_len: u64,
    code_off: u64,
    code_len: u64,
};

const Trailer = extern struct { image_len: u64, magic: [8]u8 };

pub fn checkValue() u64 {
    return @intFromPtr(&save) ^ (@as(u64, globalsLen()) << 32);
}

fn alignUp(x: u64) u64 {
    return std.mem.alignForward(u64, x, alignment);
}

/// Write the image of the booted runtime to path.
pub fn save(path: []const u8) !void {
    // State that must not outlive this process: compiled regexes and the
    // match context live in C memory, and stacks must be empty.
    regex.releaseForImage();
    std.debug.assert(regex.compiled_count == 0 and regex.mcontext == null);
    std.debug.assert(eval.bindings_len == 0 and eval.stack_top == 0);
    const g = globalsLen();
    const heap_bytes = heap.heapSlice();
    const code_bytes = heap.codeSlice();
    // Every start must map it, the smallest heap memcap gives included,
    // with room left to run: past this, raise limits.heap_bytes_min.
    if (heap_bytes.len + (32 << 20) > @import("limits.zig").heap_bytes_min) return error.ImageTooBig;
    if (code_bytes.len + (8 << 20) > @import("limits.zig").code_bytes_min) return error.ImageTooBig;
    const heap_off = alignUp(@sizeOf(Header) + g);
    const code_off = alignUp(heap_off + heap_bytes.len);
    const end = alignUp(code_off + code_bytes.len);
    const h = Header{ .magic = magic, .check = checkValue(), .globals_len = g, .heap_off = heap_off, .heap_len = heap_bytes.len, .code_off = code_off, .code_len = code_bytes.len };
    const f = try std.Io.Dir.cwd().createFile(sys.io(), path, .{});
    defer f.close(sys.io());
    try f.writeStreamingAll(sys.io(), std.mem.asBytes(&h));
    inline for (roots) |r| try f.writeStreamingAll(sys.io(), std.mem.asBytes(r));
    try f.writePositionalAll(sys.io(), heap_bytes, heap_off);
    try f.writePositionalAll(sys.io(), code_bytes, code_off);
    const t = Trailer{ .image_len = end + @sizeOf(Trailer), .magic = trailer_magic };
    try f.writePositionalAll(sys.io(), std.mem.asBytes(&t), end);
}

/// Map the image appended to this binary, if there is one that fits it;
/// false means boot from source. Call after heap.init and before anything
/// allocates.
pub fn load() bool {
    std.debug.assert(heap.used() == 0 and heap.codeUsed() == 0);
    if (std.c.getenv("FBB_NO_IMAGE") != null) return false;
    const f = std.Io.Dir.openFileAbsolute(sys.io(), "/proc/self/exe", .{}) catch return false;
    defer f.close(sys.io());
    const size = f.length(sys.io()) catch return false;
    if (size < @sizeOf(Trailer)) return false;
    var t: Trailer = undefined;
    if ((f.readPositionalAll(sys.io(), std.mem.asBytes(&t), size - @sizeOf(Trailer)) catch return false) != @sizeOf(Trailer)) return false;
    if (!std.mem.eql(u8, &t.magic, &trailer_magic) or t.image_len > size) return false;
    const base = size - t.image_len;
    if (base % alignment != 0) return false;
    var h: Header = undefined;
    if ((f.readPositionalAll(sys.io(), std.mem.asBytes(&h), base) catch return false) != @sizeOf(Header)) return false;
    if (!std.mem.eql(u8, &h.magic, &magic) or h.check != checkValue() or h.globals_len != globalsLen()) return false;
    var g: [globalsLen()]u8 = undefined;
    if ((f.readPositionalAll(sys.io(), &g, base + @sizeOf(Header)) catch return false) != g.len) return false;
    heap.mapImage(f.handle, base + h.heap_off, h.heap_len, base + h.code_off, h.code_len) catch return false;
    restoreGlobals(&g);
    return true;
}

/// The globals as save wrote them (a namespace image keeps its own).
pub fn restoreGlobals(g: *const [globalsLen()]u8) void {
    var off: usize = 0;
    inline for (roots) |r| {
        const n = @sizeOf(@TypeOf(r.*));
        @memcpy(std.mem.asBytes(r), g[off .. off + n]);
        off += n;
    }
}

pub fn writeGlobals(f: std.Io.File, off: *u64) !void {
    inline for (roots) |r| {
        try f.writePositionalAll(sys.io(), std.mem.asBytes(r), off.*);
        off.* += @sizeOf(@TypeOf(r.*));
    }
}
