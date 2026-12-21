//! Flat values (docs/index.html#memory): a value written to a file, memfd,
//! or pipe in the heap's own object layout, so another snabb process maps it
//! and reads the value in place, with no parsing.
//!
//! Layout (FBBFLAT1): header | data (nodes + page-aligned leaves) | relocations | symbols.
//! Pointer-free leaves (strings, numbers) are segregated into a page-aligned
//! trailing region of `data`, so relocation never dirties leaf pages via COW:
//! multiple processes share 100% of string/number pages read-only.
//!
//! Also supports zero-copy IPC over pipes/memfds (write-fd, read-fd, memfd)
//! and explicit unmapping (unmap!, mapped-bytes) for long-lived shells/daemons.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const heap = @import("heap.zig");
const gc = @import("gc.zig");
const coll = @import("coll.zig");
const raw = @import("raw.zig");
const err = @import("err.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const ns = @import("ns.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;
const posix = std.posix;
const linux = std.os.linux;
const gpa = raw.page;

const magic = "FBBFLAT1".*;
const header_bytes: usize = 64;

const Header = extern struct {
    magic: [8]u8,
    data_len: u64,
    relocs_n: u64,
    syms_len: u64,
    syms_n: u64,
};

const kind_obj: u64 = 0;
const kind_kw: u64 = 1;
const kind_sym: u64 = 2;
/// High bit on a queued object offset during writing means it lives in `leaves`.
const leaf_tag: u64 = 1 << 63;

const MappedRegion = struct {
    ptr: [*]align(std.heap.page_size_min) u8,
    len: usize,
    data_lo: usize,
    data_hi: usize,
};

var mapped_regions: raw.List(MappedRegion) = .empty;
var mapped_total_bytes: usize = 0;

fn trackMapping(mem: []align(std.heap.page_size_min) u8, data_lo: usize, data_hi: usize) void {
    mapped_regions.append(gpa, .{
        .ptr = mem.ptr,
        .len = mem.len,
        .data_lo = data_lo,
        .data_hi = data_hi,
    }) catch {};
    mapped_total_bytes += mem.len;
}

const Writer = struct {
    data: raw.List(u8) = .empty,
    leaves: raw.List(u8) = .empty,
    relocs: raw.List(u64) = .empty,
    syms: raw.List(u8) = .empty,
    syms_n: u32 = 0,
    sym_index: raw.AutoHashMap(usize, u32) = .{},
    copied: raw.AutoHashMap(usize, u64) = .{},
    work_slots: raw.List(usize) = .empty,
    work_vals: coll.ValueList = .{},

    fn deinit(w: *Writer) void {
        w.data.deinit(gpa);
        w.leaves.deinit(gpa);
        w.relocs.deinit(gpa);
        w.syms.deinit(gpa);
        w.sym_index.deinit(gpa);
        w.copied.deinit(gpa);
        w.work_slots.deinit(gpa);
    }

    fn put(w: *Writer, at: usize, word: u64, kind: u64) E!void {
        std.debug.assert(at % 8 == 0 and at + 8 <= w.data.items().len);
        std.mem.writeInt(u64, w.data.items()[at..][0..8], word, .little);
        w.relocs.append(gpa, (@as(u64, at / 8) << 2) | kind) catch return oom();
    }

    fn symIndex(w: *Writer, s: *value.Symbol) E!u32 {
        const key = @intFromPtr(s.base);
        if (w.sym_index.get(key)) |i| return i;
        const nsb: ?[]const u8 = if (s.ns == .nil) null else s.ns.as(value.Str).bytes();
        const name = s.name.as(value.Str).bytes();
        var lens: [8]u8 = undefined;
        std.mem.writeInt(u32, lens[0..4], if (nsb) |b| @intCast(b.len) else std.math.maxInt(u32), .little);
        std.mem.writeInt(u32, lens[4..8], @intCast(name.len), .little);
        w.syms.appendSlice(gpa, &lens) catch return oom();
        if (nsb) |b| w.syms.appendSlice(gpa, b) catch return oom();
        w.syms.appendSlice(gpa, name) catch return oom();
        const i = w.syms_n;
        w.syms_n += 1;
        w.sym_index.put(gpa, key, i) catch return oom();
        return i;
    }

    /// Fill one slot of the data with v.
    fn slot(w: *Writer, at: usize, v: Value) E!void {
        if (!v.isObj()) {
            std.mem.writeInt(u64, w.data.items()[at..][0..8], v.bits(), .little);
            return;
        }
        switch (v.obj().tag) {
            .keyword => return w.put(at, try w.symIndex(v.as(value.Keyword).sym), kind_kw),
            .symbol => {
                const s = v.as(value.Symbol);
                if (s.meta != .nil or s.base != s) return err.throwf(.IllegalArgumentException, "snabb.flat/write: a symbol with metadata is not plain data", .{});
                return w.put(at, try w.symIndex(s), kind_sym);
            },
            else => {},
        }
        const off = w.copied.get(v.bits()) orelse try w.copy(v);
        try w.put(at, off, kind_obj);
    }

    /// Copy v's object to `leaves` (if pointer-free) or `data` (if container).
    fn copy(w: *Writer, v: Value) E!u64 {
        const o = v.obj();
        const base: [*]const u8 = @ptrCast(o);
        var size: usize = 0;
        var is_leaf = false;
        var fields: [4]usize = undefined;
        var nf: usize = 0;
        var trail_at: usize = 0;
        var trail_n: usize = 0;
        switch (o.tag) {
            .long => {
                size = @sizeOf(value.Long);
                is_leaf = true;
            },
            .double => {
                size = @sizeOf(value.Double);
                is_leaf = true;
            },
            .ratio => {
                size = @sizeOf(value.Ratio);
                is_leaf = true;
            },
            .bigint => {
                size = @sizeOf(value.BigInt);
                is_leaf = true;
            },
            .string => {
                size = @sizeOf(value.Str) + v.as(value.Str).len;
                is_leaf = true;
            },
            .list => {
                size = @sizeOf(value.List);
                fields[0..3].* = .{ @offsetOf(value.List, "first"), @offsetOf(value.List, "rest"), @offsetOf(value.List, "meta") };
                nf = 3;
            },
            .vector => {
                size = @sizeOf(value.Vector);
                fields[0..3].* = .{ @offsetOf(value.Vector, "root"), @offsetOf(value.Vector, "tail"), @offsetOf(value.Vector, "meta") };
                nf = 3;
            },
            .vnode => {
                size = @sizeOf(value.VNode) + 8 * v.as(value.VNode).len;
                trail_at = @sizeOf(value.VNode);
                trail_n = v.as(value.VNode).len;
            },
            .map_entry => {
                size = @sizeOf(value.MapEntry);
                fields[0..2].* = .{ @offsetOf(value.MapEntry, "key"), @offsetOf(value.MapEntry, "val") };
                nf = 2;
            },
            .shape => {
                size = @sizeOf(value.Shape) + 8 * v.as(value.Shape).len;
                trail_at = @sizeOf(value.Shape);
                trail_n = v.as(value.Shape).len;
            },
            .shape_map => {
                const sm = v.as(value.ShapeMap);
                size = @sizeOf(value.ShapeMap) + 8 * sm.shape.len;
                fields[0..2].* = .{ @offsetOf(value.ShapeMap, "shape"), @offsetOf(value.ShapeMap, "meta") };
                nf = 2;
                trail_at = @sizeOf(value.ShapeMap);
                trail_n = sm.shape.len;
            },
            .array_map => {
                size = @sizeOf(value.ArrayMap) + 8 * v.as(value.ArrayMap).len;
                fields[0] = @offsetOf(value.ArrayMap, "meta");
                nf = 1;
                trail_at = @sizeOf(value.ArrayMap);
                trail_n = v.as(value.ArrayMap).len;
            },
            .hash_map => {
                size = @sizeOf(value.HashMap);
                fields[0..3].* = .{ @offsetOf(value.HashMap, "root"), @offsetOf(value.HashMap, "nil_val"), @offsetOf(value.HashMap, "meta") };
                nf = 3;
            },
            .hnode => {
                size = @sizeOf(value.HNode) + 8 * v.as(value.HNode).len;
                trail_at = @sizeOf(value.HNode);
                trail_n = v.as(value.HNode).len;
            },
            .cnode => {
                size = @sizeOf(value.CNode) + 8 * v.as(value.CNode).len;
                trail_at = @sizeOf(value.CNode);
                trail_n = v.as(value.CNode).len;
            },
            .anode => {
                size = @sizeOf(value.ANode);
                trail_at = @offsetOf(value.ANode, "nodes");
                trail_n = 32;
            },
            .hash_set => {
                size = @sizeOf(value.HashSet);
                fields[0..2].* = .{ @offsetOf(value.HashSet, "map"), @offsetOf(value.HashSet, "meta") };
                nf = 2;
            },
            else => return err.throwf(.IllegalArgumentException, "snabb.flat/write: a {s} is not plain data", .{@tagName(o.tag)}),
        }
        if (is_leaf) {
            const at = std.mem.alignForward(usize, w.leaves.items().len, 8);
            const padded = std.mem.alignForward(usize, size, 8);
            w.leaves.appendNTimes(gpa, 0, at + padded - w.leaves.items().len) catch return oom();
            @memcpy(w.leaves.items()[at..][0..size], base[0..size]);
            const tagged = leaf_tag | @as(u64, at);
            w.copied.put(gpa, v.bits(), tagged) catch return oom();
            return tagged;
        }
        const at = std.mem.alignForward(usize, w.data.items().len, 8);
        const padded = std.mem.alignForward(usize, size, 8);
        w.data.appendNTimes(gpa, 0, at + padded - w.data.items().len) catch return oom();
        @memcpy(w.data.items()[at..][0..size], base[0..size]);
        w.copied.put(gpa, v.bits(), at) catch return oom();
        for (fields[0..nf]) |f| try w.queue(at + f, base + f);
        for (0..trail_n) |i| try w.queue(at + trail_at + 8 * i, base + trail_at + 8 * i);
        return at;
    }

    fn queue(w: *Writer, at: usize, src: [*]const u8) E!void {
        const v = Value.from(std.mem.readInt(u64, src[0..8], .little));
        w.work_slots.append(gpa, at) catch return oom();
        try w.work_vals.append(v);
    }

    /// Combine nodes + page-aligned leaves, fixing up leaf_tag offsets so leaf
    /// pages have zero relocations and stay 100% COW-clean when mapped.
    fn encode(w: *Writer, v: Value) E!void {
        w.data.appendNTimes(gpa, 0, 8) catch return oom();
        try w.slot(0, v);
        while (w.work_slots.pop()) |slot_at| {
            const job_v = w.work_vals.pop().?;
            try w.slot(slot_at, job_v);
        }
        if (w.leaves.items().len > 0) {
            const page = std.heap.pageSize();
            const leaf_base = if (w.leaves.items().len >= page) blk: {
                const aligned_total = std.mem.alignForward(usize, header_bytes + w.data.items().len, page);
                break :blk aligned_total - header_bytes;
            } else w.data.items().len;
            if (leaf_base > w.data.items().len) {
                w.data.appendNTimes(gpa, 0, leaf_base - w.data.items().len) catch return oom();
            }
            const words: [*]u64 = @ptrCast(@alignCast(w.data.items().ptr));
            for (w.relocs.items()) |r| {
                if ((r & 3) == kind_obj) {
                    const wi: usize = @intCast(r >> 2);
                    const x = words[wi];
                    if ((x & leaf_tag) != 0) {
                        words[wi] = leaf_base + (x & ~leaf_tag);
                    }
                }
            }
            w.data.appendSlice(gpa, w.leaves.items()) catch return oom();
        }
    }
};

fn oom() E {
    return err.throwf(.OutOfMemoryError, "snabb.flat: out of memory", .{});
}

fn cpath(v: Value, buf: *[posix.PATH_MAX + 1]u8) E![:0]const u8 {
    if (!v.is(.string)) return err.throwf(.IllegalArgumentException, "snabb.flat: path must be a string", .{});
    const s = str.bytesOf(v);
    if (s.len > posix.PATH_MAX) return err.throwf(.IOException, "path too long", .{});
    @memcpy(buf[0..s.len], s);
    buf[s.len] = 0;
    return buf[0..s.len :0];
}

fn writeAll(fd: posix.fd_t, part: []const u8, label: []const u8) E!void {
    var done: usize = 0;
    while (done < part.len) {
        done += sys.write(fd, part[done..]) catch |e| return err.throwf(.IOException, "{s}: {s}", .{ label, @errorName(e) });
    }
}

fn writeEncoded(fd: posix.fd_t, w: *const Writer, framed: bool, label: []const u8) E!usize {
    const h = Header{ .magic = magic, .data_len = w.data.items().len, .relocs_n = w.relocs.items().len, .syms_len = w.syms.items().len, .syms_n = w.syms_n };
    var head: [header_bytes]u8 = @splat(0);
    @memcpy(head[0..@sizeOf(Header)], std.mem.asBytes(&h));
    const reloc_bytes = std.mem.sliceAsBytes(w.relocs.items());
    const body_len: u64 = head.len + w.data.items().len + reloc_bytes.len + w.syms.items().len;
    if (framed) {
        var len_buf: [8]u8 = undefined;
        std.mem.writeInt(u64, &len_buf, body_len, .little);
        try writeAll(fd, &len_buf, label);
    }
    const parts = [_][]const u8{ &head, w.data.items(), reloc_bytes, w.syms.items() };
    for (parts) |part| try writeAll(fd, part, label);
    return @intCast(body_len + (if (framed) @as(u64, 8) else 0));
}

fn relocateAndReturn(mem: []align(std.heap.page_size_min) u8, len: usize, label: []const u8) E!Value {
    if (len < header_bytes + 8) return bad(label);
    const h = std.mem.bytesToValue(Header, mem[0..@sizeOf(Header)]);
    if (!std.mem.eql(u8, &h.magic, &magic)) return bad(label);
    const relocs_at = header_bytes + h.data_len;
    const syms_at = relocs_at + 8 * h.relocs_n;
    if (h.data_len % 8 != 0 or syms_at + h.syms_len != len) return bad(label);
    const data = mem[header_bytes..][0..h.data_len];
    const words: [*]u64 = @ptrCast(@alignCast(data.ptr));
    const names = try heap.slice(*value.Symbol, @intCast(h.syms_n));
    var s = mem[syms_at..][0..h.syms_len];
    for (names) |*n| {
        if (s.len < 8) return bad(label);
        const nl = std.mem.readInt(u32, s[0..4], .little);
        const ml = std.mem.readInt(u32, s[4..8], .little);
        s = s[8..];
        const nsl: usize = if (nl == std.math.maxInt(u32)) 0 else nl;
        if (s.len < nsl + ml) return bad(label);
        n.* = try ns.intern(if (nl == std.math.maxInt(u32)) null else s[0..nsl], s[nsl..][0..ml]);
        gc.writeBarrier(@intFromPtr(names.ptr));
        s = s[nsl + ml ..];
    }
    const relocs: [*]align(1) const u64 = @ptrCast(mem[relocs_at..].ptr);
    const base = @intFromPtr(data.ptr);
    for (relocs[0..h.relocs_n]) |r| {
        const wi: usize = @intCast(r >> 2);
        if (wi >= h.data_len / 8) return bad(label);
        const x = words[wi];
        words[wi] = switch (r & 3) {
            kind_obj => if (x < h.data_len) base + x else return bad(label),
            kind_kw => if (x < names.len) (try ns.keywordSym(names[@intCast(x)])).bits() else return bad(label),
            kind_sym => if (x < names.len) Value.fromObj(names[@intCast(x)]).bits() else return bad(label),
            else => return bad(label),
        };
    }
    trackMapping(mem, base, base + h.data_len);
    return Value.from(words[0]);
}

/// (snabb.flat/write path v): v written flat to path; its size in bytes.
fn writeF(args: []Value) E!Value {
    if (args.len != 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/write", .{args.len});
    var pbuf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &pbuf);
    var w: Writer = .{};
    defer w.deinit();
    try w.encode(args[1]);
    const fd = sys.openZ(p, .{ .ACCMODE = .WRONLY, .CREAT = true, .TRUNC = true, .CLOEXEC = true }, 0o644) catch |e| return err.throwf(.IOException, "{s}: {s}", .{ p, @errorName(e) });
    defer sys.close(fd);
    return num.makeLong(@intCast(try writeEncoded(fd, &w, false, p)));
}

/// (snabb.flat/read path): the value written there, mapped in place.
fn readF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/read", .{args.len});
    var pbuf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &pbuf);
    const fd = sys.openZ(p, .{ .ACCMODE = .RDONLY, .CLOEXEC = true }, 0) catch |e| switch (e) {
        error.FileNotFound => return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{p}),
        else => return err.throwf(.IOException, "{s}: {s}", .{ p, @errorName(e) }),
    };
    defer sys.close(fd);
    const st = sys.fstat(fd) catch |e| return err.throwf(.IOException, "{s}: {s}", .{ p, @errorName(e) });
    const len: usize = @intCast(st.size);
    if (len < header_bytes + 8) return bad(p);
    const mem = posix.mmap(null, len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE }, fd, 0) catch |e| return err.throwf(.IOException, "{s}: {s}", .{ p, @errorName(e) });
    errdefer posix.munmap(mem);
    return relocateAndReturn(mem, len, p);
}

/// (snabb.flat/memfd v [cloexec?]): writes v into an anonymous Linux memfd
/// and returns its fd (inheritable across exec unless cloexec? is true).
fn memfdF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/memfd", .{args.len});
    const cloexec = args.len == 2 and args[1].truthy();
    const flags: u32 = if (cloexec) linux.MFD.CLOEXEC else 0;
    const rc = linux.memfd_create("fbbflat", flags);
    if (linux.errno(rc) != .SUCCESS) return err.throwf(.IOException, "memfd_create failed", .{});
    const fd: posix.fd_t = @intCast(rc);
    errdefer sys.close(fd);
    var w: Writer = .{};
    defer w.deinit();
    try w.encode(args[0]);
    _ = try writeEncoded(fd, &w, false, "memfd");
    sys.lseek_SET(fd, 0) catch {};
    return num.makeLong(fd);
}

fn fdOf(v: Value) E!posix.fd_t {
    const n = try num.toLong(v);
    if (n < 0 or n > std.math.maxInt(posix.fd_t)) {
        return err.throwf(.IllegalArgumentException, "snabb.flat: invalid fd {d}", .{n});
    }
    return @intCast(n);
}

/// (snabb.flat/write-fd fd v): writes a length-prefixed flat frame to fd (pipe/socket).
fn writeFdF(args: []Value) E!Value {
    if (args.len != 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/write-fd", .{args.len});
    const fd = try fdOf(args[0]);
    var w: Writer = .{};
    defer w.deinit();
    try w.encode(args[1]);
    return num.makeLong(@intCast(try writeEncoded(fd, &w, true, "fd")));
}

fn readExact(fd: posix.fd_t, dst: []u8) E!usize {
    const fiber = @import("lib_fiber.zig");
    const lp = @import("lib_proc.zig");
    const rt = @import("rt.zig");
    var got: usize = 0;
    while (got < dst.len) {
        const n: usize = if (fiber.live > 0 or lp.hasWork()) switch (try fiber.parkRead(fd, dst[got..], -1)) {
            .ok => |k| k,
            .timeout => continue,
            .err => |e| switch (e) {
                .AGAIN => continue,
                else => return err.throwf(.IOException, "read-fd: {s}", .{@tagName(e)}),
            },
        } else rt.readFd(fd, dst[got..]) catch |e| switch (e) {
            error.WouldBlock => {
                _ = try fiber.park(0, fd, posix.POLL.IN, -1);
                continue;
            },
            else => return err.throwf(.IOException, "read-fd: {s}", .{@errorName(e)}),
        };
        if (n == 0) return got;
        got += n;
    }
    return got;
}

/// (snabb.flat/read-fd fd): reads a flat value from a memfd/file (zero-copy mmap
/// when unframed FBBFLAT1) or from a pipe/socket/framed file (length-prefixed frame).
/// Returns nil on EOF.
fn readFdF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/read-fd", .{args.len});
    const fd = try fdOf(args[0]);
    const st = sys.fstat(fd) catch |e| return err.throwf(.IOException, "read-fd: {s}", .{@errorName(e)});
    if ((st.mode & posix.S.IFMT) == posix.S.IFREG and st.size >= header_bytes + 8) {
        var peek: [8]u8 = undefined;
        const pn = sys.pread(fd, &peek, 0) catch 0;
        if (pn == 8 and std.mem.eql(u8, &peek, &magic)) {
            const len: usize = @intCast(st.size);
            const mem = posix.mmap(null, len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE }, fd, 0) catch |e| return err.throwf(.IOException, "read-fd: {s}", .{@errorName(e)});
            errdefer posix.munmap(mem);
            return relocateAndReturn(mem, len, "memfd");
        }
    }
    var len_buf: [8]u8 = undefined;
    const got_len = try readExact(fd, &len_buf);
    if (got_len == 0) return .nil;
    if (got_len != 8) return bad("pipe");
    const frame_len: usize = @intCast(std.mem.readInt(u64, &len_buf, .little));
    if (frame_len < header_bytes + 8 or frame_len > (512 << 20)) return bad("pipe");
    const map_len = std.mem.alignForward(usize, frame_len, std.heap.pageSize());
    const mem = posix.mmap(null, map_len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .ANONYMOUS = true }, -1, 0) catch return oom();
    errdefer posix.munmap(mem);
    if ((try readExact(fd, mem[0..frame_len])) != frame_len) return bad("pipe");
    return relocateAndReturn(mem, frame_len, "pipe");
}

/// (snabb.flat/unmap! v): releases the flat mapping holding v. Caller must not
/// reference v or any sub-value inside that mapping afterwards.
fn unmapF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/unmap!", .{args.len});
    if (!args[0].isObj()) return .false;
    const addr = args[0].bits();
    for (mapped_regions.items(), 0..) |r, i| {
        if (addr >= r.data_lo and addr < r.data_hi) {
            posix.munmap(r.ptr[0..r.len]);
            mapped_total_bytes -|= r.len;
            _ = mapped_regions.swapRemove(i);
            return .true;
        }
    }
    return .false;
}

fn mappedBytesF(args: []Value) E!Value {
    if (args.len != 0) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.flat/mapped-bytes", .{args.len});
    return num.makeLong(@intCast(mapped_total_bytes));
}

fn bad(p: []const u8) E {
    return err.throwf(.IOException, "{s}: not a snabb.flat file", .{p});
}

/// Encodes plain EDN value `v` into an owned FBBFLAT1 byte slice (for virke.facts flat_blob).
pub fn encodeToAlloc(alloc: raw.Allocator, v: Value) E![]u8 {
    var w: Writer = .{};
    defer w.deinit();
    try w.encode(v);
    const h = Header{
        .magic = magic,
        .data_len = w.data.items().len,
        .relocs_n = w.relocs.items().len,
        .syms_len = w.syms.items().len,
        .syms_n = w.syms_n,
    };
    const reloc_bytes = std.mem.sliceAsBytes(w.relocs.items());
    const total = header_bytes + w.data.items().len + reloc_bytes.len + w.syms.items().len;
    const out = alloc.alloc(u8, total) catch return oom();
    @memset(out[0..header_bytes], 0);
    @memcpy(out[0..@sizeOf(Header)], std.mem.asBytes(&h));
    var p: usize = header_bytes;
    @memcpy(out[p .. p + w.data.items().len], w.data.items());
    p += w.data.items().len;
    @memcpy(out[p .. p + reloc_bytes.len], reloc_bytes);
    p += reloc_bytes.len;
    @memcpy(out[p .. p + w.syms.items().len], w.syms.items());
    return out;
}

/// Decodes a self-contained FBBFLAT1 frame from a read-only segment slice into an
/// 8-byte-aligned buffer allocated from `arena_alloc` (creating 0 kernel VMAs!).
pub fn decodeFromSlice(arena_alloc: raw.Allocator, blob: []const u8) E!Value {
    if (blob.len < header_bytes + 8) return bad("facts-blob");
    const h = std.mem.bytesToValue(Header, blob[0..@sizeOf(Header)]);
    if (!std.mem.eql(u8, &h.magic, &magic)) return bad("facts-blob");
    const relocs_at = header_bytes + h.data_len;
    const syms_at = relocs_at + 8 * h.relocs_n;
    if (h.data_len % 8 != 0 or syms_at + h.syms_len != blob.len) return bad("facts-blob");

    const data = arena_alloc.alignedAlloc(u8, .@"8", @intCast(h.data_len)) catch return oom();
    @memcpy(data, blob[header_bytes..][0..@intCast(h.data_len)]);
    const words: [*]u64 = @ptrCast(@alignCast(data.ptr));

    const names = try heap.slice(*value.Symbol, @intCast(h.syms_n));
    var s = blob[@intCast(syms_at)..][0..@intCast(h.syms_len)];
    for (names) |*n| {
        if (s.len < 8) return bad("facts-blob");
        const nl = std.mem.readInt(u32, s[0..4], .little);
        const ml = std.mem.readInt(u32, s[4..8], .little);
        s = s[8..];
        const nsl: usize = if (nl == std.math.maxInt(u32)) 0 else nl;
        if (s.len < nsl + ml) return bad("facts-blob");
        n.* = try ns.intern(if (nl == std.math.maxInt(u32)) null else s[0..nsl], s[nsl..][0..ml]);
        gc.writeBarrier(@intFromPtr(names.ptr));
        s = s[nsl + ml ..];
    }

    const relocs: [*]align(1) const u64 = @ptrCast(blob[@intCast(relocs_at)..].ptr);
    const base = @intFromPtr(data.ptr);
    for (relocs[0..@intCast(h.relocs_n)]) |r| {
        const wi: usize = @intCast(r >> 2);
        if (wi >= h.data_len / 8) return bad("facts-blob");
        const x = words[wi];
        words[wi] = switch (r & 3) {
            kind_obj => if (x < h.data_len) base + x else return bad("facts-blob"),
            kind_kw => if (x < names.len) (try ns.keywordSym(names[@intCast(x)])).bits() else return bad("facts-blob"),
            kind_sym => if (x < names.len) Value.fromObj(names[@intCast(x)]).bits() else return bad("facts-blob"),
            else => return bad("facts-blob"),
        };
    }
    return Value.from(words[0]);
}

/// Deep-clones a plain EDN value onto snabb's GC-managed Immix heap so it
/// outlives any temporary flat buffer or closed virke.facts segment mapping.
pub fn cloneToHeap(v: Value) E!Value {
    if (!v.isObj()) return v;
    const seq = @import("seq.zig");
    switch (v.obj().tag) {
        .keyword, .symbol => return v, // interned in permanent heap
        .long => return num.makeLong(v.as(value.Long).v),
        .double => return num.makeDouble(v.as(value.Double).v),
        .ratio => {
            const r = v.as(value.Ratio);
            const o = try heap.alloc(value.Ratio, 0);
            o.n = r.n;
            o.d = r.d;
            return Value.fromObj(o);
        },
        .bigint => {
            const b = v.as(value.BigInt);
            const o = try heap.alloc(value.BigInt, 0);
            o.lo = b.lo;
            o.hi = b.hi;
            return Value.fromObj(o);
        },
        .string => return str.fromBytes(v.as(value.Str).bytes()),
        .map_entry => {
            const me = v.as(value.MapEntry);
            return coll.mapEntry(try cloneToHeap(me.key), try cloneToHeap(me.val));
        },
        .vector => {
            const n = coll.vecCount(v);
            var items: coll.ValueList = .{};
            try items.ensureCapacity(n);
            for (0..n) |i| try items.append(try cloneToHeap(coll.vecNth(v, @intCast(i))));
            return coll.vectorFrom(items.items());
        },
        .array_map, .shape_map, .hash_map, .sorted_map => {
            const kvs_in = try coll.mapKvs(v);
            var kvs_out: coll.ValueList = .{};
            try kvs_out.ensureCapacity(kvs_in.len);
            for (kvs_in) |x| try kvs_out.append(try cloneToHeap(x));
            return coll.mapFromKvs(kvs_out.items(), false);
        },
        .hash_set, .sorted_set => {
            const sm = if (v.is(.hash_set)) v.as(value.HashSet).map else v.as(value.SortedSet).map;
            const kvs_in = try coll.mapKvs(sm);
            var s = coll.empty_set;
            var i: usize = 0;
            while (i < kvs_in.len) : (i += 2) {
                s = try coll.setConj(s, try cloneToHeap(kvs_in[i]));
            }
            return s;
        },
        .list, .cons => {
            var tmp: coll.ValueList = .{};
            var cur = try seq.seq(v);
            while (cur != .nil) {
                try tmp.append(try cloneToHeap(try seq.first(cur)));
                cur = try seq.next(cur);
            }
            return coll.listFrom(tmp.items());
        },
        else => return v,
    }
}

/// Decodes a self-contained FBBFLAT1 frame directly onto snabb's Immix heap
/// (0 kernel VMAs, 100% GC-managed, survives facts/close!).
pub fn decodeToHeap(blob: []const u8) E!Value {
    var tmp_arena = raw.Arena.init(gpa);
    defer tmp_arena.deinit();
    const val = try decodeFromSlice(tmp_arena.allocator(), blob);
    return cloneToHeap(val);
}

pub const entries = [_]Entry{
    .{ .name = "snabb.flat/write", .f = writeF },
    .{ .name = "snabb.flat/read", .f = readF },
    .{ .name = "snabb.flat/memfd", .f = memfdF },
    .{ .name = "snabb.flat/write-fd", .f = writeFdF },
    .{ .name = "snabb.flat/read-fd", .f = readFdF },
    .{ .name = "snabb.flat/unmap!", .f = unmapF },
    .{ .name = "snabb.flat/mapped-bytes", .f = mappedBytesF },
};
