//! The value heap: one reserved address range in Immix blocks and lines
//! (docs/index.html#memory), collected by gc.zig. Objects never move, so
//! the collector scans the native stack conservatively, and a value's
//! address is its identity for good.
//!
//! The heap's first part is permanent: the core image mapped from the
//! binary, or what booting from source allocated. Past it, the collectable
//! region is cut into 32 KB blocks of 128-byte lines. Small objects are
//! bump allocated into holes, runs of free lines; one larger than
//! large_bytes_min takes whole blocks of its own. Side bitmaps, one bit per
//! 8-byte granule, mark where each object starts and where it ends, so the
//! collector can find the object any word points into without knowing its
//! type.
//!
//! Estimate: a bump allocation is an add, a compare and two bit sets, about
//! 2 ns; a hole is found once per 128 bytes to 32 KB. The side tables cost
//! 1/16 of the used heap (four bitmaps) plus 1/128 (line marks).
//!
//! The heap and the code arena sit at fixed addresses, so the core image
//! (image.zig) maps back where it was saved with no pointer fix-ups.
const std = @import("std");
const sys = @import("sys");
const limits = @import("limits.zig");
const err = @import("err.zig");
const gc = @import("gc.zig");
const memcap = @import("memcap.zig");

pub const heap_base: usize = 0x1000_0000_0000;
pub const code_base: usize = 0x1100_0000_0000;

pub const block_bytes: usize = limits.heap_block_bytes;
pub const line_bytes: usize = 128;
pub const lines_per_block: usize = block_bytes / line_bytes;
const granule_bytes: usize = 8;
/// An object this big takes whole blocks: past a quarter block, a hole
/// that fits it is rare and skipping holes would waste the block.
pub const large_bytes_min: usize = 8 << 10;

pub const BlockKind = enum(u8) {
    /// Never used, or returned to the kernel: its pages read as zero.
    fresh,
    /// Swept with no live line: reusable, its bytes are stale.
    free,
    /// Small objects in lines; free lines are holes.
    small,
    /// The first block of a large object, and the blocks after it.
    large_head,
    large_tail,
};

/// The current hole: small allocations bump top up to limit.
pub var top: usize = 0;
pub var limit: usize = 0;
/// Blocks below the frontier have been handed out at least once.
pub var frontier: usize = 0;
/// The first collectable address; below it the permanent region.
pub var coll_lo: usize = 0;
/// Where the permanent region's image part ends, for its dirty pages.
pub var image_end: usize = heap_base;
var end: usize = 0;
var heap_len: usize = 0;

/// Held back from the heap until it first runs out, so the
/// OutOfMemoryError's catch and the error report have room to run.
const reserve_bytes: usize = 4 << 20;
var reserve_spent = false;

pub var start_bits: [*]u64 = undefined;
pub var end_bits: [*]u64 = undefined;
pub var mark_bits: [*]u64 = undefined;
pub var mark_end_bits: [*]u64 = undefined;
pub var line_marks: [*]u8 = undefined;
pub var young_blocks: [*]u8 = undefined;
pub var block_kinds: [*]BlockKind = undefined;
/// For a large object's blocks, the index of its first block.
pub var block_heads: [*]u32 = undefined;
/// For a large object's first block, the object's bytes.
pub var large_sizes: [*]u64 = undefined;
/// Blocks with holes after the last collection, lowest first.
pub var reuse: [*]u32 = undefined;
pub var reuse_len: u32 = 0;
var reuse_next: u32 = 0;
/// The block the current hole is in, and the next line to look at.
var hole_block: u32 = 0;
var hole_line: u32 = lines_per_block;
var hole_block_stale = false;
var hole_start: usize = 0;

/// Bytes handed out since the last collection, against its budget.
pub var allocated_bytes: usize = 0;

/// Every allocation and its bytes, for benchmarks: counted only when the
/// root file declares `pub const snabb_count_allocs = true` (bench/main.zig),
/// so snabb itself pays nothing.
pub const count_allocs = @hasDecl(@import("root"), "snabb_count_allocs");
pub var alloc_count: u64 = 0;
pub var alloc_total_bytes: u64 = 0;
pub var budget_bytes: usize = limits.gc_budget_bytes_min;

/// Reserve len bytes of address space at addr: reserved, not committed.
fn reserveAt(addr: usize, len: usize) !void {
    const p = try std.posix.mmap(@ptrFromInt(addr), len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .NORESERVE = true, .FIXED_NOREPLACE = true }, -1, 0);
    if (@intFromPtr(p.ptr) != addr) return error.AddressInUse;
    noHugePages(p.ptr, len);
}

/// A side table anywhere: reserved, so only the part used costs memory.
pub fn reserveTable(comptime T: type, n: usize) ![*]T {
    const len = std.mem.alignForward(usize, n * @sizeOf(T), std.heap.page_size_min);
    const p = try std.posix.mmap(null, len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .NORESERVE = true }, -1, 0);
    noHugePages(p.ptr, len);
    return @ptrCast(@alignCast(p.ptr));
}

/// No transparent huge pages: on a 16K-page kernel (Asahi) one huge page
/// is 32 MB, so the first touch of the heap or the code arena would cost
/// a short script 32 MB of memory each.
pub fn noHugePages(p: [*]align(std.heap.page_size_min) u8, len: usize) void {
    std.posix.madvise(p, len, std.posix.MADV.NOHUGEPAGE) catch {};
}

/// The heap past its first huge_from bytes may use transparent huge pages:
/// a script that allocates that much saves a page fault per 16K (about a
/// third of the maps benchmark's time) for at most one part-used 32 MB page.
const huge_from: usize = 32 << 20;

/// The heap's size is memcap's: limits.heap_bytes_max, less under a memory
/// cap, or FBB_HEAP_MB when set (as bb takes -Xmx), so a runaway script
/// ends in OutOfMemoryError, not swap.
pub fn init() !void {
    const len = memcap.sizes.heap;
    std.debug.assert(len % block_bytes == 0 and len > 2 * reserve_bytes);
    std.debug.assert(heap_len == 0);
    try reserveAt(heap_base, len);
    if (len > huge_from) {
        const p: [*]align(std.heap.page_size_min) u8 = @ptrFromInt(heap_base + huge_from);
        std.posix.madvise(p, len - huge_from, std.posix.MADV.HUGEPAGE) catch {};
    }
    heap_len = len;
    const granules = len / granule_bytes;
    start_bits = try reserveTable(u64, granules / 64);
    end_bits = try reserveTable(u64, granules / 64);
    mark_bits = try reserveTable(u64, granules / 64);
    mark_end_bits = try reserveTable(u64, granules / 64);
    line_marks = try reserveTable(u8, len / line_bytes);
    young_blocks = try reserveTable(u8, len / block_bytes);
    block_kinds = try reserveTable(BlockKind, len / block_bytes);
    block_heads = try reserveTable(u32, len / block_bytes);
    large_sizes = try reserveTable(u64, len / block_bytes);
    reuse = try reserveTable(u32, len / block_bytes);
    try gc.init(len);
    end = heap_base + len - reserve_bytes;
    frontier = heap_base;
    coll_lo = heap_base;
    top = heap_base;
    limit = heap_base;
    std.debug.assert(heap_base % block_bytes == 0);
}

pub fn blocksCount() usize {
    return heap_len / block_bytes;
}

/// Map an image's heap (used bytes at file offset off of fd) over the start
/// of the reserved heap, copy on write; the rest stays fresh.
pub fn mapImage(fd: std.posix.fd_t, off: u64, heap_used: usize, code_off: u64, code_used: usize) !void {
    std.debug.assert(heap_len > 0 and code_len > 0);
    if (heap_used > end - heap_base or code_used > code_len) return error.ImageTooBig;
    if (heap_used > 0) _ = try std.posix.mmap(@ptrFromInt(heap_base), heap_used, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .FIXED = true }, fd, off);
    if (code_used > 0) _ = try std.posix.mmap(@ptrFromInt(code_base), code_used, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .FIXED = true }, fd, code_off);
    if (heap_used > 0) std.posix.madvise(@ptrFromInt(heap_base), heap_used, std.posix.MADV.RANDOM) catch {};
    image_end = heap_base + heap_used;
    frontier = std.mem.alignForward(usize, image_end, block_bytes);
    code_top = code_base + code_used;
    code_image_end = code_top;
    seal();
}

/// A namespace image (ns_image.zig) mapped over the core image: the
/// permanent region and the code arena now end where its builder's did.
pub fn adoptImage(heap_top: usize, code_hi: usize) void {
    image_end = heap_top;
    frontier = std.mem.alignForward(usize, image_end, block_bytes);
    code_top = code_hi;
    code_image_end = code_top;
    seal();
}

/// End the permanent region where allocation has reached: what booting
/// allocated is never collected, and the collector reads it as roots.
pub fn seal() void {
    frontier = std.mem.alignForward(usize, frontier, block_bytes);
    coll_lo = frontier;
    top = frontier;
    limit = frontier;
    hole_line = lines_per_block;
    // The first hole's bytes count from here: left at its old value (0
    // after an image maps), the first retireHole counted the whole address
    // and every script collected once at its first 32 KB.
    hole_start = top;
    allocated_bytes = 0;
    std.debug.assert(coll_lo >= image_end and coll_lo % block_bytes == 0);
}

/// Bytes the heap has handed out at least once, for FBB_STATS.
pub fn used() usize {
    if (arena) return std.mem.alignForward(usize, top, block_bytes) - heap_base;
    return frontier - heap_base;
}

/// The heap's used bytes, for the image: booting never collects, so they
/// run from the base to the frontier.
pub fn heapSlice() []const u8 {
    std.debug.assert(coll_lo == heap_base and gc.collections == 0);
    const p: [*]const u8 = @ptrFromInt(heap_base);
    return p[0..used()];
}

pub inline fn granuleOf(a: usize) usize {
    return (a - heap_base) / granule_bytes;
}

pub inline fn setBit(bits: [*]u64, g: usize) void {
    bits[g / 64] |= @as(u64, 1) << @intCast(g % 64);
}

pub inline fn testBit(bits: [*]const u64, g: usize) bool {
    return bits[g / 64] & (@as(u64, 1) << @intCast(g % 64)) != 0;
}

/// Raw bytes, 8-aligned and zeroed. Every allocation of the runtime's
/// values comes through here, so each call site shows that it allocates,
/// and any of them may collect.
pub fn bytes(n: usize) err.Error![*]u8 {
    const size = @max(std.mem.alignForward(usize, n, granule_bytes), granule_bytes);
    if (size > limit - top) return slowBytes(size);
    if (count_allocs) {
        alloc_count += 1;
        alloc_total_bytes += size;
    }
    const p = top;
    top += size;
    if (!arena) {
        setBit(start_bits, granuleOf(p));
        setBit(end_bits, granuleOf(p + size - granule_bytes));
    }
    return @ptrFromInt(p);
}

/// Arena mode (FBB_ARENA=1, docs/index.html#memory): the heap past the
/// permanent region is one hole to its end, so allocation is a bump with
/// no side bits and no block to find, nothing is ever collected, and exit
/// frees it all. For a short script that knows it allocates less than the
/// heap (FBB_HEAP_MB); one that runs out ends in OutOfMemoryError.
pub var arena = false;

/// After seal, instead of gc.enable.
pub fn enterArena() void {
    std.debug.assert(!gc.enabled() and top == frontier);
    arena = true;
    limit = end;
    hole_start = top;
}

/// Out of line, so bytes stays a leaf that saves no registers.
noinline fn slowBytes(size: usize) err.Error![*]u8 {
    if (arena) return arenaOut();
    if (size >= large_bytes_min) {
        if (count_allocs) {
            alloc_count += 1;
            alloc_total_bytes += size;
        }
        return large(size);
    }
    var attempt: u32 = 0;
    while (attempt < 3) : (attempt += 1) {
        retireHole();
        if (attempt > 0) gc.collectMajor() else if (gc.due() or gc.stress) gc.collect();
        if (nextHole(size)) {
            // Stress: a hole of just this object, so the next one collects too.
            if (gc.stress) limit = top + size;
            return bytes(size);
        }
        if (!gc.enabled() or attempt > 0) break;
        allocated_bytes = budget_bytes;
    }
    return outOfMemory();
}

/// Count what the current hole handed out against the collection budget.
pub fn retireHole() void {
    std.debug.assert(top >= hole_start and top <= limit);
    allocated_bytes += top - hole_start;
    hole_start = top;
}

/// Point top and limit at a hole of at least size bytes: the next run of
/// free lines in the current block, then in the blocks the last
/// collection left holes in, then a fresh block at the frontier.
fn nextHole(size: usize) bool {
    std.debug.assert(size < large_bytes_min);
    var blocks_tried: usize = 0;
    while (blocks_tried <= blocksCount()) : (blocks_tried += 1) {
        if (holeInBlock(size)) return true;
        if (!nextBlock()) return false;
    }
    unreachable;
}

/// The next run of free lines in hole_block from hole_line that fits size.
fn holeInBlock(size: usize) bool {
    const base = heap_base + @as(usize, hole_block) * block_bytes;
    const marks = line_marks + @as(usize, hole_block) * lines_per_block;
    var l = hole_line;
    while (l < lines_per_block) {
        while (l < lines_per_block and marks[l] != 0) l += 1;
        const first = l;
        while (l < lines_per_block and marks[l] == 0) l += 1;
        if ((l - first) * line_bytes >= size) {
            top = base + first * line_bytes;
            limit = base + l * line_bytes;
            hole_start = top;
            hole_line = @intCast(l);
            if (hole_block_stale) @memset(@as([*]u8, @ptrFromInt(top))[0 .. limit - top], 0);
            std.debug.assert(limit <= end and top >= coll_lo);
            return true;
        }
    }
    hole_line = lines_per_block;
    return false;
}

/// Move to the next block with holes, or a fresh one at the frontier.
fn nextBlock() bool {
    while (reuse_next < reuse_len) {
        const b = reuse[reuse_next];
        reuse_next += 1;
        const k = block_kinds[b];
        if (k != .free and k != .small) continue;
        hole_block_stale = true;
        if (k == .free) {
            @memset(line_marks[@as(usize, b) * lines_per_block ..][0..lines_per_block], 0);
            block_kinds[b] = .small;
        }
        hole_block = b;
        hole_line = 0;
        young_blocks[b] = 1;
        return true;
    }
    if (frontier + block_bytes > end) return false;
    const b: u32 = @intCast((frontier - heap_base) / block_bytes);
    std.debug.assert(block_kinds[b] == .fresh);
    block_kinds[b] = .small;
    young_blocks[b] = 1;
    frontier += block_bytes;
    hole_block = b;
    hole_line = 0;
    hole_block_stale = false;
    return true;
}

/// After a collection: holes are found again from the lowest block.
pub fn resetHoles(reuse_count: u32) void {
    reuse_len = reuse_count;
    reuse_next = 0;
    hole_line = lines_per_block;
    top = frontier;
    limit = frontier;
    hole_start = top;
    allocated_bytes = 0;
}

/// A large object: whole blocks, from a run the collector freed or the
/// frontier.
fn large(size: usize) err.Error![*]u8 {
    const n = std.math.divCeil(usize, size, block_bytes) catch unreachable;
    allocated_bytes += n * block_bytes;
    if (gc.due() or gc.stress) {
        retireHole();
        gc.collect();
    }
    const first = freeRun(n) orelse frontierRun(n) orelse blk: {
        if (!gc.enabled()) return outOfMemory();
        retireHole();
        gc.collectMajor();
        break :blk freeRun(n) orelse frontierRun(n) orelse return outOfMemory();
    };
    const base = heap_base + first * block_bytes;
    for (first..first + n) |b| {
        if (block_kinds[b] == .free) @memset(@as([*]u8, @ptrFromInt(heap_base + b * block_bytes))[0..block_bytes], 0);
        block_kinds[b] = if (b == first) .large_head else .large_tail;
        block_heads[b] = @intCast(first);
    }
    large_sizes[first] = size;
    young_blocks[first] = 1;
    setBit(start_bits, granuleOf(base));
    setBit(end_bits, granuleOf(base + size - granule_bytes));
    return @ptrFromInt(base);
}

/// n free or fresh blocks in a row below the frontier.
fn freeRun(n: usize) ?usize {
    const lo = (coll_lo - heap_base) / block_bytes;
    const hi = (frontier - heap_base) / block_bytes;
    var run: usize = 0;
    var b = lo;
    while (b < hi) : (b += 1) {
        const k = block_kinds[b];
        run = if (k == .fresh or k == .free) run + 1 else 0;
        if (run == n) return b + 1 - n;
    }
    return null;
}

fn frontierRun(n: usize) ?usize {
    if (frontier + n * block_bytes > end) return null;
    const first = (frontier - heap_base) / block_bytes;
    frontier += n * block_bytes;
    return first;
}

/// The first time the heap runs out the reserve is released and an
/// OutOfMemoryError thrown; the second time nothing can report it, so the
/// process says so on stderr and exits, as the JVM does past its last
/// reserve.
fn outOfMemory() err.Error {
    // Only a heap that init reserved runs out: before it, end is 0 and the
    // reserve would make room at address 0 (this was the integer overflow
    // after a failed start under ulimit -v).
    std.debug.assert(heap_len > 0 and end > heap_base);
    if (!reserve_spent) {
        reserve_spent = true;
        end += reserve_bytes;
        return err.outOfMemory();
    }
    std.debug.print("snabb: out of memory: the heap's {d} MB are used (FBB_HEAP_MB sets its size)\n", .{heap_len >> 20});
    sys.exit(1);
}

/// The arena's one hole is spent: its reserve joins the hole once, for
/// the error's report, as outOfMemory gives it to a collected heap.
fn arenaOut() err.Error![*]u8 {
    if (!reserve_spent) {
        reserve_spent = true;
        end += reserve_bytes;
        limit = end;
        return err.outOfMemory();
    }
    return outOfMemory();
}

/// A new object of type T with extra trailing bytes, header set.
pub fn alloc(comptime T: type, extra: usize) err.Error!*T {
    const p: *T = @ptrCast(@alignCast(try bytes(@sizeOf(T) + extra)));
    p.h = .{ .tag = T.tag };
    return p;
}

/// A slice of n zeroed T elements stored in the collected Immix heap.
/// Call `gc.writeBarrier(@intFromPtr(s.ptr))` when storing into it across allocations.
pub fn slice(comptime T: type, n: usize) err.Error![]T {
    comptime std.debug.assert(@alignOf(T) <= 8);
    if (n == 0) return &.{};
    const p: [*]T = @ptrCast(@alignCast(try bytes(n * @sizeOf(T))));
    return p[0..n];
}

/// A growable list stored in the collected Immix heap, for native structs
/// containing Values (e.g. Datalog BindingRow) that must be traced by GC.
pub fn List(comptime T: type) type {
    comptime std.debug.assert(@alignOf(T) <= 8);
    return struct {
        p: [*]T = undefined,
        len: usize = 0,
        cap: usize = 0,

        pub fn ensureCapacity(self: *@This(), want: usize) err.Error!void {
            if (want <= self.cap) return;
            const ncap = @max(want, @max(16, self.cap * 2));
            const np: [*]T = @ptrCast(@alignCast(try bytes(ncap * @sizeOf(T))));
            if (self.len > 0) @memcpy(np[0..self.len], self.p[0..self.len]);
            self.p = np;
            self.cap = ncap;
        }

        pub fn append(self: *@This(), item: T) err.Error!void {
            if (self.len == self.cap) try self.ensureCapacity(self.cap + 1);
            self.p[self.len] = item;
            gc.writeBarrier(@intFromPtr(self.p));
            self.len += 1;
        }

        pub fn set(self: *@This(), idx: usize, item: T) void {
            self.p[idx] = item;
            gc.writeBarrier(@intFromPtr(self.p));
        }

        pub fn items(self: *const @This()) []T {
            return if (self.len == 0) &.{} else self.p[0..self.len];
        }

        pub fn shrinkRetainingCapacity(self: *@This(), new_len: usize) void {
            std.debug.assert(new_len <= self.len);
            self.len = new_len;
        }
    };
}

/// Values that outlive a script's heap pressure: the code arena for nodes.
/// The collector reads it as roots: what the image holds by its dirty
/// pages, the rest whole.
pub var code_top: usize = 0;
pub var code_image_end: usize = code_base;
/// The code arena's size, memcap's; 0 until initCode.
pub var code_len: usize = 0;
var code_end: usize = code_base;

pub fn codeUsed() usize {
    return code_top - code_base;
}

pub fn codeSlice() []const u8 {
    const p: [*]const u8 = @ptrFromInt(code_base);
    return p[0..codeUsed()];
}

pub fn initCode() !void {
    const len = memcap.sizes.code;
    std.debug.assert(code_len == 0 and len % std.heap.page_size_max == 0);
    try reserveAt(code_base, len);
    code_len = len;
    code_end = code_base + len;
    code_top = code_base;
}

pub fn code(comptime T: type, n: usize) err.Error![]T {
    const size = std.mem.alignForward(usize, @sizeOf(T) * n, 16);
    // A node that fits in a cache line starts in one it fits: the
    // evaluator's speed then no longer depends on where the script's code
    // happens to begin (loop-sum varied by 30% with the image's size).
    if (size <= 64 and (code_top % 64) + size > 64) code_top = std.mem.alignForward(usize, code_top, 64);
    if (size > code_end - code_top) return err.outOfMemory();
    const p: [*]T = @ptrFromInt(code_top);
    code_top += size;
    return p[0..n];
}

pub fn codeOne(comptime T: type) err.Error!*T {
    return &(try code(T, 1))[0];
}
