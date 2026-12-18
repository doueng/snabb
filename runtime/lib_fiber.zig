//! Green threads: a fixed table of fibers on the one OS thread (the shape
//! in the run's shape.md; model/quint/fibers.qnt). A fiber has its own
//! native stack, value stack and dynamic bindings (eval.State), and its
//! pending exception. Fibers switch only where bb's threads would block:
//! sleep, a wait on a descriptor, park on an object (a promise, a future, a
//! monitor, a queue) until another fiber unparks it or a deadline passes.
//! The one that blocks picks the next ready fiber, round robin; with none
//! ready it drives every pump, watched descriptor and parked descriptor up
//! to the nearest deadline (lib_proc.uringRound, or pollRound when io_uring
//! is unavailable), then looks again. One
//! core, no preemption: between two waits a fiber runs alone, so a check
//! followed by a park loses no wakeup.
const std = @import("std");
const sys = @import("sys");
const builtin = @import("builtin");
const posix = std.posix;
const linux = std.os.linux;
const limits = @import("limits.zig");
const value = @import("value.zig");
const err = @import("err.zig");
const eval = @import("eval.zig");
const analyze = @import("analyze.zig");
const num = @import("num.zig");
const gc = @import("gc.zig");
const heap = @import("heap.zig");
const memcap = @import("memcap.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;

const Status = enum { free, ready, running, parked, done };
const Kind = enum { thunk, delay, hook };
pub const Wake = enum { none, unparked, timeout, fd, deadlock, interrupted };
pub const IoOp = enum(u8) { none, poll, read, write };
pub const IoResult = union(enum) {
    ok: usize,
    timeout,
    err: linux.E,
};
const io_fallback_poll: i32 = std.math.minInt(i32);

const Fiber = struct {
    status: Status = .free,
    daemon: bool = true,
    kind: Kind = .thunk,
    /// The fn to call, the delay to force or the watched descriptor.
    arg: Value = .nil,
    /// Bumped each time the slot is reused, so an id names one fiber.
    gen: u32 = 0,
    /// The stack pointer while switched out.
    sp: usize = 0,
    stack_lo: usize = 0,
    stack_hi: usize = 0,
    vstack: [*]Value = undefined,
    bindings: [*]eval.Binding = undefined,
    mapped: bool = false,
    ev: eval.State = undefined,
    an: analyze.State = undefined,
    thrown: Value = .nil,
    /// A parked fiber's wait: the object (its address), the deadline
    /// (ms since the epoch, -1 for none) and a descriptor (-1 for none).
    obj: usize = 0,
    deadline: i64 = -1,
    fd: posix.fd_t = -1,
    events: i16 = 0,
    revents: i16 = 0,
    io_op: IoOp = .none,
    io_ptr: ?[*]u8 = null,
    io_const_ptr: ?[*]const u8 = null,
    io_len: usize = 0,
    io_res: i32 = 0,
    woke: Wake = .none,
    /// Thread.interrupt's flag, and whether the wait it is in is one an
    /// interrupt ends (parkInterruptibly).
    interrupted: bool = false,
    interruptible: bool = false,
};

/// The table lives in zeroed .bss, not .data: Fiber's defaults are not all
/// zero, and an initialized table would cost idle private memory. All zero
/// is a free slot (spawn writes the whole struct).
var fiber_bytes: [limits.fibers_max * @sizeOf(Fiber)]u8 align(@alignOf(Fiber)) = @splat(0);
const fibers: *[limits.fibers_max]Fiber = @ptrCast(&fiber_bytes);
/// One past the highest slot ever used: loops look no further, so the
/// table's pages past it are never read.
var high: usize = 1;
/// Fibers spawned and not yet done, the main one aside: with none, nothing
/// can see a lazy seq half realised (seq.realize).
pub var live: usize = 0;
var cur: usize = 0;
var started = false;
/// Non-daemon fibers that have not ended, besides the main one.
var nondaemon: u32 = 0;
/// Parked on by the main fiber at the script's end (awaitNonDaemon).
var nondaemon_obj: u8 = 0;

/// The main fiber is the evaluator thread itself; gc.stack_hi is its top
/// and stack_lo the bottom of its memcap.sizes.eval_stack bytes.
pub fn init(stack_lo: usize) void {
    std.debug.assert(stack_lo < gc.stack_hi and stack_lo + limits.stack_guard_bytes < gc.stack_hi);
    fibers[0] = .{ .status = .running, .daemon = false, .gen = 1, .stack_lo = stack_lo, .stack_hi = gc.stack_hi, .bindings = &main_saved };
    eval.native_floor = stack_lo + limits.stack_guard_bytes;
    started = true;
}

/// Where the main fiber's bindings wait while another runs.
var main_saved: [limits.binding_stack_max]eval.Binding = undefined;

fn idOf(i: usize) i64 {
    return @as(i64, fibers[i].gen) * limits.fibers_max + @as(i64, @intCast(i));
}

fn slotOf(id: i64) ?usize {
    if (id < 0) return null;
    const i: usize = @intCast(@mod(id, limits.fibers_max));
    if (idOf(i) != id) return null;
    return i;
}

// ---------------------------------------------------------------- switching

// fbb_swap_context(from, to) saves the callee-saved registers on this
// stack, stores its pointer in *from and resumes the fiber whose stack
// pointer is to. A new fiber's first swap returns into fbb_fiber_start,
// with its slot in x19 and the address of fiberMain in x20.
comptime {
    if (builtin.cpu.arch != .aarch64) @compileError("fibers switch stacks on aarch64 only");
    asm (
        \\.global fbb_swap_context
        \\.type fbb_swap_context, %function
        \\fbb_swap_context:
        \\sub sp, sp, #160
        \\stp x19, x20, [sp, #0]
        \\stp x21, x22, [sp, #16]
        \\stp x23, x24, [sp, #32]
        \\stp x25, x26, [sp, #48]
        \\stp x27, x28, [sp, #64]
        \\stp x29, x30, [sp, #80]
        \\stp d8, d9, [sp, #96]
        \\stp d10, d11, [sp, #112]
        \\stp d12, d13, [sp, #128]
        \\stp d14, d15, [sp, #144]
        \\mov x9, sp
        \\str x9, [x0]
        \\mov sp, x1
        \\ldp x19, x20, [sp, #0]
        \\ldp x21, x22, [sp, #16]
        \\ldp x23, x24, [sp, #32]
        \\ldp x25, x26, [sp, #48]
        \\ldp x27, x28, [sp, #64]
        \\ldp x29, x30, [sp, #80]
        \\ldp d8, d9, [sp, #96]
        \\ldp d10, d11, [sp, #112]
        \\ldp d12, d13, [sp, #128]
        \\ldp d14, d15, [sp, #144]
        \\add sp, sp, #160
        \\ret
        \\.global fbb_fiber_start
        \\.type fbb_fiber_start, %function
        \\fbb_fiber_start:
        \\mov x0, x19
        \\blr x20
        \\brk #0
    );
}

extern fn fbb_swap_context(from: *usize, to: usize) callconv(.c) void;
extern fn fbb_fiber_start() callconv(.c) void;

fn switchTo(next: usize) void {
    std.debug.assert(next != cur);
    const from = &fibers[cur];
    from.ev = eval.saveState(from.bindings);
    from.an = analyze.saveState();
    from.thrown = err.thrown;
    const to = &fibers[next];
    cur = next;
    eval.loadState(to.ev);
    analyze.loadState(to.an);
    err.thrown = to.thrown;
    gc.stack_hi = to.stack_hi;
    eval.native_floor = to.stack_lo + limits.stack_guard_bytes;
    to.status = .running;
    slice_start = sys.milliTimestamp();
    fbb_swap_context(&from.sp, to.sp);
}

fn fiberMain(i: usize) callconv(.c) noreturn {
    // A fiber that ended switched here and will never resume, so its reap
    // in schedule never runs: free it now. A server whose main fiber parks
    // forever runs only such chains, one hook fiber per connection, and
    // filled the table in about 128 requests (view, bbh super).
    reap();
    const f = &fibers[i];
    switch (f.kind) {
        .thunk => _ = eval.call(f.arg, &.{}) catch {},
        .delay => _ = @import("lib_ref.zig").forceDelay(f.arg.as(value.Delay)) catch {},
        .hook => @import("lib_proc.zig").runHook(f.arg) catch {},
    }
    err.thrown = .nil;
    eval.dropBindings();
    f.status = .done;
    live -= 1;
    f.arg = .nil;
    if (!f.daemon) {
        nondaemon -= 1;
        if (nondaemon == 0) _ = unpark(@intFromPtr(&nondaemon_obj));
    }
    _ = unpark(@intFromPtr(f));
    schedule() catch {};
    unreachable;
}

// ---------------------------------------------------------------- spawning

fn mapStacks(f: *Fiber) E!void {
    if (f.mapped) return;
    const prot: posix.PROT = .{ .READ = true, .WRITE = true };
    const flags: posix.MAP = .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .NORESERVE = true };
    const stack_len = memcap.sizes.fiber_stack;
    std.debug.assert(stack_len > limits.stack_guard_bytes);
    const native = posix.mmap(null, stack_len, prot, flags, -1, 0) catch return err.throwf(.OutOfMemoryError, "no memory for a thread's stack", .{});
    // The lowest page stays unmapped: a fiber that overflows faults.
    sys.mprotect(native[0..std.heap.pageSize()], .{}) catch {};
    const vlen = @as(usize, memcap.sizes.fiber_value_slots) * 8;
    const vs = posix.mmap(null, vlen, prot, flags, -1, 0) catch return err.throwf(.OutOfMemoryError, "no memory for a thread's stack", .{});
    heap.noHugePages(vs.ptr, vlen);
    const blen = @as(usize, limits.binding_stack_max) * @sizeOf(eval.Binding);
    const bs = posix.mmap(null, blen, prot, flags, -1, 0) catch return err.throwf(.OutOfMemoryError, "no memory for a thread's stack", .{});
    f.stack_lo = @intFromPtr(native.ptr);
    f.stack_hi = f.stack_lo + stack_len;
    f.vstack = @ptrCast(@alignCast(vs.ptr));
    f.bindings = @ptrCast(@alignCast(bs.ptr));
    f.mapped = true;
}

/// Whether spawn would find a slot, reaping ended fibers if need be.
pub fn canSpawn() bool {
    if (freeSlot() != null) return true;
    reap();
    return freeSlot() != null;
}

fn freeSlot() ?usize {
    for (fibers[1..@min(high + 1, limits.fibers_max)], 1..) |*f, i| if (f.status == .free) return i;
    return null;
}

/// A new ready fiber of kind running arg; its id.
pub fn spawn(kind: Kind, arg: Value, daemon: bool, convey: bool) E!i64 {
    std.debug.assert(started);
    var slot = freeSlot();
    if (slot == null) {
        reap();
        slot = freeSlot();
    }
    const i = slot orelse return err.throwf(.OutOfMemoryError, "unable to create native thread: {d} threads at once (limits.fibers_max)", .{limits.fibers_max});
    const f = &fibers[i];
    try mapStacks(f);
    high = @max(high, i + 1);
    const gen = f.gen +% 1;
    f.* = .{ .status = .ready, .daemon = daemon, .kind = kind, .arg = arg, .gen = gen, .stack_lo = f.stack_lo, .stack_hi = f.stack_hi, .vstack = f.vstack, .bindings = f.bindings, .mapped = true };
    f.ev = eval.freshState(f.vstack, memcap.sizes.fiber_value_slots, f.bindings, convey);
    f.an = .{ .top = 0, .line = .nil, .col = .nil };
    // The first switch pops this frame: x19 the slot, x20 fiberMain, x30
    // the trampoline, x29 zero so a backtrace stops.
    const frame = (f.stack_hi - 160) & ~@as(usize, 15);
    const regs: [*]usize = @ptrFromInt(frame);
    @memset(regs[0..20], 0);
    regs[0] = i;
    regs[1] = @intFromPtr(&fiberMain);
    regs[11] = @intFromPtr(&fbb_fiber_start);
    f.sp = frame;
    if (!daemon) nondaemon += 1;
    live += 1;
    return idOf(i);
}

/// A slot that ended gives back the pages its stacks took.
fn reap() void {
    for (fibers[1..high], 1..) |*f, i| {
        if (f.status != .done or i == cur) continue;
        _ = std.os.linux.madvise(@ptrFromInt(f.stack_lo + std.heap.pageSize()), f.stack_hi - f.stack_lo - std.heap.pageSize(), std.os.linux.MADV.DONTNEED);
        _ = std.os.linux.madvise(@ptrCast(@alignCast(f.vstack)), @as(usize, memcap.sizes.fiber_value_slots) * 8, std.os.linux.MADV.DONTNEED);
        f.status = .free;
    }
}

// ---------------------------------------------------------------- waiting

/// Whether another fiber could run, so a wait should switch.
pub fn others() bool {
    for (fibers[0..high], 0..) |f, i| if (i != cur and (f.status == .ready or f.status == .parked)) return true;
    return false;
}

/// Whether a fiber besides the running one waits on descriptor fd, or has
/// woken for it and not yet run (lib_proc's fd-drain* leaves fd to it).
pub fn waitsOn(fd: posix.fd_t) bool {
    for (fibers[0..high], 0..) |f, i| {
        if (i == cur or f.fd != fd) continue;
        if (f.status == .parked or (f.status == .ready and f.woke == .fd)) return true;
    }
    return false;
}

/// Wakes every fiber parked on obj; how many.
pub fn unpark(obj: usize) u32 {
    var n: u32 = 0;
    for (fibers[0..high]) |*f| if (f.status == .parked and f.obj == obj and obj != 0) {
        f.status = .ready;
        f.woke = .unparked;
        n += 1;
    };
    return n;
}

fn pickReady() ?usize {
    var k: usize = 1;
    while (k <= high) : (k += 1) {
        const i = (cur + k) % high;
        if (fibers[i].status == .ready) return i;
    }
    return null;
}

/// Runs other fibers, and polls, until the current one is ready again
/// (or, for one that ended, forever).
fn schedule() E!void {
    var rounds: u64 = 0;
    while (rounds < std.math.maxInt(u64)) : (rounds += 1) {
        if (pickReady()) |n| {
            if (n == cur) {
                fibers[cur].status = .running;
                return;
            }
            switchTo(n);
            reap();
            if (fibers[cur].status == .running) return;
            continue;
        }
        pollParked() catch |e| {
            // The wait ends in an error (a hook fiber that could not be
            // spawned, a failed poll): the caller runs on to throw it, so it
            // must not stay marked parked or ready, or another fiber would
            // switch into its stale stack (the corrupt-value panics).
            const f = &fibers[cur];
            if (f.status == .parked or f.status == .ready) f.status = .running;
            return e;
        };
    }
}

/// One poll for the parked fibers' descriptors (with every pump and
/// watched descriptor), up to the nearest deadline; marks the fibers it
/// wakes ready. With nothing to wait for it reports a deadlock.
fn pollParked() E!void {
    return pollParkedFor(false);
}

/// When the running fiber's slice began (its last switch in).
var slice_start: i64 = 0;

/// A slice that does not end until releaseSlice: lib_ffi holds one over a C
/// call, so a callback from C into Clojure is never preempted and another
/// fiber cannot enter the same library meanwhile. preempt's own test does
/// it; a separate check there costs loop-sum 12% (it stops preempt being
/// inlined into the evaluator).
pub fn holdSlice() i64 {
    const s = slice_start;
    slice_start = std.math.maxInt(i64);
    return s;
}

pub fn releaseSlice(s: i64) void {
    slice_start = s;
}

/// An embedder's limit on the code now running, as a millisecond
/// timestamp (an editor may stop a config hook after 50 ms): past it, the next
/// preempt throws InterruptedException with the message "deadline", once,
/// and clears it. Zero: no limit. preempt runs every 4096 calls and loop
/// turns, so the limit costs nothing until it is set.
pub var deadline_ms: i64 = 0;

fn checkDeadline() E!void {
    if (sys.milliTimestamp() <= deadline_ms) return;
    deadline_ms = 0;
    return err.throwf(.InterruptedException, "deadline", .{});
}

/// Namespaces being loaded now (rt.requireNs). A load runs to its end
/// without a switch, as a macro does: the analyser keeps every fiber's
/// locals on one stack, and two loads interleaved broke each other's
/// (a line editor loading while its keymap thread loaded the key codec:
/// Unable to resolve symbol: idx). Clojure's require holds a lock too.
pub var loading: u32 = 0;

/// Whether the running fiber must not switch: in a macro, or a load.
fn pinned() bool {
    return analyze.expanding > 0 or loading > 0;
}

/// The evaluator calls this now and then (eval.tick). Once the running
/// fiber has had limits.fiber_slice_ms, a poll that does not wait wakes the
/// fibers whose descriptor or deadline is done, and the ready ones run
/// before this one goes on. Never within analysis, and nothing to do while
/// the main fiber is the only one there has been.
pub fn preempt() E!void {
    if (deadline_ms != 0) try checkDeadline();
    if (high <= 1 or pinned()) return;
    const now = sys.milliTimestamp();
    if (now - slice_start < limits.fiber_slice_ms) return;
    slice_start = now;
    try pollParkedFor(true);
    if (pickReady() == null) return;
    fibers[cur].status = .ready;
    try schedule();
}

/// Wakes fiber i for a ready descriptor (called by lib_proc's io_uring loop).
pub fn wakeFd(i: usize, revents: i16) bool {
    if (i >= high or fibers[i].status != .parked) return false;
    fibers[i].status = .ready;
    fibers[i].woke = .fd;
    fibers[i].revents = revents;
    return true;
}

/// Records the result of a fiber's proactive io_uring read/write CQE.
/// If bytes were transferred (res >= 0) during a cancel race after a timeout
/// or unpark, upgrades woke to .fd so those bytes are never lost.
pub fn completeFdIo(i: usize, res: i32) bool {
    if (i >= high) return false;
    const f = &fibers[i];
    if (f.status == .parked) {
        f.status = .ready;
        f.woke = .fd;
        f.io_res = res;
        return true;
    }
    if ((f.status == .ready or f.status == .running) and f.io_op != .none and res >= 0) {
        f.woke = .fd;
        f.io_res = res;
    }
    return false;
}

fn armParkedFiber(i: usize, f: *const Fiber) void {
    const lp = @import("lib_proc.zig");
    switch (f.io_op) {
        .read => lp.armFiberRead(i, f.fd, f.io_ptr.?[0..f.io_len]),
        .write => lp.armFiberWrite(i, f.fd, f.io_const_ptr.?[0..f.io_len]),
        .none, .poll => lp.armFiber(i, f.fd, f.events),
    }
}

fn pollParkedFor(now_only: bool) E!void {
    const lp = @import("lib_proc.zig");
    if (lp.usingUring()) {
        var n: usize = 0;
        var nearest: i64 = -1;
        for (fibers[0..high], 0..) |*f, i| {
            if (f.status != .parked) continue;
            if (f.fd >= 0) {
                armParkedFiber(i, f);
                n += 1;
            }
            if (f.deadline >= 0 and (nearest < 0 or f.deadline < nearest)) nearest = f.deadline;
        }
        const now = sys.milliTimestamp();
        const ms: i32 = if (now_only) 0 else if (nearest < 0) -1 else @intCast(@min(std.math.maxInt(i32), @max(0, nearest - now)));
        if (n == 0 and ms < 0 and !lp.hasWork()) return deadlock();
        const long = !now_only and (ms < 0 or ms >= limits.idle_gc_wait_ms);
        if (!long or !try lp.uringRound(0)) {
            if (long) gc.idle();
            _ = try lp.uringRound(ms);
        }
        const t = sys.milliTimestamp();
        for (fibers[0..high]) |*f| if (f.status == .parked and f.deadline >= 0 and f.deadline <= t) {
            f.status = .ready;
            f.woke = .timeout;
        };
        return;
    }
    var fds: [limits.fibers_max]posix.pollfd = undefined;
    var who: [limits.fibers_max]usize = undefined;
    var n: usize = 0;
    var nearest: i64 = -1;
    for (fibers[0..high], 0..) |*f, i| {
        if (f.status != .parked) continue;
        if (f.fd >= 0) {
            fds[n] = .{ .fd = f.fd, .events = f.events, .revents = 0 };
            who[n] = i;
            n += 1;
        }
        if (f.deadline >= 0 and (nearest < 0 or f.deadline < nearest)) nearest = f.deadline;
    }
    const now = sys.milliTimestamp();
    const ms: i32 = if (now_only) 0 else if (nearest < 0) -1 else @intCast(@min(std.math.maxInt(i32), @max(0, nearest - now)));
    if (n == 0 and ms < 0 and !lp.hasWork()) return deadlock();
    // The idle collection is for a wait that will be long. A descriptor
    // ready now is no wait: fd-write* parks on one, without a deadline,
    // before each write, and collecting there made a write loop collect
    // and hand its pages back each idle_gc_bytes_min it allocated. So a
    // look without waiting comes first, and only when nothing was ready
    // does the process collect and wait.
    const long = !now_only and (ms < 0 or ms >= limits.idle_gc_wait_ms);
    if (!long or !try lp.pollRound(fds[0..n], 0)) {
        if (long) gc.idle();
        _ = try lp.pollRound(fds[0..n], ms);
    }
    for (fds[0..n], who[0..n]) |p, i| if (p.revents != 0 and fibers[i].status == .parked) {
        fibers[i].status = .ready;
        fibers[i].woke = .fd;
        fibers[i].revents = p.revents;
    };
    const t = sys.milliTimestamp();
    for (fibers[0..high]) |*f| if (f.status == .parked and f.deadline >= 0 and f.deadline <= t) {
        f.status = .ready;
        f.woke = .timeout;
    };
}

/// Every fiber waits with nothing that could wake it, where the JVM would
/// hang: the main fiber, or else the first parked one, wakes to an error.
fn deadlock() void {
    var pick: ?usize = null;
    for (fibers[0..high], 0..) |*f, i| if (f.status == .parked) {
        pick = i;
        break;
    };
    const i = pick orelse return;
    fibers[i].status = .ready;
    fibers[i].woke = .deadlock;
}

fn deadlockError() E {
    return err.throwf(.IllegalStateException, "every thread is waiting and nothing can wake one (deadlock)", .{});
}

/// Parks the current fiber until obj is unparked, fd is ready for events,
/// or ms pass (negative: no limit); why it woke. Within a macro or a
/// namespace's load (pinned), a wait polls without switching: only its own
/// descriptor or deadline can end it.
pub fn park(obj: usize, fd: posix.fd_t, events: i16, ms: i64) E!Wake {
    const f = &fibers[cur];
    f.obj = obj;
    f.fd = fd;
    f.events = events;
    f.revents = 0;
    f.io_op = if (fd >= 0) .poll else .none;
    f.io_ptr = null;
    f.io_const_ptr = null;
    f.io_len = 0;
    f.io_res = 0;
    f.deadline = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    f.woke = .none;
    f.status = .parked;
    if (pinned()) {
        // Poll in place: only this fiber's wait can end.
        var rounds: u64 = 0;
        while (f.status == .parked and rounds < std.math.maxInt(u64)) : (rounds += 1) {
            pollOwn(f) catch |e| {
                @import("lib_proc.zig").disarmFiber(cur);
                f.status = .running;
                f.obj = 0;
                f.fd = -1;
                f.io_op = .none;
                return e;
            };
        }
        f.status = .running;
    } else {
        schedule() catch |e| {
            @import("lib_proc.zig").disarmFiber(cur);
            f.obj = 0;
            f.fd = -1;
            f.io_op = .none;
            return e;
        };
    }
    @import("lib_proc.zig").disarmFiber(cur);
    f.obj = 0;
    f.fd = -1;
    f.io_op = .none;
    if (f.woke == .deadlock) return deadlockError();
    return f.woke;
}

fn syncRead(fd: posix.fd_t, buf: []u8) IoResult {
    while (true) {
        const rc = linux.read(fd, buf.ptr, @min(buf.len, 0x7ffff000));
        switch (linux.errno(rc)) {
            .SUCCESS => return .{ .ok = rc },
            .INTR => continue,
            else => |e| return .{ .err = e },
        }
    }
}

fn syncWrite(fd: posix.fd_t, data: []const u8) IoResult {
    while (true) {
        const rc = linux.write(fd, data.ptr, @min(data.len, 0x7ffff000));
        switch (linux.errno(rc)) {
            .SUCCESS => return .{ .ok = rc },
            .INTR => continue,
            else => |e| return .{ .err = e },
        }
    }
}

/// Reads from fd into buf while letting other fibers, pumps and watched
/// descriptors run. Under io_uring submits IORING_OP_READ directly (1 syscall),
/// falling back cleanly to POLL_ADD + read on O_NONBLOCK fds or when io_uring
/// is disabled. Guarantees the kernel no longer references buf before returning.
pub fn parkRead(fd: posix.fd_t, buf: []u8, ms: i64) E!IoResult {
    if (buf.len == 0) return .{ .ok = 0 };
    const lp = @import("lib_proc.zig");
    if (!lp.usingUring()) {
        const w = try park(0, fd, posix.POLL.IN, ms);
        if (w == .timeout) return .timeout;
        return syncRead(fd, buf);
    }
    const f = &fibers[cur];
    f.obj = 0;
    f.fd = fd;
    f.events = posix.POLL.IN;
    f.revents = 0;
    f.io_op = .read;
    f.io_ptr = buf.ptr;
    f.io_const_ptr = null;
    f.io_len = @min(buf.len, 0x7ffff000);
    f.io_res = io_fallback_poll;
    f.deadline = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    f.woke = .none;
    f.status = .parked;
    try waitParked(f);
    const woke = f.woke;
    const res = f.io_res;
    f.io_op = .none;
    f.io_ptr = null;
    f.io_len = 0;
    if (woke == .deadlock) return deadlockError();
    if (woke == .timeout) return .timeout;
    if (res == io_fallback_poll) return syncRead(fd, buf);
    if (res < 0) return .{ .err = @fromBackingInt(@intCast(-res)) };
    return .{ .ok = @intCast(res) };
}

/// Writes data to fd while letting other fibers, pumps and watched descriptors
/// run. Under io_uring submits IORING_OP_WRITE directly (1 syscall), falling
/// back cleanly on O_NONBLOCK fds or when io_uring is disabled.
pub fn parkWrite(fd: posix.fd_t, data: []const u8, ms: i64) E!IoResult {
    if (data.len == 0) return .{ .ok = 0 };
    const lp = @import("lib_proc.zig");
    if (!lp.usingUring()) {
        const w = try park(0, fd, posix.POLL.OUT, ms);
        if (w == .timeout) return .timeout;
        return syncWrite(fd, data);
    }
    const f = &fibers[cur];
    f.obj = 0;
    f.fd = fd;
    f.events = posix.POLL.OUT;
    f.revents = 0;
    f.io_op = .write;
    f.io_ptr = null;
    f.io_const_ptr = data.ptr;
    f.io_len = @min(data.len, 0x7ffff000);
    f.io_res = io_fallback_poll;
    f.deadline = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    f.woke = .none;
    f.status = .parked;
    try waitParked(f);
    const woke = f.woke;
    const res = f.io_res;
    f.io_op = .none;
    f.io_const_ptr = null;
    f.io_len = 0;
    if (woke == .deadlock) return deadlockError();
    if (woke == .timeout) return .timeout;
    if (res == io_fallback_poll) return syncWrite(fd, data);
    if (res < 0) return .{ .err = @fromBackingInt(@intCast(-res)) };
    return .{ .ok = @intCast(res) };
}

fn waitParked(f: *Fiber) E!void {
    if (pinned()) {
        var rounds: u64 = 0;
        while (f.status == .parked and rounds < std.math.maxInt(u64)) : (rounds += 1) {
            pollOwn(f) catch |e| {
                @import("lib_proc.zig").disarmFiber(cur);
                f.status = .running;
                f.obj = 0;
                f.fd = -1;
                f.io_op = .none;
                f.io_ptr = null;
                f.io_const_ptr = null;
                return e;
            };
        }
        f.status = .running;
    } else {
        schedule() catch |e| {
            @import("lib_proc.zig").disarmFiber(cur);
            f.obj = 0;
            f.fd = -1;
            f.io_op = .none;
            f.io_ptr = null;
            f.io_const_ptr = null;
            return e;
        };
    }
    @import("lib_proc.zig").disarmFiber(cur);
    f.obj = 0;
    f.fd = -1;
}

/// A wait Thread.interrupt ends, as Java's sleep, Object.wait and the
/// blocking queues' are: InterruptedException (message msg, or none when
/// empty), the flag cleared, when this fiber was interrupted before or
/// while it waits.
pub fn parkInterruptibly(obj: usize, ms: i64, comptime msg: []const u8) E!Wake {
    const f = &fibers[cur];
    if (f.interrupted) return interruptedError(f, msg);
    f.interruptible = true;
    const w = park(obj, -1, 0, ms) catch |e| {
        f.interruptible = false;
        return e;
    };
    f.interruptible = false;
    if (w == .interrupted or f.interrupted) return interruptedError(f, msg);
    return w;
}

/// InterruptedException, the flag cleared, when this fiber was interrupted:
/// a wait that the JVM starts with that check even when it need not block
/// (a delivered promise's deref awaits its latch).
pub fn throwIfInterrupted() E!void {
    const f = &fibers[cur];
    if (f.interrupted) return interruptedError(f, "");
}

fn interruptedError(f: *Fiber, comptime msg: []const u8) E {
    f.interrupted = false;
    return err.throwf(.InterruptedException, msg, .{});
}

/// Sets fiber i's interrupt flag, ending the interruptible wait it is in.
pub fn interrupt(i: usize) void {
    const f = &fibers[i];
    if (f.status == .free or f.status == .done) return;
    f.interrupted = true;
    if (f.status == .parked and f.interruptible) {
        f.status = .ready;
        f.woke = .interrupted;
    }
}

/// The fiber running future d, if one does.
pub fn fiberOfDelay(d: *value.Delay) ?usize {
    for (fibers[0..high], 0..) |*f, i| {
        if (f.kind != .delay or !(f.status == .ready or f.status == .running or f.status == .parked)) continue;
        if (f.arg.isObj() and f.arg.obj() == @as(*value.Obj, @ptrCast(d))) return i;
    }
    return null;
}

fn pollOwn(f: *Fiber) E!void {
    const now = sys.milliTimestamp();
    const ms: i32 = if (f.deadline < 0) -1 else @intCast(@min(std.math.maxInt(i32), @max(0, f.deadline - now)));
    const lp = @import("lib_proc.zig");
    if (f.fd < 0 and ms < 0 and !lp.hasWork()) return deadlockError();
    if (lp.usingUring()) {
        if (f.fd >= 0) armParkedFiber(cur, f);
        _ = try lp.uringRound(ms);
        if (f.status == .parked and f.deadline >= 0 and sys.milliTimestamp() >= f.deadline) {
            f.status = .ready;
            f.woke = .timeout;
        }
        return;
    }
    var fds = [1]posix.pollfd{.{ .fd = f.fd, .events = f.events, .revents = 0 }};
    _ = try lp.pollRound(if (f.fd >= 0) fds[0..1] else fds[0..0], ms);
    if (f.fd >= 0 and fds[0].revents != 0) {
        f.status = .ready;
        f.woke = .fd;
        f.revents = fds[0].revents;
    } else if (f.deadline >= 0 and sys.milliTimestamp() >= f.deadline) {
        f.status = .ready;
        f.woke = .timeout;
    }
}

/// Lets every ready fiber run once before this one goes on.
pub fn yield() E!void {
    if (pinned() or pickReady() == null) return;
    fibers[cur].status = .ready;
    try schedule();
}

/// At the script's end: waits for every non-daemon fiber, as the JVM does
/// for Threads (and not for futures).
pub fn awaitNonDaemon() void {
    var rounds: u64 = 0;
    while (nondaemon > 0 and rounds < std.math.maxInt(u64)) : (rounds += 1) {
        _ = park(@intFromPtr(&nondaemon_obj), -1, 0, -1) catch return;
    }
}

pub fn current() usize {
    return cur;
}

/// The collector's roots in fibers switched out: each one's native stack
/// from its saved pointer, its value stack and its bindings.
pub fn scanParked(scan: *const fn (usize, usize) void) void {
    for (fibers[0..high], 0..) |*f, i| {
        if (i == cur or !(f.status == .ready or f.status == .parked)) continue;
        if (i != 0 or f.sp != 0) scan(f.sp, f.stack_hi);
        const slots = @min(@as(usize, f.ev.top) + limits.gc_stack_margin_slots, f.ev.slots);
        scan(@intFromPtr(f.ev.stack), @intFromPtr(f.ev.stack + slots));
        scan(@intFromPtr(f.ev.bindings), @intFromPtr(f.ev.bindings + f.ev.blen));
    }
}

// ---------------------------------------------------------------- natives

fn arity(args: []Value, n: usize, name: []const u8) E!void {
    if (args.len != n) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: {s}", .{ args.len, name });
}

fn objKey(v: Value) usize {
    return if (v.isObj()) @intFromPtr(v.obj()) else @as(usize, @bitCast(@as(u64, v.bits())));
}

/// (fiber-spawn* f daemon? convey?) -> the new fiber's id; f runs in it.
fn spawnF(args: []Value) E!Value {
    try arity(args, 3, "fiber-spawn*");
    try @import("lib_sim.zig").guardThread();
    return num.makeLong(try spawn(.thunk, args[0], args[1].truthy(), args[2].truthy()));
}

/// (fiber-park* obj ms interruptible?) -> :unparked or :timeout; ms -1
/// waits for ever. An interruptible wait throws InterruptedException at
/// Thread.interrupt.
fn parkF(args: []Value) E!Value {
    if (args.len != 2 and args.len != 3) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: fiber-park*", .{args.len});
    const ms = try num.toLong(args[1]);
    const lib_sim = @import("lib_sim.zig");
    if (lib_sim.isActive() and ms >= 0) {
        lib_sim.advanceMs(@intCast(ms));
        return @import("ns.zig").kw("timeout");
    }
    const w = if (args.len == 3 and args[2].truthy()) try parkInterruptibly(objKey(args[0]), ms, "") else try park(objKey(args[0]), -1, 0, ms);
    return @import("ns.zig").kw(if (w == .timeout) "timeout" else "unparked");
}

/// (fiber-unpark* obj) -> how many fibers it woke.
fn unparkF(args: []Value) E!Value {
    try arity(args, 1, "fiber-unpark*");
    return num.makeLong(unpark(objKey(args[0])));
}

fn currentF(args: []Value) E!Value {
    try arity(args, 0, "fiber-current*");
    return num.makeLong(idOf(cur));
}

fn aliveF(args: []Value) E!Value {
    try arity(args, 1, "fiber-alive?*");
    const i = slotOf(try num.toLong(args[0])) orelse return Value.bool_(false);
    const s = fibers[i].status;
    return Value.bool_(s == .ready or s == .running or s == .parked);
}

/// (fiber-join* id ms) -> true once the fiber has ended, false at ms.
fn joinF(args: []Value) E!Value {
    try arity(args, 2, "fiber-join*");
    const ms = try num.toLong(args[1]);
    const deadline: i64 = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    var rounds: u64 = 0;
    while (rounds < std.math.maxInt(u64)) : (rounds += 1) {
        const i = slotOf(try num.toLong(args[0])) orelse return Value.bool_(true);
        const s = fibers[i].status;
        if (s == .done or s == .free) return Value.bool_(true);
        if (i == cur) return err.throwf(.IllegalStateException, "a thread cannot join itself", .{});
        const left: i64 = if (deadline < 0) -1 else deadline - sys.milliTimestamp();
        if (deadline >= 0 and left <= 0) return Value.bool_(false);
        _ = try park(@intFromPtr(&fibers[i]), -1, 0, left);
    }
    return Value.bool_(false);
}

// ---------------------------------------------------------------- monitors
// locking: the object's monitor, held by one fiber at a time, reentrant.

const Monitor = struct { obj: usize = 0, owner: usize = 0, holds: u32 = 0 };
var monitors: [limits.monitors_max]Monitor = @splat(.{});

fn monitorOf(obj: usize) ?*Monitor {
    for (&monitors) |*m| if (m.holds > 0 and m.obj == obj) return m;
    return null;
}

/// (monitor-enter* x): waits until no other fiber holds x's monitor.
fn monitorEnter(args: []Value) E!Value {
    try arity(args, 1, "monitor-enter*");
    const obj = objKey(args[0]);
    var rounds: u64 = 0;
    while (rounds < std.math.maxInt(u64)) : (rounds += 1) {
        if (monitorOf(obj)) |m| {
            if (m.owner == cur) {
                m.holds += 1;
                return .nil;
            }
            _ = try park(obj, -1, 0, -1);
            continue;
        }
        for (&monitors) |*m| if (m.holds == 0) {
            m.* = .{ .obj = obj, .owner = cur, .holds = 1 };
            return .nil;
        };
        return err.throwf(.IllegalStateException, "more than {d} monitors held at once (limits.monitors_max)", .{limits.monitors_max});
    }
    return .nil;
}

/// (monitor-exit* x): releases one hold; the last wakes the waiters.
fn monitorExit(args: []Value) E!Value {
    try arity(args, 1, "monitor-exit*");
    const obj = objKey(args[0]);
    const m = monitorOf(obj) orelse return err.throwf(.IllegalMonitorStateException, "current thread does not hold the monitor", .{});
    if (m.owner != cur) return err.throwf(.IllegalMonitorStateException, "current thread does not hold the monitor", .{});
    m.holds -= 1;
    if (m.holds == 0) _ = unpark(obj);
    return .nil;
}

/// (fiber-interrupt* id): Thread.interrupt on fiber id.
fn interruptF(args: []Value) E!Value {
    try arity(args, 1, "fiber-interrupt*");
    if (slotOf(try num.toLong(args[0]))) |i| interrupt(i);
    return .nil;
}

/// (fiber-interrupted?* id clear?) -> fiber id's interrupt flag, cleared
/// when clear? (Thread/interrupted).
fn interruptedF(args: []Value) E!Value {
    try arity(args, 2, "fiber-interrupted?*");
    const i = slotOf(try num.toLong(args[0])) orelse return Value.bool_(false);
    const was = fibers[i].interrupted;
    if (args[1].truthy()) fibers[i].interrupted = false;
    return Value.bool_(was);
}

fn yieldF(args: []Value) E!Value {
    try arity(args, 0, "fiber-yield*");
    try yield();
    return .nil;
}

pub const entries = [_]Entry{
    .{ .name = "fiber-spawn*", .f = spawnF, .internal = true },
    .{ .name = "fiber-park*", .f = parkF, .internal = true },
    .{ .name = "fiber-unpark*", .f = unparkF, .internal = true },
    .{ .name = "fiber-current*", .f = currentF, .internal = true },
    .{ .name = "fiber-alive?*", .f = aliveF, .internal = true },
    .{ .name = "fiber-join*", .f = joinF, .internal = true },
    .{ .name = "fiber-yield*", .f = yieldF, .internal = true },
    .{ .name = "fiber-interrupt*", .f = interruptF, .internal = true },
    .{ .name = "fiber-interrupted?*", .f = interruptedF, .internal = true },
    .{ .name = "monitor-enter*", .f = monitorEnter, .internal = true },
    .{ .name = "monitor-exit*", .f = monitorExit, .internal = true },
};
