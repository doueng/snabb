//! Child processes behind java.lang.Process and babashka.process
//! (clj/process.clj): fork and exec, pipes, waiting, signals. snabb runs
//! one thread, so the copies Java runs on pool threads (feeding :in,
//! collecting :out :string) are pumps here: every call that blocks on a
//! child (a read of its output, a write to its input, waiting for its exit)
//! polls the pumps' descriptors too and services whichever is ready, so a
//! child that fills one pipe while the script waits on another never
//! deadlocks. Names are snabb.impl/proc-*, pump-* and fd-*. Pump buffers
//! are the page allocator's, outside the value heap, each freed when its
//! pump is taken.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const lib_str = @import("lib_str.zig");
const limits = @import("limits.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.implArity;
const strArg = builtins.strArg;
const Value = value.Value;
const E = err.Error;
const posix = std.posix;
const linux = std.os.linux;
const uring = @import("uring.zig");

pub fn initRing() void {
    uring.init();
}

pub fn usingUring() bool {
    return uring.ready;
}

const raw = @import("raw.zig");
const gpa = raw.page;

pub fn errnoString(errnum: c_int) [*:0]const u8 {
    if (errnum < 0 or errnum > 133) return "Unknown error";
    const e: linux.E = @fromBackingInt(@as(u16, @intCast(errnum)));
    return switch (e) {
        .SUCCESS => "No error information",
        .PERM => "Operation not permitted",
        .NOENT => "No such file or directory",
        .SRCH => "No such process",
        .INTR => "Interrupted system call",
        .IO => "I/O error",
        .NXIO => "No such device or address",
        .@"2BIG" => "Argument list too long",
        .NOEXEC => "Exec format error",
        .BADF => "Bad file descriptor",
        .CHILD => "No child process",
        .AGAIN => "Resource temporarily unavailable",
        .NOMEM => "Out of memory",
        .ACCES => "Permission denied",
        .FAULT => "Bad address",
        .BUSY => "Resource busy",
        .EXIST => "File exists",
        .XDEV => "Cross-device link",
        .NODEV => "No such device",
        .NOTDIR => "Not a directory",
        .ISDIR => "Is a directory",
        .INVAL => "Invalid argument",
        .NFILE => "Too many open files in system",
        .MFILE => "No file descriptors available",
        .NOTTY => "Not a tty",
        .TXTBSY => "Text file busy",
        .FBIG => "File too large",
        .NOSPC => "No space left on device",
        .SPIPE => "Invalid seek",
        .ROFS => "Read-only file system",
        .MLINK => "Too many links",
        .PIPE => "Broken pipe",
        .NAMETOOLONG => "Filename too long",
        .NOSYS => "Function not implemented",
        .NOTEMPTY => "Directory not empty",
        .LOOP => "Symbolic link loop",
        .OPNOTSUPP => "Not supported",
        .CONNRESET => "Connection reset by peer",
        .TIMEDOUT => "Operation timed out",
        .CONNREFUSED => "Connection refused",
        else => "Unknown error",
    };
}

fn fdArg(v: Value) E!posix.fd_t {
    const n = try num.toLong(v);
    if (n < 0 or n > std.math.maxInt(i32)) return err.throwf(.IOException, "Stream closed", .{});
    return @intCast(n);
}

fn intArg(v: Value) E!i32 {
    const n = try num.toLong(v);
    if (n < std.math.minInt(i32) or n > std.math.maxInt(i32)) return err.throwf(.IllegalArgumentException, "out of range: {d}", .{n});
    return @intCast(n);
}

/// Java ignores SIGPIPE, so a write to a child that has gone is an
/// IOException, not the end of the script. Children get the default back.
var sigpipe_ignored = false;
pub fn ignoreSigpipe() void {
    if (sigpipe_ignored) return;
    const act = posix.Sigaction{ .handler = .{ .handler = posix.SIG.IGN }, .mask = posix.sigemptyset(), .flags = 0 };
    posix.sigaction(posix.SIG.PIPE, &act, null);
    sigpipe_ignored = true;
}

fn setNonblock(fd: posix.fd_t) void {
    const fl = sys.fcntl(fd, posix.F.GETFL, 0) catch return;
    _ = sys.fcntl(fd, posix.F.SETFL, fl | @as(usize, 1 << @bitOffsetOf(posix.O, "NONBLOCK"))) catch {};
}

// ---------------------------------------------------------------- pumps

const Pump = struct {
    used: bool = false,
    feed: bool = false,
    taking: bool = false,
    /// -1 once the pump has finished and closed its descriptor.
    fd: posix.fd_t = -1,
    data: raw.List(u8) = .empty,
    off: usize = 0,
    /// A capture that passed limits.capture_bytes_max.
    overflow: bool = false,
    /// Generation and async op tracking for io_uring.
    gen: u32 = 0,
    inflight: bool = false,
    polling: bool = false,
};

var pumps: [limits.pumps_max]Pump = @splat(.{});
var active_pumps: usize = 0;
var pump_high: usize = 0;

/// A free pump. With none, waits for another fiber's pump to be taken, as
/// bb has no such limit (lint.bb runs every check's processes at once);
/// gives up after limits.pump_wait_ms, or at once with no other fiber.
fn pumpSlot() E!usize {
    const fiber = @import("lib_fiber.zig");
    const deadline = sys.milliTimestamp() + limits.pump_wait_ms;
    while (true) {
        for (&pumps, 0..) |*p, i| if (!p.used) return i;
        if (!fiber.others() or sys.milliTimestamp() > deadline) break;
        _ = try fiber.park(0, -1, 0, 5);
    }
    return err.throwf(.IOException, "too many process streams pumped at once (limits.pumps_max {d})", .{limits.pumps_max});
}

/// A pump is done: its descriptor closes. A feed frees its slot at once,
/// since nothing takes it; a capture keeps its bytes until taken.
/// Returns whether any parked fiber was woken.
fn finish(p: *Pump) bool {
    const next_gen = p.gen +% 1;
    if (p.fd >= 0) {
        sys.close(p.fd);
        if (active_pumps > 0) active_pumps -= 1;
    }
    p.fd = -1;
    p.gen = next_gen;
    p.inflight = false;
    p.polling = false;
    const woke = @import("lib_fiber.zig").unpark(@intFromPtr(p)) > 0;
    if (p.feed) {
        p.data.deinit(gpa);
        p.* = .{ .gen = next_gen };
    }
    return woke;
}

/// Queue an async IORING_OP_READ or IORING_OP_WRITE for pump I.
fn armPump(i: usize) void {
    const p = &pumps[i];
    if (!p.used or p.fd < 0 or p.inflight or p.polling) return;
    if (p.feed) {
        if (p.off >= p.data.items().len) {
            _ = finish(p);
            return;
        }
        const end = @min(p.data.items().len, p.off + (1 << 16));
        const sqe = uring.getSqe() catch return;
        sqe.prep_write(p.fd, p.data.items()[p.off..end], std.math.maxInt(u64));
        sqe.user_data = (uring.Token{ .kind = .pump_write, .idx = @intCast(i), .gen = p.gen }).toU64();
        p.inflight = true;
    } else {
        const cap_limit = limits.capture_bytes_max + 1;
        if (p.data.items().len >= cap_limit) {
            p.overflow = true;
            _ = finish(p);
            return;
        }
        const rem = cap_limit - p.data.items().len;
        const min_room: usize = @min(rem, 16384);
        if (p.data.unusedCapacitySlice().len < min_room) {
            const want: usize = @min(rem, 1 << 16);
            p.data.ensureUnusedCapacity(gpa, want) catch {
                p.overflow = true;
                _ = finish(p);
                return;
            };
        }
        const unused = p.data.unusedCapacitySlice();
        const slice = unused[0..@min(unused.len, rem)];
        const sqe = uring.getSqe() catch return;
        sqe.prep_read(p.fd, slice, std.math.maxInt(u64));
        sqe.user_data = (uring.Token{ .kind = .pump_read, .idx = @intCast(i), .gen = p.gen }).toU64();
        p.inflight = true;
    }
}

/// Fallback for a pump fd that already had O_NONBLOCK set and returned -EAGAIN.
fn armPumpPoll(i: usize) void {
    const p = &pumps[i];
    if (!p.used or p.fd < 0 or p.polling) return;
    const sqe = uring.getSqe() catch return;
    const mask: u32 = if (p.feed) posix.POLL.OUT else posix.POLL.IN;
    sqe.prep_poll_add(p.fd, mask);
    sqe.user_data = (uring.Token{ .kind = .pump_poll, .idx = @intCast(i), .gen = p.gen }).toU64();
    p.polling = true;
}

/// One step of pump P whose descriptor is ready: a write or a read, as
/// much as the pipe takes or gives without blocking.
fn service(p: *Pump) void {
    if (p.feed) {
        if (p.off >= p.data.items().len) {
            _ = finish(p);
            return;
        }
        const n = sys.write(p.fd, p.data.items()[p.off..]) catch |e| switch (e) {
            error.WouldBlock => return,
            // The child stopped reading: Java's copy fails and closes too.
            else => {
                _ = finish(p);
                return;
            },
        };
        p.off += n;
        if (p.off >= p.data.items().len) _ = finish(p);
    } else {
        var buf: [1 << 16]u8 = undefined;
        const n = @import("rt.zig").readFd(p.fd, &buf) catch |e| switch (e) {
            error.WouldBlock => return,
            else => {
                _ = finish(p);
                return;
            },
        };
        if (n == 0) {
            _ = finish(p);
            return;
        }
        if (p.data.items().len + n > limits.capture_bytes_max) {
            p.overflow = true;
            _ = finish(p);
            return;
        }
        p.data.appendSlice(gpa, buf[0..n]) catch {
            p.overflow = true;
            _ = finish(p);
            return;
        };
    }
}

// ---------------------------------------------------------------- watched descriptors
// A server in Clojure (clj/httpkit_server.clj) watches its listening and
// connected sockets here. Every wait of the one thread (a child's output or
// exit, Thread/sleep, an undelivered promise: idle) polls them with the
// pumps, and calls the watch hook with each that is ready, so the server
// answers while the script waits, as its threads would in bb. Each ready
// descriptor's hook runs in a fiber of its own, so a handler that waits
// lets the other connections be served; a descriptor is not polled again
// until its hook ends, so one connection's hooks never overlap.

const WatchSlot = struct {
    fd: posix.fd_t = 0,
    used: bool = false,
    armed: bool = false,
    gen: u32 = 0,
};

var watched: [limits.watch_fds_max]WatchSlot = @splat(.{});
var watch_count: usize = 0;
var watch_high: usize = 0;
var armed_watches: usize = 0;
/// (fn [fd]) called for a watched descriptor that is ready to read.
pub var watch_hook: Value = .nil;
/// The watched descriptors whose hook is running.
var hooked: [limits.watch_fds_max]posix.fd_t = undefined;
var hooked_len: usize = 0;

const FiberOp = enum(u8) { poll, read, write };

const FiberPoll = struct {
    fd: posix.fd_t = 0,
    events: i16 = 0,
    op: FiberOp = .poll,
    armed: bool = false,
    fallback_poll: bool = false,
    canceling: bool = false,
    gen: u32 = 0,
};
var fiber_polls: [limits.fibers_max]FiberPoll = @splat(.{});
var fiber_poll_high: usize = 0;
var armed_fibers: usize = 0;

pub fn armFiber(slot: usize, fd: posix.fd_t, events: i16) void {
    if (!uring.ready or slot >= fiber_polls.len) return;
    const fp = &fiber_polls[slot];
    if (fp.armed) {
        if (fp.op == .poll and fp.fd == fd and fp.events == events) return;
        disarmFiber(slot);
    }
    const sqe = uring.getSqe() catch return;
    sqe.prep_poll_add(fd, @intCast(@as(u16, @bitCast(events))));
    sqe.user_data = (uring.Token{ .kind = .fiber, .idx = @intCast(slot), .gen = fp.gen }).toU64();
    fp.fd = fd;
    fp.events = events;
    fp.op = .poll;
    fp.armed = true;
    fp.fallback_poll = false;
    armed_fibers += 1;
    if (slot + 1 > fiber_poll_high) fiber_poll_high = slot + 1;
}

pub fn armFiberRead(slot: usize, fd: posix.fd_t, buf: []u8) void {
    if (!uring.ready or slot >= fiber_polls.len or buf.len == 0) return;
    const fp = &fiber_polls[slot];
    if (fp.armed) {
        if (fp.fd == fd and (fp.op == .read or (fp.op == .poll and fp.fallback_poll))) return;
        disarmFiber(slot);
    }
    const sqe = uring.getSqe() catch return;
    sqe.prep_read(fd, buf, std.math.maxInt(u64));
    sqe.user_data = (uring.Token{ .kind = .fiber_io, .idx = @intCast(slot), .gen = fp.gen }).toU64();
    fp.fd = fd;
    fp.events = posix.POLL.IN;
    fp.op = .read;
    fp.armed = true;
    fp.fallback_poll = false;
    armed_fibers += 1;
    if (slot + 1 > fiber_poll_high) fiber_poll_high = slot + 1;
}

pub fn armFiberWrite(slot: usize, fd: posix.fd_t, data: []const u8) void {
    if (!uring.ready or slot >= fiber_polls.len or data.len == 0) return;
    const fp = &fiber_polls[slot];
    if (fp.armed) {
        if (fp.fd == fd and (fp.op == .write or (fp.op == .poll and fp.fallback_poll))) return;
        disarmFiber(slot);
    }
    const sqe = uring.getSqe() catch return;
    sqe.prep_write(fd, data, std.math.maxInt(u64));
    sqe.user_data = (uring.Token{ .kind = .fiber_io, .idx = @intCast(slot), .gen = fp.gen }).toU64();
    fp.fd = fd;
    fp.events = posix.POLL.OUT;
    fp.op = .write;
    fp.armed = true;
    fp.fallback_poll = false;
    armed_fibers += 1;
    if (slot + 1 > fiber_poll_high) fiber_poll_high = slot + 1;
}

/// Cancels an inflight proactive fiber_io read/write and waits until its CQE
/// has been reaped so the kernel can no longer touch the fiber's stack buffer.
fn cancelAndWaitFiberIo(slot: usize) void {
    const fp = &fiber_polls[slot];
    std.debug.assert(fp.armed and fp.op != .poll);
    fp.canceling = true;
    const tok = (uring.Token{ .kind = .fiber_io, .idx = @intCast(slot), .gen = fp.gen }).toU64();
    _ = uring.cancel(tok);
    var rounds: u32 = 0;
    while (fp.armed and rounds < 1_000_000) : (rounds += 1) {
        const min_c: u32 = if (uring.ring.cq_ready() == 0) 1 else 0;
        uring.enter(min_c, -1) catch break;
        drainUringCqesNoSpawn();
    }
    if (fp.armed) {
        fp.armed = false;
        if (armed_fibers > 0) armed_fibers -= 1;
    }
    fp.canceling = false;
    fp.fallback_poll = false;
    fp.gen +%= 1;
}

pub fn disarmFiber(slot: usize) void {
    if (!uring.ready or slot >= fiber_polls.len) return;
    const fp = &fiber_polls[slot];
    if (!fp.armed) return;
    if (fp.op == .poll) {
        _ = uring.cancel((uring.Token{ .kind = .fiber, .idx = @intCast(slot), .gen = fp.gen }).toU64());
        fp.gen +%= 1;
        fp.armed = false;
        fp.fallback_poll = false;
        std.debug.assert(armed_fibers > 0);
        armed_fibers -= 1;
        uring.flush();
    } else {
        cancelAndWaitFiberIo(slot);
    }
}

/// Called by rt.closeFd before closing FD: cancels any armed io_uring ops
/// on FD, flushes cancellations so kernel file references drop before close(2),
/// and wakes parked fibers waiting on it (matching poll's POLLNVAL).
pub fn onCloseFd(fd: posix.fd_t) void {
    if (!uring.ready) return;
    var needs_flush = false;
    for (watched[0..watch_high], 0..) |*w, k| {
        if (w.used and w.fd == fd and w.armed) {
            _ = uring.cancel((uring.Token{ .kind = .watch, .idx = @intCast(k), .gen = w.gen }).toU64());
            w.gen +%= 1;
            w.armed = false;
            std.debug.assert(armed_watches > 0);
            armed_watches -= 1;
            needs_flush = true;
        }
    }
    for (fiber_polls[0..fiber_poll_high], 0..) |*fp, i| {
        if (!fp.armed or fp.fd != fd) continue;
        if (fp.op == .poll) {
            _ = uring.cancel((uring.Token{ .kind = .fiber, .idx = @intCast(i), .gen = fp.gen }).toU64());
            fp.gen +%= 1;
            fp.armed = false;
            fp.fallback_poll = false;
            std.debug.assert(armed_fibers > 0);
            armed_fibers -= 1;
            needs_flush = true;
            _ = @import("lib_fiber.zig").wakeFd(i, posix.POLL.NVAL);
        } else {
            cancelAndWaitFiberIo(i);
            needs_flush = false;
            _ = @import("lib_fiber.zig").completeFdIo(i, -@as(i32, @backingInt(linux.E.BADF)));
        }
    }
    if (needs_flush) uring.flush();
}

fn inHook(fd: posix.fd_t) bool {
    return std.mem.indexOfScalar(posix.fd_t, hooked[0..hooked_len], fd) != null;
}

fn watching() bool {
    if (watch_hook == .nil or watch_count == 0) return false;
    for (watched[0..watch_high]) |w| if (w.used and !inHook(w.fd)) return true;
    return false;
}

/// A watched descriptor's hook, run in a fiber of its own (lib_fiber.zig)
/// so that it may wait.
pub fn runHook(fd: Value) E!void {
    const d: posix.fd_t = @intCast(try num.toLong(fd));
    defer if (std.mem.indexOfScalar(posix.fd_t, hooked[0..hooked_len], d)) |i| {
        hooked[i] = hooked[hooked_len - 1];
        hooked_len -= 1;
    };
    _ = try @import("eval.zig").call(watch_hook, &.{fd});
}

/// Whether a poll has anything to serve: a live pump or a watched
/// descriptor outside a hook.
pub fn hasWork() bool {
    if (active_pumps > 0) return true;
    return watching();
}

fn hasArmed() bool {
    return armed_fibers > 0 or active_pumps > 0 or armed_watches > 0;
}

fn armPendingUring() void {
    if (active_pumps > 0) {
        for (pumps[0..pump_high], 0..) |*p, i| {
            if (p.used and p.fd >= 0 and !p.inflight and !p.polling) armPump(i);
        }
    }
    if (watch_count > 0 and watch_hook != .nil and @import("lib_fiber.zig").canSpawn()) {
        for (watched[0..watch_high], 0..) |*w, k| {
            if (!w.used or w.armed or inHook(w.fd)) continue;
            const sqe = uring.getSqe() catch break;
            sqe.prep_poll_add(w.fd, posix.POLL.IN);
            sqe.user_data = (uring.Token{ .kind = .watch, .idx = @intCast(k), .gen = w.gen }).toU64();
            w.armed = true;
            armed_watches += 1;
        }
    }
}

const CqeEffect = struct {
    woke_fiber: bool = false,
    pump_progress: bool = false,
};

fn handleFiberCqe(tok: uring.Token, res: i32) CqeEffect {
    if (tok.idx >= fiber_polls.len) return .{};
    const fp = &fiber_polls[tok.idx];
    if (!fp.armed or fp.op != .poll or fp.gen != tok.gen) return .{};
    fp.armed = false;
    fp.fallback_poll = false;
    std.debug.assert(armed_fibers > 0);
    armed_fibers -= 1;
    const revents: i16 = if (res < 0) blk: {
        const e: linux.E = @fromBackingInt(@intCast(-res));
        if (e == .CANCELED) return .{};
        break :blk posix.POLL.NVAL;
    } else @intCast(res & 0x7fff);
    return .{ .woke_fiber = @import("lib_fiber.zig").wakeFd(tok.idx, revents) };
}

fn handleFiberIoCqe(tok: uring.Token, res: i32) CqeEffect {
    if (tok.idx >= fiber_polls.len) return .{};
    const fp = &fiber_polls[tok.idx];
    if (!fp.armed or fp.op == .poll or fp.gen != tok.gen) return .{};
    const was_op = fp.op;
    const was_fd = fp.fd;
    const was_events = fp.events;
    const canceling = fp.canceling;
    fp.armed = false;
    std.debug.assert(armed_fibers > 0);
    armed_fibers -= 1;
    if (res >= 0) {
        return .{ .woke_fiber = @import("lib_fiber.zig").completeFdIo(tok.idx, res) };
    }
    const e: linux.E = @fromBackingInt(@intCast(-res));
    if (e == .CANCELED or canceling) return .{};
    if (e == .AGAIN or e == .INTR) {
        // O_NONBLOCK fd or signal interrupt: fall back to POLL_ADD; when it
        // fires, parkRead/parkWrite sees io_fallback_poll and performs read/write.
        _ = was_op;
        const sqe = uring.getSqe() catch {
            return .{ .woke_fiber = @import("lib_fiber.zig").wakeFd(tok.idx, was_events) };
        };
        fp.gen +%= 1;
        sqe.prep_poll_add(was_fd, @intCast(@as(u16, @bitCast(was_events))));
        sqe.user_data = (uring.Token{ .kind = .fiber, .idx = tok.idx, .gen = fp.gen }).toU64();
        fp.op = .poll;
        fp.armed = true;
        fp.fallback_poll = true;
        armed_fibers += 1;
        return .{};
    }
    return .{ .woke_fiber = @import("lib_fiber.zig").completeFdIo(tok.idx, res) };
}

fn handlePumpReadCqe(tok: uring.Token, res: i32) CqeEffect {
    if (tok.idx >= pumps.len) return .{};
    const p = &pumps[tok.idx];
    if (!p.used or p.fd < 0 or p.gen != tok.gen) return .{};
    p.inflight = false;
    if (res == 0) {
        return .{ .woke_fiber = finish(p), .pump_progress = true };
    }
    if (res > 0) {
        p.data.extendLen(@intCast(res));
        if (p.data.items().len > limits.capture_bytes_max) {
            p.overflow = true;
            return .{ .woke_fiber = finish(p), .pump_progress = true };
        }
        armPump(tok.idx);
        return .{ .pump_progress = true };
    }
    const e: linux.E = @fromBackingInt(@intCast(-res));
    if (e == .INTR) {
        armPump(tok.idx);
        return .{ .pump_progress = true };
    }
    if (e == .AGAIN) {
        armPumpPoll(tok.idx);
        return .{ .pump_progress = true };
    }
    return .{ .woke_fiber = finish(p), .pump_progress = true };
}

fn handlePumpWriteCqe(tok: uring.Token, res: i32) CqeEffect {
    if (tok.idx >= pumps.len) return .{};
    const p = &pumps[tok.idx];
    if (!p.used or p.fd < 0 or p.gen != tok.gen) return .{};
    p.inflight = false;
    if (res <= 0) {
        const e: linux.E = if (res < 0) @fromBackingInt(@intCast(-res)) else .PIPE;
        if (e == .INTR) {
            armPump(tok.idx);
            return .{ .pump_progress = true };
        }
        if (e == .AGAIN) {
            armPumpPoll(tok.idx);
            return .{ .pump_progress = true };
        }
        return .{ .woke_fiber = finish(p), .pump_progress = true };
    }
    p.off += @intCast(res);
    if (p.off >= p.data.items().len) {
        return .{ .woke_fiber = finish(p), .pump_progress = true };
    }
    armPump(tok.idx);
    return .{ .pump_progress = true };
}

fn handlePumpPollCqe(tok: uring.Token, res: i32) CqeEffect {
    if (tok.idx >= pumps.len) return .{};
    const p = &pumps[tok.idx];
    if (!p.used or p.fd < 0 or p.gen != tok.gen) return .{};
    p.polling = false;
    if (res < 0) {
        const e: linux.E = @fromBackingInt(@intCast(-res));
        if (e == .CANCELED) return .{};
        return .{ .woke_fiber = finish(p), .pump_progress = true };
    }
    service(p);
    if (p.fd >= 0) {
        armPumpPoll(tok.idx);
        return .{ .pump_progress = true };
    }
    return .{ .woke_fiber = true, .pump_progress = true };
}

fn handleWatchCqe(tok: uring.Token, res: i32, allow_spawn: bool) E!CqeEffect {
    if (tok.idx >= watched.len) return .{};
    const w = &watched[tok.idx];
    if (!w.used or !w.armed or w.gen != tok.gen) return .{};
    w.armed = false;
    std.debug.assert(armed_watches > 0);
    armed_watches -= 1;
    if (res < 0) {
        const e: linux.E = @fromBackingInt(@intCast(-res));
        if (e == .CANCELED) return .{};
    }
    if (!allow_spawn) return .{};
    if (watch_hook != .nil and !inHook(w.fd) and hooked_len < hooked.len and @import("lib_fiber.zig").canSpawn()) {
        hooked[hooked_len] = w.fd;
        hooked_len += 1;
        _ = @import("lib_fiber.zig").spawn(.hook, try num.makeLong(w.fd), true, false) catch |e| {
            hooked_len -= 1;
            return e;
        };
        return .{ .woke_fiber = true };
    }
    return .{};
}

fn handleCqe(cqe: linux.io_uring_cqe) E!CqeEffect {
    const tok = uring.Token.fromU64(cqe.user_data);
    return switch (tok.kind) {
        .none, .cancel => .{},
        .fiber => handleFiberCqe(tok, cqe.res),
        .fiber_io => handleFiberIoCqe(tok, cqe.res),
        .pump_read => handlePumpReadCqe(tok, cqe.res),
        .pump_write => handlePumpWriteCqe(tok, cqe.res),
        .pump_poll => handlePumpPollCqe(tok, cqe.res),
        .watch => handleWatchCqe(tok, cqe.res, true),
    };
}

fn drainUringCqes() E!CqeEffect {
    var cqes: [64]linux.io_uring_cqe = undefined;
    var eff = CqeEffect{};
    var batches: u32 = 0;
    while (batches < 1024) : (batches += 1) {
        const n = uring.ring.copy_cqes(&cqes, 0) catch break;
        if (n == 0) break;
        for (cqes[0..n]) |cqe| {
            const e = try handleCqe(cqe);
            if (e.woke_fiber) eff.woke_fiber = true;
            if (e.pump_progress) eff.pump_progress = true;
        }
    }
    return eff;
}

/// Infallible CQE drain used while synchronously waiting for a cancelled
/// fiber_io op: handles all fiber/pump completions and disarms watched fds
/// without spawning (level-triggered watches re-arm on the next uringRound).
fn drainUringCqesNoSpawn() void {
    var cqes: [64]linux.io_uring_cqe = undefined;
    var batches: u32 = 0;
    while (batches < 1024) : (batches += 1) {
        const n = uring.ring.copy_cqes(&cqes, 0) catch break;
        if (n == 0) break;
        for (cqes[0..n]) |cqe| {
            const tok = uring.Token.fromU64(cqe.user_data);
            switch (tok.kind) {
                .none, .cancel => {},
                .fiber => _ = handleFiberCqe(tok, cqe.res),
                .fiber_io => _ = handleFiberIoCqe(tok, cqe.res),
                .pump_read => _ = handlePumpReadCqe(tok, cqe.res),
                .pump_write => _ = handlePumpWriteCqe(tok, cqe.res),
                .pump_poll => _ = handlePumpPollCqe(tok, cqe.res),
                .watch => _ = handleWatchCqe(tok, cqe.res, false) catch unreachable,
            }
        }
    }
}

/// One io_uring round for all armed fibers, pumps and watched sockets, up to
/// MS (0 = peek without blocking, negative = no limit). Returns true when any
/// fiber woke, pump made progress, or watch hook started.
pub fn uringRound(ms: i32) E!bool {
    sweepChildren();
    defer sweepChildren();
    armPendingUring();
    if (ms == 0) {
        uring.enter(0, 0) catch return err.throwf(.IOException, "io_uring enter failed", .{});
        const eff = try drainUringCqes();
        return eff.woke_fiber or eff.pump_progress;
    }
    const deadline_ns: u64 = if (ms > 0) sys.monotonicNs() + @as(u64, @intCast(ms)) * std.time.ns_per_ms else 0;
    var rounds: u64 = 0;
    while (rounds < std.math.maxInt(u32)) : (rounds += 1) {
        armPendingUring();
        if (!hasArmed() and uring.ring.cq_ready() == 0) {
            if (uring.ring.sq_ready() > 0) {
                uring.enter(0, 0) catch {};
                const eff = try drainUringCqes();
                if (eff.woke_fiber) return true;
            }
            if (ms > 0) {
                const now = sys.monotonicNs();
                if (now < deadline_ns) sys.sleep(deadline_ns - now);
            }
            return false;
        }
        if (uring.ring.cq_ready() == 0) {
            var rem_ns: i64 = -1;
            if (ms > 0) {
                const now = sys.monotonicNs();
                if (now >= deadline_ns) return false;
                rem_ns = @intCast(@min(deadline_ns - now, @as(u64, std.math.maxInt(i64))));
            }
            uring.enter(1, rem_ns) catch return err.throwf(.IOException, "io_uring enter failed", .{});
        }
        const eff = try drainUringCqes();
        if (eff.woke_fiber) return true;
        if (ms > 0 and sys.monotonicNs() >= deadline_ns) return false;
    }
    return false;
}

/// One poll for the descriptors in waits (their revents set), every live
/// pump and, outside a hook, every watched descriptor, for up to MS
/// (negative: no limit). Ready pumps are serviced; the first ready
/// watched descriptor gets a fiber running its hook. Whether anything was
/// ready. Fallback when io_uring is unavailable.
pub fn pollRound(waits: []posix.pollfd, ms: i32) E!bool {
    sweepChildren();
    defer sweepChildren();
    const cap = limits.fibers_max + limits.pumps_max + limits.watch_fds_max;
    var fds: [cap]posix.pollfd = undefined;
    var owner: [cap]?*Pump = undefined;
    std.debug.assert(waits.len <= limits.fibers_max);
    var n: usize = 0;
    for (waits) |w| {
        fds[n] = .{ .fd = w.fd, .events = w.events, .revents = 0 };
        owner[n] = null;
        n += 1;
    }
    const first_w = n;
    // With every fiber slot taken, a ready socket's hook could not start:
    // leave the sockets out until a fiber ends, as a server's accept waits
    // for a free thread. Polling them would return at once, again and again,
    // and spawning would fail into a fiber that cannot take the error.
    if (watch_count > 0 and watch_hook != .nil and @import("lib_fiber.zig").canSpawn()) {
        for (watched[0..watch_high]) |w| {
            if (!w.used or inHook(w.fd)) continue;
            fds[n] = .{ .fd = w.fd, .events = posix.POLL.IN, .revents = 0 };
            owner[n] = null;
            n += 1;
        }
    }
    if (active_pumps > 0) {
        for (pumps[0..pump_high]) |*p| if (p.used and p.fd >= 0) {
            fds[n] = .{ .fd = p.fd, .events = if (p.feed) posix.POLL.OUT else posix.POLL.IN, .revents = 0 };
            owner[n] = p;
            n += 1;
        };
    }
    if (n == 0) {
        // Nothing to poll: a timed wait still takes its time.
        if (ms > 0) sys.sleep(@as(u64, @intCast(ms)) * std.time.ns_per_ms);
        return false;
    }
    const got = posix.poll(fds[0..n], ms) catch return err.throwf(.IOException, "poll failed", .{});
    if (got == 0) return false;
    for (waits, 0..) |*w, k| w.revents = fds[k].revents;
    for (fds[first_w..n], owner[first_w..n]) |f, o| {
        if (f.revents == 0) continue;
        if (o) |p| {
            service(p);
        } else if (hooked_len < hooked.len and @import("lib_fiber.zig").canSpawn()) {
            hooked[hooked_len] = f.fd;
            hooked_len += 1;
            _ = @import("lib_fiber.zig").spawn(.hook, try num.makeLong(f.fd), true, false) catch |e| {
                hooked_len -= 1;
                return e;
            };
        }
    }
    return true;
}

/// Waits up to MS (negative: no limit) for EXTRA, while other fibers run
/// and every pump and watched descriptor is served; true when EXTRA is
/// ready, false on timeout. With no EXTRA and MS 0 it returns after one
/// round; with no EXTRA and MS > 0, after MS.
fn drive(extra: ?posix.pollfd, ms: i32) E!bool {
    const x = extra orelse posix.pollfd{ .fd = -1, .events = 0, .revents = 0 };
    const w = try @import("lib_fiber.zig").park(0, x.fd, x.events, ms);
    return w == .fd;
}

/// Waits MS milliseconds (Thread/sleep, a promise's deref), serving the
/// pumps and the watched descriptors meanwhile.
pub fn idle(ms: i64) E!void {
    if (ms <= 0) return;
    _ = try @import("lib_fiber.zig").park(0, -1, 0, ms);
}

// ---------------------------------------------------------------- signals
// sun.misc.Signal/handle (clj/jdk.clj): the C handler writes the signal's
// number to a self-pipe, which the script watches like a socket, so its
// Clojure handler runs at the next wait, where bb's runs on a thread of its
// own at once.

var sig_pipe: [2]posix.fd_t = .{ -1, -1 };

fn onSignal(sig: posix.SIG) callconv(.c) void {
    const b = [1]u8{@intCast(@backingInt(sig) & 0xff)};
    _ = std.os.linux.write(sig_pipe[1], &b, 1);
}

/// (signal-catch* signum) -> the self-pipe's read end, after signum's
/// handler is set to write to it.
fn signalCatch(args: []Value) E!Value {
    try arity(args, 1, "signal-catch*");
    const sig = try intArg(args[0]);
    if (sig <= 0 or sig >= 32 or sig == @backingInt(posix.SIG.KILL) or sig == @backingInt(posix.SIG.STOP))
        return err.throwf(.IllegalArgumentException, "Signal already used by VM or OS: {d}", .{sig});
    if (sig_pipe[0] < 0) {
        sig_pipe = sys.pipe2(.{ .CLOEXEC = true, .NONBLOCK = true }) catch return err.throwf(.IOException, "pipe failed", .{});
    }
    const act = posix.Sigaction{ .handler = .{ .handler = onSignal }, .mask = posix.sigemptyset(), .flags = posix.SA.RESTART };
    posix.sigaction(@fromBackingInt(@intCast(sig)), &act, null);
    return num.makeLong(sig_pipe[0]);
}

/// (signal-ignored?* signum) -> whether signum is ignored now, as it is
/// from launch under nohup: the JVM then sets no handler of its own.
fn signalIgnored(args: []Value) E!Value {
    try arity(args, 1, "signal-ignored?*");
    const sig = try intArg(args[0]);
    if (sig <= 0 or sig >= 32) return .false;
    var old: posix.Sigaction = undefined;
    posix.sigaction(@fromBackingInt(@intCast(sig)), null, &old);
    return Value.bool_(old.handler.handler == posix.SIG.IGN);
}

/// (signal-reset* signum ignore?): signum back to its default action, or
/// ignored.
fn signalReset(args: []Value) E!Value {
    try arity(args, 2, "signal-reset*");
    const sig = try intArg(args[0]);
    if (sig <= 0 or sig >= 32 or sig == @backingInt(posix.SIG.KILL) or sig == @backingInt(posix.SIG.STOP))
        return err.throwf(.IllegalArgumentException, "Signal already used by VM or OS: {d}", .{sig});
    const act = posix.Sigaction{ .handler = .{ .handler = if (args[1].truthy()) posix.SIG.IGN else posix.SIG.DFL }, .mask = posix.sigemptyset(), .flags = 0 };
    posix.sigaction(@fromBackingInt(@intCast(sig)), &act, null);
    return .nil;
}

/// (watch-fd* fd) and (unwatch-fd* fd): a server's sockets.
fn watchFd(args: []Value) E!Value {
    try arity(args, 1, "watch-fd*");
    const fd = try fdArg(args[0]);
    for (watched[0..watch_high]) |w| if (w.used and w.fd == fd) return .nil;
    for (&watched, 0..) |*w, k| if (!w.used) {
        w.* = .{ .fd = fd, .used = true, .armed = false, .gen = w.gen +% 1 };
        watch_count += 1;
        if (k + 1 > watch_high) watch_high = k + 1;
        return .nil;
    };
    return err.throwf(.IOException, "more than {d} watched sockets (limits.watch_fds_max)", .{watched.len});
}

fn unwatchFd(args: []Value) E!Value {
    try arity(args, 1, "unwatch-fd*");
    const fd = try fdArg(args[0]);
    for (watched[0..watch_high], 0..) |*w, k| if (w.used and w.fd == fd) {
        if (w.armed) {
            _ = uring.cancel((uring.Token{ .kind = .watch, .idx = @intCast(k), .gen = w.gen }).toU64());
            std.debug.assert(armed_watches > 0);
            armed_watches -= 1;
            uring.flush();
        }
        w.gen +%= 1;
        w.used = false;
        w.armed = false;
        std.debug.assert(watch_count > 0);
        watch_count -= 1;
        return .nil;
    };
    return .nil;
}

/// (set-watch-hook* f): the fn called with each ready watched descriptor.
fn setWatchHook(args: []Value) E!Value {
    try arity(args, 1, "set-watch-hook*");
    watch_hook = args[0];
    return .nil;
}

/// (idle* ms): waits MS, serving what is watched.
fn idleF(args: []Value) E!Value {
    try arity(args, 1, "idle*");
    try idle(try num.toLong(args[0]));
    return .nil;
}

/// Runs the pumps until pump I has finished.
fn drain(i: usize) E!void {
    const p = &pumps[i];
    var rounds: u64 = 0;
    if (uring.ready) {
        while (p.fd >= 0 and rounds < std.math.maxInt(u32)) : (rounds += 1) {
            if (!p.inflight and !p.polling) armPump(i);
            _ = try @import("lib_fiber.zig").park(@intFromPtr(p), -1, 0, -1);
        }
        return;
    }
    while (p.fd >= 0 and rounds < std.math.maxInt(u32)) : (rounds += 1) {
        _ = try drive(.{ .fd = p.fd, .events = if (p.feed) posix.POLL.OUT else posix.POLL.IN, .revents = 0 }, -1);
        if (p.fd >= 0) service(p);
    }
}

/// (pump-feed* fd bytes) -> nil; a pump writes BYTES to FD, then closes
/// it and frees itself.
fn pumpFeed(args: []Value) E!Value {
    try arity(args, 2, "pump-feed*");
    ignoreSigpipe();
    const fd = try fdArg(args[0]);
    const bytes = try lib_str.bytesArg(args[1]);
    if (bytes.len == 0) {
        sys.close(fd);
        return .nil;
    }
    const i = try pumpSlot();
    var data: raw.List(u8) = .empty;
    data.appendSlice(gpa, bytes) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{});
    const next_gen = pumps[i].gen +% 1;
    active_pumps += 1;
    if (i + 1 > pump_high) pump_high = i + 1;
    if (uring.ready) {
        pumps[i] = .{ .used = true, .feed = true, .fd = fd, .data = data, .gen = next_gen };
        armPump(i);
        uring.enter(0, 0) catch {};
        if (uring.ring.cq_ready() > 0) _ = try drainUringCqes();
    } else {
        setNonblock(fd);
        pumps[i] = .{ .used = true, .feed = true, .fd = fd, .data = data, .gen = next_gen };
        service(&pumps[i]);
    }
    return .nil;
}

/// (pump-capture* fd) -> a pump reading FD to its end.
fn pumpCapture(args: []Value) E!Value {
    try arity(args, 1, "pump-capture*");
    const fd = try fdArg(args[0]);
    const i = try pumpSlot();
    const next_gen = pumps[i].gen +% 1;
    active_pumps += 1;
    if (i + 1 > pump_high) pump_high = i + 1;
    if (uring.ready) {
        pumps[i] = .{ .used = true, .fd = fd, .gen = next_gen };
        armPump(i);
    } else {
        setNonblock(fd);
        pumps[i] = .{ .used = true, .fd = fd, .gen = next_gen };
    }
    return num.makeLong(@intCast(i));
}

/// (pump-take* id) -> once capture ID has finished, what it read as a
/// byte[]; frees the pump.
fn pumpTake(args: []Value) E!Value {
    try arity(args, 1, "pump-take*");
    const id = try num.toLong(args[0]);
    if (id < 0 or id >= limits.pumps_max or !pumps[@intCast(id)].used or pumps[@intCast(id)].feed or pumps[@intCast(id)].taking) return err.throwf(.IllegalStateException, "no pump {d}", .{id});
    const i: usize = @intCast(id);
    pumps[i].taking = true;
    errdefer pumps[i].taking = false;
    try drain(i);
    const p = &pumps[i];
    defer {
        const next_gen = p.gen +% 1;
        p.data.deinit(gpa);
        p.* = .{ .gen = next_gen };
    }
    if (p.overflow) return err.throwf(.OutOfMemoryError, "process output past limits.capture_bytes_max ({d} bytes)", .{limits.capture_bytes_max});
    return lib_str.byteArray(p.data.items());
}

// ---------------------------------------------------------------- descriptors

/// (fd-read* fd max) -> up to MAX bytes as a byte[] once some came, nil
/// at end of stream; the pumps run while it waits.
fn fdRead(args: []Value) E!Value {
    try arity(args, 2, "fd-read*");
    const fd = try fdArg(args[0]);
    const max: usize = @intCast(@max(1, @min(try num.toLong(args[1]), 1 << 16)));
    var buf: [1 << 16]u8 = undefined;
    switch (try @import("lib_fiber.zig").parkRead(fd, buf[0..max], -1)) {
        .ok => |got| {
            if (got == 0) return .nil;
            return lib_str.byteArray(buf[0..got]);
        },
        .timeout => return lib_str.byteArray(""),
        .err => |e| switch (e) {
            .AGAIN => return lib_str.byteArray(""),
            .BADF, .INVAL => return err.throwf(.IOException, "Stream Closed", .{}),
            else => return err.throwf(.IOException, "{s}", .{@tagName(e)}),
        },
    }
}

/// (fd-available* fd) -> the bytes readable without blocking.
fn fdAvailable(args: []Value) E!Value {
    try arity(args, 1, "fd-available*");
    const fd = try fdArg(args[0]);
    var n: c_int = 0;
    if (linux.ioctl(fd, linux.T.FIONREAD, @intFromPtr(&n)) != 0) return num.makeLong(0);
    return num.makeLong(n);
}

/// (fd-write* fd bytes) -> nil once all are written; the pumps run while
/// the pipe is full. IOException Broken pipe when the reader has gone.
fn fdWrite(args: []Value) E!Value {
    try arity(args, 2, "fd-write*");
    ignoreSigpipe();
    const fd = try fdArg(args[0]);
    const bytes = try lib_str.bytesArg(args[1]);
    var off: usize = 0;
    var rounds: u64 = 0;
    while (off < bytes.len and rounds < std.math.maxInt(u32)) : (rounds += 1) {
        const chunk = bytes[off..@min(bytes.len, off + (1 << 16))];
        switch (try @import("lib_fiber.zig").parkWrite(fd, chunk, -1)) {
            .ok => |k| off += k,
            .timeout => continue,
            .err => |e| switch (e) {
                .AGAIN => continue,
                .PIPE => return err.throwf(.IOException, "Broken pipe", .{}),
                else => return err.throwf(.IOException, "{s}", .{@tagName(e)}),
            },
        }
    }
    return .nil;
}

/// (fd-writer* fd) -> a java.io.Writer writing to FD unbuffered, as io/writer
/// over a child's stdin (lib_str.makeWriter); closing it closes FD.
fn fdWriter(args: []Value) E!Value {
    try arity(args, 1, "fd-writer*");
    ignoreSigpipe();
    const fd = try fdArg(args[0]);
    if (fd < 3 or fd >= lib_str.closed_writer) return err.throwf(.IOException, "Stream closed", .{});
    return lib_str.makeWriter(@intCast(fd));
}

/// (fd-drain* fd) -> what a pipe holds now, as a byte[], with fd closed,
/// as Java's reaper drains a child's unread stdout and stderr when it
/// exits (ProcessPipeInputStream.processExited). Reads only what FIONREAD
/// reports, so it never waits. nil, and fd left open, while another fiber
/// waits on fd or has woken for it: its read comes first.
fn fdDrain(args: []Value) E!Value {
    try arity(args, 1, "fd-drain*");
    const fd = try fdArg(args[0]);
    if (@import("lib_fiber.zig").waitsOn(fd)) return .nil;
    var data: raw.List(u8) = .empty;
    defer data.deinit(gpa);
    var buf: [1 << 16]u8 = undefined;
    var rounds: usize = 0;
    while (rounds < limits.capture_bytes_max / buf.len) : (rounds += 1) {
        var n: c_int = 0;
        if (linux.ioctl(fd, linux.T.FIONREAD, @intFromPtr(&n)) != 0 or n <= 0) break;
        const want: usize = @min(buf.len, @as(usize, @intCast(n)));
        const got = posix.read(fd, buf[0..want]) catch break;
        if (got == 0) break;
        data.appendSlice(gpa, buf[0..got]) catch return err.throwf(.OutOfMemoryError, "no memory to drain a pipe", .{});
    }
    @import("rt.zig").closeFd(fd);
    return lib_str.byteArray(data.items());
}

fn fdClose(args: []Value) E!Value {
    try arity(args, 1, "fd-close*");
    const n = try num.toLong(args[0]);
    if (n >= 0) @import("rt.zig").closeFd(@intCast(n));
    return .nil;
}

/// (fd-open* path mode) -> a descriptor for a redirect: mode 0 reads, 1
/// writes from the start, 2 appends. FileNotFoundException as Java's.
fn fdOpen(args: []Value) E!Value {
    try arity(args, 2, "fd-open*");
    const path = try strArg(args[0], "path");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    if (path.len > posix.PATH_MAX) return err.throwf(.IOException, "path too long", .{});
    @memcpy(buf[0..path.len], path);
    buf[path.len] = 0;
    const mode = try num.toLong(args[1]);
    const flags: posix.O = switch (mode) {
        0 => .{ .ACCMODE = .RDONLY, .CLOEXEC = true },
        1 => .{ .ACCMODE = .WRONLY, .CREAT = true, .TRUNC = true, .CLOEXEC = true },
        else => .{ .ACCMODE = .WRONLY, .CREAT = true, .APPEND = true, .CLOEXEC = true },
    };
    const fd = sys.openZ(buf[0..path.len :0], flags, 0o666) catch |e| {
        const why = switch (e) {
            error.FileNotFound => "No such file or directory",
            error.AccessDenied => "Permission denied",
            error.IsDir => "Is a directory",
            else => @errorName(e),
        };
        return err.throwf(.IOException, "{s} ({s})", .{ path, why });
    };
    return num.makeLong(fd);
}

/// (fd-lock* fd kind wait?) -> a POSIX record lock on all of fd's file, as
/// the JVM's FileChannel.lock and tryLock take one (fcntl), so a bb and a
/// snabb process exclude each other: kind 0 shared, 1 exclusive, 2
/// unlocks. True once held; false when another process holds a conflicting
/// lock and wait? is false. With wait? it blocks, as Java's lock does.
fn fdLock(args: []Value) E!Value {
    try arity(args, 3, "fd-lock*");
    const fd = try fdArg(args[0]);
    const kind = try num.toLong(args[1]);
    // <fcntl.h> on Linux: F_SETLK 6, F_SETLKW 7; F_RDLCK 0, F_WRLCK 1, F_UNLCK 2.
    var fl = std.mem.zeroes(linux.Flock);
    fl.type = switch (kind) {
        0 => 0,
        1 => 1,
        else => 2,
    };
    fl.whence = 0;
    const cmd: i32 = if (args[2].truthy() and kind != 2) 7 else 6;
    while (true) {
        const rc = linux.fcntl(fd, cmd, @intFromPtr(&fl));
        switch (linux.errno(rc)) {
            .SUCCESS => return .true,
            .AGAIN, .ACCES => return .false,
            .INTR => continue,
            else => |e| return err.throwf(.IOException, "{s}", .{std.mem.span(errnoString(@intCast(@backingInt(e))))}),
        }
    }
}

// ---------------------------------------------------------------- processes

var live_children: u32 = 0;

/// The program to exec: PROG itself when it names a path, else the first
/// executable of that name on the parent's PATH, as Java resolves it.
fn resolve(prog: []const u8, out: *[posix.PATH_MAX + 1]u8) ?[:0]const u8 {
    if (prog.len == 0 or prog.len > posix.PATH_MAX) return null;
    if (std.mem.indexOfScalar(u8, prog, '/') != null) {
        @memcpy(out[0..prog.len], prog);
        out[prog.len] = 0;
        return out[0..prog.len :0];
    }
    const path = sys.getenv("PATH") orelse "/usr/bin:/bin";
    var it = std.mem.splitScalar(u8, path, ':');
    var dirs: u32 = 0;
    while (it.next()) |d0| : (dirs += 1) {
        if (dirs >= 4096) break;
        const d = if (d0.len == 0) "." else d0;
        if (d.len + 1 + prog.len > posix.PATH_MAX) continue;
        @memcpy(out[0..d.len], d);
        out[d.len] = '/';
        @memcpy(out[d.len + 1 ..][0..prog.len], prog);
        const n = d.len + 1 + prog.len;
        out[n] = 0;
        const z = out[0..n :0];
        const st = sys.fstatatZ(posix.AT.FDCWD, z, 0) catch continue;
        if (st.mode & posix.S.IFMT != posix.S.IFREG) continue;
        sys.accessZ(z, posix.X_OK) catch continue;
        return z;
    }
    return null;
}

fn cStrings(a: raw.Allocator, v: Value) E![:null]?[*:0]const u8 {
    const items = try @import("rt.zig").seqToSlice(v);
    if (items.len > limits.proc_args_max) return err.throwf(.IOException, "more than {d} arguments or variables (limits.proc_args_max)", .{limits.proc_args_max});
    const out = a.allocSentinel(?[*:0]const u8, items.len, null) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{});
    for (items, 0..) |x, i| {
        const s = try strArg(x, "argument");
        out[i] = (a.dupeSentinel(u8, s, 0) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{})).ptr;
    }
    return out;
}

/// Redirect codes for proc-spawn*: a descriptor to dup (a file or another
/// child's pipe), or one of these.
const pipe_code: i64 = -1;
const to_stdout_code: i64 = -3;

fn execFailed(prog: []const u8, dir: Value, code: i32) E {
    const why = std.mem.span(errnoString(code));
    if (dir != .nil) return err.throwf(.IOException, "Cannot run program \"{s}\" (in directory \"{s}\"): Exec failed, error: {d} ({s}) ", .{ prog, str.bytesOf(dir), code, why });
    return err.throwf(.IOException, "Cannot run program \"{s}\": Exec failed, error: {d} ({s}) ", .{ prog, code, why });
}

/// (proc-spawn* argv env dir in out err) -> [pid stdin stdout stderr pidfd],
/// a descriptor -1 where that stream is not a pipe. ENV is a seq of
/// "K=V" or nil for this process's own; DIR a string or nil; IN, OUT and
/// ERR are redirect codes. IOException Cannot run program, as Java's.
fn procSpawn(args: []Value) E!Value {
    try arity(args, 6, "proc-spawn*");
    try @import("lib_sim.zig").guardSyscall("proc-spawn*");
    if (live_children >= limits.procs_max) return err.throwf(.IOException, "more than {d} child processes running (limits.procs_max)", .{limits.procs_max});
    ignoreSigpipe();
    var arena = raw.Arena.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const argv = try cStrings(a, args[0]);
    if (argv.len == 0) return err.throwf(.IndexOutOfBoundsException, "Index 0 out of bounds for length 0", .{});
    const prog = std.mem.span(argv[0].?);
    const envp: [*:null]const ?[*:0]const u8 = if (args[1] == .nil) sys.environZ() else (try cStrings(a, args[1])).ptr;
    var dirz: ?[:0]const u8 = null;
    if (args[2] != .nil) dirz = a.dupeSentinel(u8, try strArg(args[2], "dir"), 0) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{});
    if (dirz) |d| {
        const st = sys.fstatatZ(posix.AT.FDCWD, d, 0) catch return execFailed(prog, args[2], 2);
        if (st.mode & posix.S.IFMT != posix.S.IFDIR) return execFailed(prog, args[2], 20);
    }
    var pathbuf: [posix.PATH_MAX + 1]u8 = undefined;
    // A relative path with a slash is found from the child's directory.
    const exe: [:0]const u8 = resolve(prog, &pathbuf) orelse return execFailed(prog, args[2], 2);
    const codes = [3]i64{ try num.toLong(args[3]), try num.toLong(args[4]), try num.toLong(args[5]) };

    // Parent ends: [0] writes the child's stdin, [1] and [2] read its output.
    var mine = [3]posix.fd_t{ -1, -1, -1 };
    var theirs = [3]posix.fd_t{ -1, -1, -1 };
    errdefer for (mine) |fd| if (fd >= 0) sys.close(fd);
    defer for (theirs, codes) |fd, c| if (fd >= 0 and c == pipe_code) sys.close(fd);
    for (codes, 0..) |c, i| {
        if (c == pipe_code) {
            const p = sys.pipe2(.{ .CLOEXEC = true }) catch return err.throwf(.IOException, "pipe failed", .{});
            if (i == 0) {
                theirs[0] = p[0];
                mine[0] = p[1];
            } else {
                theirs[i] = p[1];
                mine[i] = p[0];
            }
        } else if (c >= 0) theirs[i] = @intCast(c);
    }
    const report = sys.pipe2(.{ .CLOEXEC = true }) catch return err.throwf(.IOException, "pipe failed", .{});
    // *out* up to its last newline, as bb's println has flushed it: a
    // child's output can still come before what print left unflushed.
    lib_str.flushStdoutLines();
    const pid = sys.fork() catch return err.throwf(.IOException, "Cannot run program \"{s}\": fork failed", .{prog});
    if (pid == 0) child(exe, argv.ptr, envp, dirz, theirs, codes, report[1]);
    sys.close(report[1]);
    var code: i32 = 0;
    const n = posix.read(report[0], std.mem.asBytes(&code)) catch 0;
    sys.close(report[0]);
    if (n == @sizeOf(i32)) {
        var st: i32 = 0;
        _ = linux.waitpid(pid, &st, 0);
        return execFailed(prog, args[2], code);
    }
    live_children += 1;
    // A recycled pid: an old child's code is not this one's.
    if (reapedEntry(pid)) |r| r.* = .{};
    const pidfd_rc = linux.pidfd_open(pid, 0);
    const pidfd: i64 = if (linux.errno(pidfd_rc) == .SUCCESS) @intCast(pidfd_rc) else -1;
    if (pidfd >= 0) _ = sys.fcntl(@intCast(pidfd), posix.F.SETFD, posix.FD_CLOEXEC) catch {};
    return coll.vectorFrom(&.{ try num.makeLong(pid), try num.makeLong(mine[0]), try num.makeLong(mine[1]), try num.makeLong(mine[2]), try num.makeLong(pidfd) });
}

/// After fork: only system calls, then exec or report errno and exit.
fn child(exe: [:0]const u8, argv: [*:null]const ?[*:0]const u8, envp: [*:null]const ?[*:0]const u8, dir: ?[:0]const u8, fds: [3]posix.fd_t, codes: [3]i64, report: posix.fd_t) noreturn {
    const dfl = posix.Sigaction{ .handler = .{ .handler = posix.SIG.DFL }, .mask = posix.sigemptyset(), .flags = 0 };
    posix.sigaction(posix.SIG.PIPE, &dfl, null);
    for (fds, 0..) |fd, i| {
        if (fd >= 0) {
            if (linux.errno(linux.dup2(fd, @intCast(i))) != .SUCCESS) fail(report, 9);
        }
    }
    if (codes[2] == to_stdout_code) {
        if (linux.errno(linux.dup2(1, 2)) != .SUCCESS) fail(report, 9);
    }
    if (dir) |d| {
        const rc = linux.chdir(d);
        if (linux.errno(rc) != .SUCCESS) fail(report, @backingInt(linux.errno(rc)));
    }
    const rc = linux.execve(exe, argv, envp);
    fail(report, @backingInt(linux.errno(rc)));
}

fn fail(report: posix.fd_t, code: i32) noreturn {
    _ = linux.write(report, std.mem.asBytes(&code), @sizeOf(i32));
    linux.exit(127);
}

fn exitCode(status: u32) i64 {
    if (posix.W.IFEXITED(status)) return posix.W.EXITSTATUS(status);
    if (posix.W.IFSIGNALED(status)) return 0x80 + @as(i64, @backingInt(posix.W.TERMSIG(status)));
    return 0x80;
}

/// Children reaped lately and their exit codes: two fibers can wait on one
/// child (a future and the main fiber), and the one that reaps it second
/// gets ECHILD, which std's posix.waitpid takes for unreachable.
const Reaped = struct { pid: posix.pid_t = 0, code: i64 = 0, closed: bool = false };
var reaped_tab: [256]Reaped = @splat(.{});

fn reapedEntry(pid: posix.pid_t) ?*Reaped {
    for (&reaped_tab) |*r| if (r.pid == pid) return r;
    return null;
}

/// Reaps every child that has exited, as the JVM's reaper thread does, so
/// one nobody waits for (killed with its tree, or run and forgotten) does
/// not stay a zombie; a later wait finds its code in reaped_tab. Each poll
/// round runs it while children live.
pub fn sweepChildren() void {
    while (live_children > 0) {
        var status: i32 = 0;
        const rc = linux.waitpid(-1, &status, posix.W.NOHANG);
        if (linux.errno(rc) != .SUCCESS or rc == 0) return;
        live_children -= 1;
        reaped_tab[reaped_next] = .{ .pid = @intCast(rc), .code = exitCode(@bitCast(status)) };
        reaped_next = (reaped_next + 1) % reaped_tab.len;
    }
}
var reaped_next: usize = 0;

/// The child's exit code once it has exited, reaping it, or null while it
/// runs (only with W.NOHANG).
fn reap(pid: posix.pid_t, flags: u32) ?i64 {
    while (true) {
        var status: i32 = 0;
        const rc = linux.waitpid(pid, &status, flags);
        switch (linux.errno(rc)) {
            .SUCCESS => {
                if (rc == 0) return null;
                const code = exitCode(@bitCast(status));
                if (live_children > 0) live_children -= 1;
                reaped_tab[reaped_next] = .{ .pid = pid, .code = code };
                reaped_next = (reaped_next + 1) % reaped_tab.len;
                return code;
            },
            .INTR => continue,
            else => {
                for (reaped_tab) |r| if (r.pid == pid) return r.code;
                return 0x80;
            },
        }
    }
}

/// (proc-wait* pid pidfd ms) -> the exit code once the child has exited
/// (reaping it), or nil after MS (negative: no limit). The pumps run
/// meanwhile. Call it at most until it has returned a code.
fn procWait(args: []Value) E!Value {
    try arity(args, 3, "proc-wait*");
    const pid = try intArg(args[0]);
    const pidfd = try num.toLong(args[1]);
    const ms = try intArg(args[2]);
    if (pidfd >= 0) {
        const fd: posix.fd_t = @intCast(pidfd);
        if (reapedEntry(pid) == null) {
            if (!(try drive(.{ .fd = fd, .events = posix.POLL.IN, .revents = 0 }, ms))) return .nil;
            if (reapedEntry(pid) == null) _ = reap(pid, 0);
        }
        // The first waiter to see the code closes the pidfd, once.
        const r = reapedEntry(pid) orelse return num.makeLong(0x80);
        if (!r.closed) {
            r.closed = true;
            @import("rt.zig").closeFd(fd);
        }
        return num.makeLong(r.code);
    }
    // No pidfd (an old kernel): poll for the exit every millisecond.
    const deadline: i64 = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    var rounds: u64 = 0;
    while (rounds < std.math.maxInt(u32)) : (rounds += 1) {
        if (reap(pid, posix.W.NOHANG)) |code| return num.makeLong(code);
        if (deadline >= 0 and sys.milliTimestamp() >= deadline) return .nil;
        _ = try drive(null, 0);
        sys.sleep(std.time.ns_per_ms);
    }
    unreachable;
}

/// (proc-poll* pid pidfd) -> the exit code when the child has exited
/// (reaping it), else nil, without waiting.
fn procPoll(args: []Value) E!Value {
    try arity(args, 2, "proc-poll*");
    const pid = try intArg(args[0]);
    if (reapedEntry(pid) == null) {
        if (reap(pid, posix.W.NOHANG) == null) return .nil;
    }
    const r = reapedEntry(pid) orelse return num.makeLong(0x80);
    const pidfd = try num.toLong(args[1]);
    if (!r.closed) {
        r.closed = true;
        if (pidfd >= 0) @import("rt.zig").closeFd(@intCast(pidfd));
    }
    return num.makeLong(r.code);
}

/// (proc-kill* pid signal) -> true when the signal was sent.
fn procKill(args: []Value) E!Value {
    try arity(args, 2, "proc-kill*");
    const pid = try intArg(args[0]);
    if (pid <= 0) return .false;
    posix.kill(@intCast(pid), @fromBackingInt(@intCast(try intArg(args[1])))) catch return .false;
    return .true;
}

/// (proc-exec* path argv env) replaces this process, as bb's exec
/// (GraalVM's ProcessProperties/exec); returns only by throwing.
fn procExec(args: []Value) E!Value {
    try arity(args, 3, "proc-exec*");
    var arena = raw.Arena.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const path = a.dupeSentinel(u8, try strArg(args[0], "path"), 0) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{});
    const argv = try cStrings(a, args[1]);
    const envp = try cStrings(a, args[2]);
    lib_str.flushStdout();
    const rc = linux.execve(path, argv.ptr, envp.ptr);
    const code = @backingInt(linux.errno(rc));
    return err.throwf(.IOException, "exec failed: {s}: {s}", .{ path, std.mem.span(errnoString(code)) });
}

/// (proc-self*) -> [pid ppid] of this process.
fn procSelf(args: []Value) E!Value {
    try arity(args, 0, "proc-self*");
    return coll.vectorFrom(&.{ try num.makeLong(linux.getpid()), try num.makeLong(linux.getppid()) });
}

// ---------------------------------------------------------------- pseudo-terminals

/// struct winsize of <sys/ioctl.h>.
const Winsize = extern struct { row: u16, col: u16, xpixel: u16 = 0, ypixel: u16 = 0 };

fn setWinsize(fd: posix.fd_t, rows: i32, cols: i32) bool {
    if (rows <= 0 or cols <= 0 or rows > 0xffff or cols > 0xffff) return false;
    var ws = Winsize{ .row = @intCast(rows), .col = @intCast(cols) };
    return linux.errno(linux.ioctl(fd, linux.T.IOCSWINSZ, @intFromPtr(&ws))) == .SUCCESS;
}

/// (pty-spawn* argv env dir rows cols) -> [pid master pidfd]: a new
/// pseudo-terminal of ROWS by COLS, and the program on it in a session of
/// its own, the terminal its controlling one and its stdin, stdout and
/// stderr. MASTER is the parent's end, close-on-exec. ENV and DIR as
/// proc-spawn* takes them. IOException Cannot run program, as Java's.
fn ptySpawn(args: []Value) E!Value {
    try arity(args, 5, "pty-spawn*");
    try @import("lib_sim.zig").guardSyscall("pty-spawn*");
    if (live_children >= limits.procs_max) return err.throwf(.IOException, "more than {d} child processes running (limits.procs_max)", .{limits.procs_max});
    ignoreSigpipe();
    var arena = raw.Arena.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const argv = try cStrings(a, args[0]);
    if (argv.len == 0) return err.throwf(.IndexOutOfBoundsException, "Index 0 out of bounds for length 0", .{});
    const prog = std.mem.span(argv[0].?);
    const envp: [*:null]const ?[*:0]const u8 = if (args[1] == .nil) sys.environZ() else (try cStrings(a, args[1])).ptr;
    var dirz: ?[:0]const u8 = null;
    if (args[2] != .nil) dirz = a.dupeSentinel(u8, try strArg(args[2], "dir"), 0) catch return err.throwf(.OutOfMemoryError, "Java heap space", .{});
    if (dirz) |d| {
        const st = sys.fstatatZ(posix.AT.FDCWD, d, 0) catch return execFailed(prog, args[2], 2);
        if (st.mode & posix.S.IFMT != posix.S.IFDIR) return execFailed(prog, args[2], 20);
    }
    var pathbuf: [posix.PATH_MAX + 1]u8 = undefined;
    const exe: [:0]const u8 = resolve(prog, &pathbuf) orelse return execFailed(prog, args[2], 2);
    const rows = try intArg(args[3]);
    const cols = try intArg(args[4]);

    const mrc = linux.open("/dev/ptmx", .{ .ACCMODE = .RDWR, .NOCTTY = true, .CLOEXEC = true }, 0);
    if (linux.errno(mrc) != .SUCCESS) return err.throwf(.IOException, "cannot open /dev/ptmx: {s}", .{std.mem.span(errnoString(@intCast(@backingInt(linux.errno(mrc)))))});
    const master: posix.fd_t = @intCast(mrc);
    errdefer sys.close(master);
    var unlock: c_int = 0;
    if (linux.errno(linux.ioctl(master, linux.T.IOCSPTLCK, @intFromPtr(&unlock))) != .SUCCESS) return err.throwf(.IOException, "cannot unlock the pseudo-terminal", .{});
    if (!setWinsize(master, rows, cols)) return err.throwf(.IllegalArgumentException, "bad terminal size {d}x{d}", .{ rows, cols });
    // O_RDWR | O_NOCTTY | O_CLOEXEC: the child makes it its terminal itself.
    const peer_flags: usize = @as(u32, @bitCast(linux.O{ .ACCMODE = .RDWR, .NOCTTY = true, .CLOEXEC = true }));
    const src = linux.ioctl(master, linux.T.IOCGPTPEER, peer_flags);
    if (linux.errno(src) != .SUCCESS) return err.throwf(.IOException, "cannot open the pseudo-terminal's peer", .{});
    const slave: posix.fd_t = @intCast(src);
    defer sys.close(slave);

    const report = sys.pipe2(.{ .CLOEXEC = true }) catch return err.throwf(.IOException, "pipe failed", .{});
    lib_str.flushStdoutLines();
    const pid = sys.fork() catch return err.throwf(.IOException, "Cannot run program \"{s}\": fork failed", .{prog});
    if (pid == 0) ptyChild(exe, argv.ptr, envp, dirz, slave, report[1]);
    sys.close(report[1]);
    var code: i32 = 0;
    const n = posix.read(report[0], std.mem.asBytes(&code)) catch 0;
    sys.close(report[0]);
    if (n == @sizeOf(i32)) {
        var st: i32 = 0;
        _ = linux.waitpid(pid, &st, 0);
        return execFailed(prog, args[2], code);
    }
    live_children += 1;
    if (reapedEntry(pid)) |r| r.* = .{};
    const pidfd_rc = linux.pidfd_open(pid, 0);
    const pidfd: i64 = if (linux.errno(pidfd_rc) == .SUCCESS) @intCast(pidfd_rc) else -1;
    if (pidfd >= 0) _ = sys.fcntl(@intCast(pidfd), posix.F.SETFD, posix.FD_CLOEXEC) catch {};
    return coll.vectorFrom(&.{ try num.makeLong(pid), try num.makeLong(master), try num.makeLong(pidfd) });
}

/// After fork: a session of its own whose controlling terminal is the
/// pseudo-terminal, which becomes fds 0-2; then exec, as child does.
fn ptyChild(exe: [:0]const u8, argv: [*:null]const ?[*:0]const u8, envp: [*:null]const ?[*:0]const u8, dir: ?[:0]const u8, slave: posix.fd_t, report: posix.fd_t) noreturn {
    const dfl = posix.Sigaction{ .handler = .{ .handler = posix.SIG.DFL }, .mask = posix.sigemptyset(), .flags = 0 };
    for ([_]posix.SIG{ .PIPE, .INT, .QUIT, .HUP, .TERM, .CHLD, .WINCH }) |s| posix.sigaction(s, &dfl, null);
    var none = linux.sigemptyset();
    _ = linux.sigprocmask(linux.SIG.SETMASK, &none, null);
    if (linux.errno(linux.setsid()) != .SUCCESS) fail(report, 1);
    if (linux.errno(linux.ioctl(slave, linux.T.IOCSCTTY, 0)) != .SUCCESS) fail(report, 25);
    for (0..3) |i| {
        if (linux.errno(linux.dup2(slave, @intCast(i))) != .SUCCESS) fail(report, 9);
    }
    if (dir) |d| {
        const rc = linux.chdir(d);
        if (linux.errno(rc) != .SUCCESS) fail(report, @backingInt(linux.errno(rc)));
    }
    const rc = linux.execve(exe, argv, envp);
    fail(report, @backingInt(linux.errno(rc)));
}

/// (pty-resize* master rows cols) -> true once the terminal is ROWS by
/// COLS; the kernel sends SIGWINCH to its foreground process group.
fn ptyResize(args: []Value) E!Value {
    try arity(args, 3, "pty-resize*");
    if (!setWinsize(try fdArg(args[0]), try intArg(args[1]), try intArg(args[2]))) return .false;
    return .true;
}

/// (pty-read* master max ms) -> up to MAX bytes as a byte[] once some
/// came, an empty one after MS (negative: no limit), nil once the terminal
/// has hung up (every process holding it has gone: EIO on Linux). The
/// pumps run while it waits.
fn ptyRead(args: []Value) E!Value {
    try arity(args, 3, "pty-read*");
    const fd = try fdArg(args[0]);
    const max: usize = @intCast(@max(1, @min(try num.toLong(args[1]), 1 << 16)));
    const ms = try num.toLong(args[2]);
    var buf: [1 << 16]u8 = undefined;
    switch (try @import("lib_fiber.zig").parkRead(fd, buf[0..max], ms)) {
        .ok => |got| {
            if (got == 0) return .nil;
            return lib_str.byteArray(buf[0..got]);
        },
        .timeout => return lib_str.byteArray(""),
        .err => |e| switch (e) {
            .AGAIN => return lib_str.byteArray(""),
            .IO => return .nil,
            .BADF, .INVAL => return err.throwf(.IOException, "Stream Closed", .{}),
            else => return err.throwf(.IOException, "{s}", .{@tagName(e)}),
        },
    }
}

pub const entries = [_]Entry{
    .{ .name = "pty-spawn*", .f = ptySpawn, .internal = true },
    .{ .name = "pty-resize*", .f = ptyResize, .internal = true },
    .{ .name = "pty-read*", .f = ptyRead, .internal = true },
    .{ .name = "proc-spawn*", .f = procSpawn, .internal = true },
    .{ .name = "proc-wait*", .f = procWait, .internal = true },
    .{ .name = "proc-poll*", .f = procPoll, .internal = true },
    .{ .name = "proc-kill*", .f = procKill, .internal = true },
    .{ .name = "proc-exec*", .f = procExec, .internal = true },
    .{ .name = "proc-self*", .f = procSelf, .internal = true },
    .{ .name = "pump-feed*", .f = pumpFeed, .internal = true },
    .{ .name = "pump-capture*", .f = pumpCapture, .internal = true },
    .{ .name = "pump-take*", .f = pumpTake, .internal = true },
    .{ .name = "watch-fd*", .f = watchFd, .internal = true },
    .{ .name = "signal-catch*", .f = signalCatch, .internal = true },
    .{ .name = "signal-reset*", .f = signalReset, .internal = true },
    .{ .name = "signal-ignored?*", .f = signalIgnored, .internal = true },
    .{ .name = "unwatch-fd*", .f = unwatchFd, .internal = true },
    .{ .name = "set-watch-hook*", .f = setWatchHook, .internal = true },
    .{ .name = "idle*", .f = idleF, .internal = true },
    .{ .name = "fd-read*", .f = fdRead, .internal = true },
    .{ .name = "fd-available*", .f = fdAvailable, .internal = true },
    .{ .name = "fd-drain*", .f = fdDrain, .internal = true },
    .{ .name = "fd-write*", .f = fdWrite, .internal = true },
    .{ .name = "fd-close*", .f = fdClose, .internal = true },
    .{ .name = "fd-writer*", .f = fdWriter, .internal = true },
    .{ .name = "fd-open*", .f = fdOpen, .internal = true },
    .{ .name = "fd-lock*", .f = fdLock, .internal = true },
};
