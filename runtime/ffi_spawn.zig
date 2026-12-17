//! posix_spawn and posix_spawnp for babashka.ffi, over musl's attribute
//! and file-action structs, with glibc's two extensions a shell needs:
//! posix_spawn_file_actions_addclosefrom_np and addtcsetpgrp_np. musl has
//! neither, and its own child skips an action it does not know, so the
//! scripts that call them (a shell, through bb on glibc) get these instead.
//! The child is a fork that makes only system calls until it execs, as
//! lib_proc's is; an errno it hits travels back on a close-on-exec pipe.
const std = @import("std");
const builtin = @import("builtin");
const linux = std.os.linux;
const sys = @import("sys");

// musl's src/process/fdop.h, and two commands of ours past its five.
const fdop_close = 1;
const fdop_dup2 = 2;
const fdop_open = 3;
const fdop_chdir = 4;
const fdop_fchdir = 5;
const fdop_closefrom = 64;
const fdop_tcsetpgrp = 65;

const Fdop = extern struct {
    next: ?*Fdop,
    prev: ?*Fdop,
    cmd: c_int,
    fd: c_int,
    srcfd: c_int,
    oflag: c_int,
    mode: c_uint,
    path: [0]u8,
};

/// musl's posix_spawn_file_actions_t.
const Actions = extern struct { pad0: [2]c_int, actions: ?*Fdop, pad: [16]c_int };

/// musl's sigset_t: 1024 bits, of which the kernel reads the first 64.
const Sigset = [16]c_ulong;

/// musl's posix_spawnattr_t.
const Attr = extern struct {
    flags: c_int,
    pgrp: c_int,
    def: Sigset,
    mask: Sigset,
    prio: c_int,
    pol: c_int,
    fn_: ?*anyopaque,
    pad: [64 - @sizeOf(usize)]u8,
};

// <fcntl.h>, the same on every Linux.
const f_getfd = 1;
const f_setfd = 2;
const f_dupfd_cloexec = 1030;

const resetids = 1;
const setpgroup = 2;
const setsigdef = 4;
const setsigmask = 8;
const setsid = 0x80;

comptime {
    std.debug.assert(@offsetOf(Fdop, "path") == 36);
    std.debug.assert(@sizeOf(Actions) == 80);
    std.debug.assert(@sizeOf(Attr) == 336);
}

fn allocFdop(extra_bytes: usize) ?*Fdop {
    const total = @sizeOf(Fdop) + extra_bytes;
    if (builtin.link_libc) {
        return @ptrCast(@alignCast(std.c.malloc(total) orelse return null));
    }
    const alloc = std.heap.smp_allocator;
    const raw = alloc.alignedAlloc(u8, .fromByteUnits(@alignOf(usize)), @sizeOf(usize) + total) catch return null;
    @as(*usize, @ptrCast(raw.ptr)).* = total;
    return @ptrCast(@alignCast(raw.ptr + @sizeOf(usize)));
}

fn freeFdop(op: *Fdop) void {
    if (builtin.link_libc) {
        std.c.free(op);
        return;
    }
    const base: [*]align(@alignOf(usize)) u8 = @alignCast(@as([*]u8, @ptrCast(op)) - @sizeOf(usize));
    const total = @as(*const usize, @ptrCast(base)).*;
    std.heap.smp_allocator.free(base[0 .. @sizeOf(usize) + total]);
}

fn add(fa: *Actions, cmd: c_int, fd: c_int) c_int {
    if (fd < 0) return @backingInt(linux.E.BADF);
    const op = allocFdop(0) orelse return @backingInt(linux.E.NOMEM);
    op.* = .{ .next = fa.actions, .prev = null, .cmd = cmd, .fd = fd, .srcfd = 0, .oflag = 0, .mode = 0, .path = .{} };
    if (op.next) |n| n.prev = op;
    fa.actions = op;
    return 0;
}

pub fn attrInit(attr: *Attr) callconv(.c) c_int {
    attr.* = std.mem.zeroes(Attr);
    return 0;
}

pub fn attrDestroy(_: *Attr) callconv(.c) c_int {
    return 0;
}

pub fn attrSetFlags(attr: *Attr, flags: c_short) callconv(.c) c_int {
    attr.flags = flags;
    return 0;
}

pub fn attrSetPgroup(attr: *Attr, pgroup: c_int) callconv(.c) c_int {
    attr.pgrp = pgroup;
    return 0;
}

pub fn attrSetSigDefault(attr: *Attr, sigdefault: *const Sigset) callconv(.c) c_int {
    attr.def = sigdefault.*;
    return 0;
}

pub fn attrSetSigMask(attr: *Attr, sigmask: *const Sigset) callconv(.c) c_int {
    attr.mask = sigmask.*;
    return 0;
}

pub fn actionsInit(fa: *Actions) callconv(.c) c_int {
    fa.* = std.mem.zeroes(Actions);
    return 0;
}

pub fn actionsDestroy(fa: *Actions) callconv(.c) c_int {
    var cur = fa.actions;
    while (cur) |op| {
        const next = op.next;
        freeFdop(op);
        cur = next;
    }
    fa.actions = null;
    return 0;
}

pub fn actionsAddClose(fa: *Actions, fd: c_int) callconv(.c) c_int {
    return add(fa, fdop_close, fd);
}

pub fn actionsAddDup2(fa: *Actions, srcfd: c_int, fd: c_int) callconv(.c) c_int {
    if (srcfd < 0 or fd < 0) return @backingInt(linux.E.BADF);
    const op = allocFdop(0) orelse return @backingInt(linux.E.NOMEM);
    op.* = .{ .next = fa.actions, .prev = null, .cmd = fdop_dup2, .fd = fd, .srcfd = srcfd, .oflag = 0, .mode = 0, .path = .{} };
    if (op.next) |n| n.prev = op;
    fa.actions = op;
    return 0;
}

pub fn actionsAddOpen(fa: *Actions, fd: c_int, path: [*:0]const u8, oflag: c_int, mode: c_uint) callconv(.c) c_int {
    if (fd < 0) return @backingInt(linux.E.BADF);
    const s = std.mem.span(path);
    const op = allocFdop(s.len + 1) orelse return @backingInt(linux.E.NOMEM);
    op.* = .{ .next = fa.actions, .prev = null, .cmd = fdop_open, .fd = fd, .srcfd = 0, .oflag = oflag, .mode = mode, .path = .{} };
    const dst: [*]u8 = @ptrCast(&op.path);
    @memcpy(dst[0..s.len], s);
    dst[s.len] = 0;
    if (op.next) |n| n.prev = op;
    fa.actions = op;
    return 0;
}

pub fn actionsAddChdir(fa: *Actions, path: [*:0]const u8) callconv(.c) c_int {
    const s = std.mem.span(path);
    const op = allocFdop(s.len + 1) orelse return @backingInt(linux.E.NOMEM);
    op.* = .{ .next = fa.actions, .prev = null, .cmd = fdop_chdir, .fd = 0, .srcfd = 0, .oflag = 0, .mode = 0, .path = .{} };
    const dst: [*]u8 = @ptrCast(&op.path);
    @memcpy(dst[0..s.len], s);
    dst[s.len] = 0;
    if (op.next) |n| n.prev = op;
    fa.actions = op;
    return 0;
}

/// glibc's: closes every descriptor from fd up, in the child.
pub fn addclosefrom(fa: *Actions, fd: c_int) callconv(.c) c_int {
    return add(fa, fdop_closefrom, fd);
}

/// glibc's: makes the child's process group the foreground one of the
/// terminal on fd, in the child, after its setpgid.
pub fn addtcsetpgrp(fa: *Actions, fd: c_int) callconv(.c) c_int {
    return add(fa, fdop_tcsetpgrp, fd);
}

const Argv = [*:null]const ?[*:0]const u8;

pub fn spawn(pid: ?*c_int, path: [*:0]const u8, fa: ?*const Actions, attr: ?*const Attr, argv: Argv, envp: ?Argv) callconv(.c) c_int {
    return run(pid, path, fa, attr, argv, envp, false);
}

pub fn spawnp(pid: ?*c_int, file: [*:0]const u8, fa: ?*const Actions, attr: ?*const Attr, argv: Argv, envp: ?Argv) callconv(.c) c_int {
    return run(pid, file, fa, attr, argv, envp, true);
}

fn errno(rc: usize) c_int {
    return @intCast(@backingInt(linux.errno(rc)));
}

fn run(pidp: ?*c_int, path: [*:0]const u8, fa: ?*const Actions, attr_: ?*const Attr, argv: Argv, envp_: ?Argv, search: bool) c_int {
    const empty = [_:null]?[*:0]const u8{};
    const envp: Argv = envp_ orelse &empty;
    const none = std.mem.zeroes(Attr);
    const attr = attr_ orelse &none;
    // posix_spawnp searches the caller's PATH, as musl's execvpe does.
    const search_path: [:0]const u8 = sys.getenv("PATH") orelse "/usr/local/bin:/bin:/usr/bin";
    var all = linux.sigfillset();
    var old: linux.sigset_t = undefined;
    _ = linux.sigprocmask(linux.SIG.BLOCK, &all, &old);
    defer _ = linux.sigprocmask(linux.SIG.SETMASK, &old, null);
    var report: [2]i32 = undefined;
    var rc = linux.pipe2(&report, .{ .CLOEXEC = true });
    if (errno(rc) != 0) return errno(rc);
    rc = linux.fork();
    if (errno(rc) != 0) {
        _ = linux.close(report[0]);
        _ = linux.close(report[1]);
        return errno(rc);
    }
    const pid: i32 = @intCast(rc);
    if (pid == 0) child(path, fa, attr, argv, envp, search, search_path, &old, report);
    _ = linux.close(report[1]);
    var code: c_int = 0;
    const n = linux.read(report[0], std.mem.asBytes(&code), @sizeOf(c_int));
    _ = linux.close(report[0]);
    if (n == @sizeOf(c_int)) {
        var st: i32 = 0;
        _ = linux.waitpid(pid, &st, 0);
        return code;
    }
    if (pidp) |p| p.* = pid;
    return 0;
}

fn isMember(set: *const Sigset, sig: usize) bool {
    const bits = @bitSizeOf(c_ulong);
    return set[(sig - 1) / bits] & (@as(c_ulong, 1) << @intCast((sig - 1) % bits)) != 0;
}

fn child(path: [*:0]const u8, fa: ?*const Actions, attr: *const Attr, argv: Argv, envp: Argv, search: bool, search_path: [:0]const u8, old: *const linux.sigset_t, report_: [2]i32) noreturn {
    var p = report_[1];
    _ = linux.close(report_[0]);
    // Every signal blocked since before the fork: a handler of the parent's
    // goes back to the default (exec would do so anyway), and the defaults
    // asked for are set, before the mask opens.
    var sig: u8 = 1;
    while (sig < linux.NSIG) : (sig += 1) {
        if (sig == @backingInt(linux.SIG.KILL) or sig == @backingInt(linux.SIG.STOP) or (sig >= 32 and sig <= 34)) continue;
        var cur: linux.Sigaction = undefined;
        if (errno(linux.sigaction(@fromBackingInt(@intCast(sig)), null, &cur)) != 0) continue;
        const def = attr.flags & setsigdef != 0 and isMember(&attr.def, sig);
        if (!def and (cur.handler.handler == linux.SIG.DFL or cur.handler.handler == linux.SIG.IGN)) continue;
        const dfl = linux.Sigaction{ .handler = .{ .handler = linux.SIG.DFL }, .mask = linux.sigemptyset(), .flags = 0 };
        _ = linux.sigaction(@fromBackingInt(@intCast(sig)), &dfl, null);
    }
    var rc: usize = 0;
    if (attr.flags & setsid != 0) {
        const s = linux.setsid();
        if (s < 0) fail(p, @intCast(-s));
    }
    if (attr.flags & setpgroup != 0) {
        rc = linux.setpgid(0, attr.pgrp);
        if (errno(rc) != 0) fail(p, errno(rc));
    }
    if (attr.flags & resetids != 0) {
        rc = linux.setgid(linux.getgid());
        if (errno(rc) != 0) fail(p, errno(rc));
        rc = linux.setuid(linux.getuid());
        if (errno(rc) != 0) fail(p, errno(rc));
    }
    // The list is newest first: walk to its end, then back.
    var op: ?*Fdop = if (fa) |a| a.actions else null;
    while (op) |o| {
        if (o.next == null) break;
        op = o.next;
    }
    while (op) |o| : (op = o.prev) {
        // An action on the report pipe's fd moves the pipe first.
        if (o.fd == p and o.cmd != fdop_closefrom) {
            rc = linux.fcntl(p, f_dupfd_cloexec, 0);
            if (errno(rc) != 0) fail(p, errno(rc));
            _ = linux.close(p);
            p = @intCast(rc);
        }
        switch (o.cmd) {
            fdop_close => _ = linux.close(o.fd),
            fdop_dup2 => {
                if (o.srcfd == p) fail(p, @backingInt(linux.E.BADF));
                if (o.srcfd != o.fd) {
                    rc = linux.dup2(o.srcfd, o.fd);
                    if (errno(rc) != 0) fail(p, errno(rc));
                } else {
                    const fl = linux.fcntl(o.fd, f_getfd, 0);
                    rc = linux.fcntl(o.fd, f_setfd, fl & ~@as(usize, linux.FD_CLOEXEC));
                    if (errno(rc) != 0) fail(p, errno(rc));
                }
            },
            fdop_open => {
                const pz: [*:0]const u8 = @ptrCast(&o.path);
                rc = linux.open(pz, @bitCast(@as(u32, @bitCast(o.oflag))), o.mode);
                if (errno(rc) != 0) fail(p, errno(rc));
                const fd: i32 = @intCast(rc);
                if (fd != o.fd) {
                    rc = linux.dup2(fd, o.fd);
                    if (errno(rc) != 0) fail(p, errno(rc));
                    _ = linux.close(fd);
                }
            },
            fdop_chdir => {
                rc = linux.chdir(@ptrCast(&o.path));
                if (errno(rc) != 0) fail(p, errno(rc));
            },
            fdop_fchdir => {
                rc = linux.fchdir(o.fd);
                if (errno(rc) != 0) fail(p, errno(rc));
            },
            // Around the report pipe, which closes on exec.
            fdop_closefrom => {
                if (p >= o.fd) {
                    if (p > o.fd) closeRange(o.fd, p - 1);
                    closeRange(p + 1, std.math.maxInt(i32));
                } else closeRange(o.fd, std.math.maxInt(i32));
            },
            // Signals are blocked, so a background group may take the
            // terminal without a SIGTTOU.
            fdop_tcsetpgrp => {
                const pg: i32 = linux.getpid();
                var me: i32 = pg;
                const g = linux.syscall1(.getpgid, 0);
                if (errno(g) == 0) me = @intCast(g);
                rc = linux.tcsetpgrp(o.fd, &me);
                if (errno(rc) != 0) fail(p, errno(rc));
            },
            else => {},
        }
    }
    _ = linux.fcntl(p, f_setfd, linux.FD_CLOEXEC);
    const mask: *const linux.sigset_t = if (attr.flags & setsigmask != 0) @ptrCast(&attr.mask) else old;
    _ = linux.sigprocmask(linux.SIG.SETMASK, mask, null);
    const name = std.mem.span(path);
    if (!search or std.mem.indexOfScalar(u8, name, '/') != null) {
        fail(p, errno(linux.execve(path, argv, envp)));
    }
    // execvp's search: EACCES from any entry wins over a later ENOENT.
    var seen_eacces = false;
    var last: c_int = @backingInt(linux.E.NOENT);
    var buf: [4096]u8 = undefined;
    var it = std.mem.splitScalar(u8, search_path, ':');
    while (it.next()) |dir_| {
        const dir = if (dir_.len == 0) "." else dir_;
        if (dir.len + 1 + name.len + 1 > buf.len) continue;
        @memcpy(buf[0..dir.len], dir);
        buf[dir.len] = '/';
        @memcpy(buf[dir.len + 1 ..][0..name.len], name);
        buf[dir.len + 1 + name.len] = 0;
        const e = errno(linux.execve(@ptrCast(&buf), argv, envp));
        switch (@as(linux.E, @fromBackingInt(@intCast(e)))) {
            .ACCES => seen_eacces = true,
            .NOENT, .NOTDIR => {},
            else => {
                last = e;
                break;
            },
        }
    }
    fail(p, if (seen_eacces and last == @backingInt(linux.E.NOENT)) @backingInt(linux.E.ACCES) else last);
}

fn closeRange(from: i32, to: i32) void {
    if (from > to) return;
    _ = linux.syscall3(.close_range, @intCast(from), @intCast(to), 0);
}

fn fail(p: i32, code: c_int) noreturn {
    _ = linux.write(p, std.mem.asBytes(&code), @sizeOf(c_int));
    linux.exit(127);
}
