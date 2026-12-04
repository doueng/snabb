//! Native OS thread pool for pure bulk I/O and filesystem work that never
//! touches the Clojure heap on worker threads (parallel fstatat, directory
//! tree du, parallel file reads). Workers spawn lazily on first use, so
//! short scripts and :idle pay zero threads and zero memory.
const std = @import("std");
const sys = @import("sys.zig");
const posix = std.posix;
const linux = std.os.linux;
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const ns = @import("ns.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;

const max_workers = 8;

const WorkFn = *const fn (ctx: *anyopaque, start: usize, end: usize) void;

var mutex: sys.Mutex = .{};
var cv_work: sys.Condition = .{};
var cv_done: sys.Condition = .{};
var started: bool = false;
var num_workers: usize = 0;

// Active job state, protected by mutex.
var job_gen: u64 = 0;
var job_fn: ?WorkFn = null;
var job_ctx: *anyopaque = undefined;
var job_total: usize = 0;
var job_chunk: usize = 1;
var job_next: std.atomic.Value(usize) = std.atomic.Value(usize).init(0);
var job_active: usize = 0;

fn workerLoop() void {
    var seen_gen: u64 = 0;
    while (true) {
        var f: WorkFn = undefined;
        var ctx: *anyopaque = undefined;
        var total: usize = 0;
        var chunk: usize = 1;
        {
            mutex.lock();
            defer mutex.unlock();
            while (job_gen == seen_gen) cv_work.wait(&mutex);
            seen_gen = job_gen;
            f = job_fn.?;
            ctx = job_ctx;
            total = job_total;
            chunk = job_chunk;
        }
        runChunks(f, ctx, total, chunk);
        {
            mutex.lock();
            defer mutex.unlock();
            job_active -= 1;
            if (job_active == 0) cv_done.signal();
        }
    }
}

fn runChunks(f: WorkFn, ctx: *anyopaque, total: usize, chunk: usize) void {
    while (true) {
        const s = job_next.fetchAdd(chunk, .monotonic);
        if (s >= total) break;
        const e = @min(s + chunk, total);
        f(ctx, s, e);
    }
}

fn ensureStarted() void {
    if (started) return;
    started = true;
    const cpus = std.Thread.getCpuCount() catch 4;
    const want = @min(max_workers, if (cpus > 1) cpus - 1 else 0);
    var i: usize = 0;
    while (i < want) : (i += 1) {
        const t = std.Thread.spawn(.{ .stack_size = 512 * 1024 }, workerLoop, .{}) catch break;
        t.detach();
        num_workers += 1;
    }
}

/// Run f(ctx, start, end) over [0..total) in parallel across worker threads
/// plus the calling thread. Must not touch the Clojure heap inside f!
pub fn parallelFor(total: usize, chunk: usize, ctx: *anyopaque, f: WorkFn) void {
    if (total == 0) return;
    if (total <= chunk) {
        f(ctx, 0, total);
        return;
    }
    ensureStarted();
    if (num_workers == 0) {
        f(ctx, 0, total);
        return;
    }
    {
        mutex.lock();
        defer mutex.unlock();
        job_fn = f;
        job_ctx = ctx;
        job_total = total;
        job_chunk = @max(1, chunk);
        job_next.store(0, .monotonic);
        job_active = num_workers;
        job_gen += 1;
        cv_work.broadcast();
    }
    runChunks(f, ctx, total, @max(1, chunk));
    {
        mutex.lock();
        defer mutex.unlock();
        while (job_active > 0) cv_done.wait(&mutex);
    }
}

// ---------------------------------------------------------------- parallel dir stat

pub const StatResult = struct {
    ok: bool = false,
    kind: u8 = 0, // 0 file, 1 dir, 2 link, 3 other
    size: i64 = 0,
    mtime_sec: i64 = 0,
    mtime_nsec: i64 = 0,
    mode: u32 = 0,
    uid: u32 = 0,
    gid: u32 = 0,
    target_off: u32 = 0,
    target_len: u32 = 0,
};

const DirStatCtx = struct {
    dir_fd: posix.fd_t,
    names: [][]const u8,
    results: []StatResult,
    targets: std.ArrayListUnmanaged(u8) = .empty,
    target_mu: sys.Mutex = .{},
};

fn dirStatWorker(raw: *anyopaque, start: usize, end: usize) void {
    const ctx: *DirStatCtx = @ptrCast(@alignCast(raw));
    const gpa = std.heap.page_allocator;
    var name_buf: [posix.PATH_MAX + 1]u8 = undefined;
    var link_buf: [posix.PATH_MAX]u8 = undefined;
    for (start..end) |i| {
        const nm = ctx.names[i];
        if (nm.len >= name_buf.len) continue;
        @memcpy(name_buf[0..nm.len], nm);
        name_buf[nm.len] = 0;
        const z = name_buf[0..nm.len :0];
        const st = sys.fstatatZ(ctx.dir_fd, z, posix.AT.SYMLINK_NOFOLLOW) catch continue;
        const kind: u8 = switch (st.mode & posix.S.IFMT) {
            posix.S.IFREG => 0,
            posix.S.IFDIR => 1,
            posix.S.IFLNK => 2,
            else => 3,
        };
        const mt = st.mtime();
        var res = StatResult{
            .ok = true,
            .kind = kind,
            .size = st.size,
            .mtime_sec = mt.sec,
            .mtime_nsec = mt.nsec,
            .mode = st.mode & 0o7777,
            .uid = st.uid,
            .gid = st.gid,
        };
        if (kind == 2) {
            if (sys.readlinkatZ(ctx.dir_fd, z, &link_buf)) |tgt| {
                ctx.target_mu.lock();
                defer ctx.target_mu.unlock();
                const off = ctx.targets.items.len;
                if (off + tgt.len <= std.math.maxInt(u32)) {
                    ctx.targets.appendSlice(gpa, tgt) catch {};
                    if (ctx.targets.items.len == off + tgt.len) {
                        res.target_off = @intCast(off);
                        res.target_len = @intCast(tgt.len);
                    }
                }
            } else |_| {}
        }
        ctx.results[i] = res;
    }
}

pub fn formatMode(mode: u32, buf: *[9]u8) void {
    const bits = [_]u32{ 0o400, 0o200, 0o100, 0o040, 0o020, 0o010, 0o004, 0o002, 0o001 };
    const chars = "rwxrwxrwx";
    for (0..9) |i| buf[i] = if (mode & bits[i] != 0) chars[i] else '-';
}

/// (fastbb.parallel/dir-stat dir-path all?) -> vector of maps
/// {:name :type :size :mtime-ms :mode-bits :uid :gid [:target]} sorted by name.
/// All fstatat calls run in parallel across OS worker threads!
fn dirStatF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: fastbb.parallel/dir-stat", .{args.len});
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "dir-stat: path must be a string", .{});
    const path = str.bytesOf(args[0]);
    const all = args.len >= 2 and args[1].truthy();
    const gpa = std.heap.page_allocator;

    var dir = std.Io.Dir.cwd().openDir(sys.io(), if (path.len == 0) "." else path, .{ .iterate = true }) catch |e| {
        return err.throwf(.IOException, "{s}: {s}", .{ path, @errorName(e) });
    };
    defer dir.close(sys.io());

    var name_arena = std.ArrayListUnmanaged(u8).empty;
    defer name_arena.deinit(gpa);
    var name_spans = std.ArrayListUnmanaged(struct { off: u32, len: u32 }).empty;
    defer name_spans.deinit(gpa);

    var it = dir.iterate();
    while (it.next(sys.io()) catch null) |e| {
        if (!all and e.name.len > 0 and e.name[0] == '.') continue;
        const off: u32 = @intCast(name_arena.items.len);
        name_arena.appendSlice(gpa, e.name) catch return err.outOfMemory();
        name_spans.append(gpa, .{ .off = off, .len = @intCast(e.name.len) }) catch return err.outOfMemory();
    }

    const n = name_spans.items.len;
    if (n == 0) return coll.empty_vector;

    const names = gpa.alloc([]const u8, n) catch return err.outOfMemory();
    defer gpa.free(names);
    for (name_spans.items, 0..) |sp, i| {
        names[i] = name_arena.items[sp.off .. sp.off + sp.len];
    }

    std.mem.sort([]const u8, names, {}, struct {
        fn lt(_: void, a: []const u8, b: []const u8) bool {
            return std.mem.order(u8, a, b) == .lt;
        }
    }.lt);

    const results = gpa.alloc(StatResult, n) catch return err.outOfMemory();
    defer gpa.free(results);
    @memset(results, .{});

    var ctx = DirStatCtx{
        .dir_fd = dir.handle,
        .names = names,
        .results = results,
    };
    defer ctx.targets.deinit(gpa);
    parallelFor(n, 256, &ctx, dirStatWorker);

    // Build ShapeMaps on the Clojure heap!
    const kw_name = try ns.kw("name");
    const kw_type = try ns.kw("type");
    const kw_size = try ns.kw("size");
    const kw_mtime = try ns.kw("mtime-ms");
    const kw_mode = try ns.kw("mode");
    const kw_uid = try ns.kw("uid");
    const kw_gid = try ns.kw("gid");
    const kw_target = try ns.kw("target");
    const type_kws = [_]Value{
        try ns.kw("file"),
        try ns.kw("dir"),
        try ns.kw("link"),
        try ns.kw("other"),
    };

    const base_shape = try coll.makeShape(&.{ kw_name, kw_type, kw_size, kw_mtime, kw_mode, kw_uid, kw_gid });
    const link_shape = try coll.makeShape(&.{ kw_name, kw_type, kw_size, kw_mtime, kw_mode, kw_uid, kw_gid, kw_target });

    const out_buf: [*]Value = @ptrCast(@alignCast(try heap.bytes(n * 8)));
    var count: usize = 0;
    var mode_buf: [9]u8 = undefined;
    for (0..n) |i| {
        const r = results[i];
        if (!r.ok) continue;
        formatMode(r.mode, &mode_buf);
        const ms = r.mtime_sec * 1000 + @divTrunc(r.mtime_nsec, 1_000_000);
        const nm_v = try str.fromBytes(names[i]);
        const sz_v = try num.makeLong(r.size);
        const ms_v = try num.makeLong(ms);
        const md_v = try str.fromBytes(&mode_buf);
        const ui_v = Value.makeFix(r.uid);
        const gi_v = Value.makeFix(r.gid);
        if (r.kind == 2 and r.target_len > 0) {
            const tv = try str.fromBytes(ctx.targets.items[r.target_off .. r.target_off + r.target_len]);
            out_buf[count] = try coll.shapeMap(link_shape, &.{ nm_v, type_kws[r.kind], sz_v, ms_v, md_v, ui_v, gi_v, tv }, .nil);
        } else {
            out_buf[count] = try coll.shapeMap(base_shape, &.{ nm_v, type_kws[r.kind], sz_v, ms_v, md_v, ui_v, gi_v }, .nil);
        }
        @import("gc.zig").writeBarrier(@intFromPtr(out_buf));
        count += 1;
    }
    return coll.vectorFrom(out_buf[0..count]);
}

// ---------------------------------------------------------------- parallel du

const DuTotals = struct { bytes: i64 = 0, files: i64 = 0 };

/// Iterative directory walk using a single open FD at a time and an explicit
/// path stack on the heap, avoiding 512 KB worker-stack overflow and EMFILE.
fn walkDuDir(root_fd: posix.fd_t, start_rel: []const u8) DuTotals {
    const gpa = std.heap.page_allocator;
    var total = DuTotals{};
    var stack = std.ArrayListUnmanaged([]u8).empty;
    defer {
        for (stack.items) |p| gpa.free(p);
        stack.deinit(gpa);
    }
    const init_p = gpa.dupe(u8, start_rel) catch return total;
    stack.append(gpa, init_p) catch {
        gpa.free(init_p);
        return total;
    };

    var name_buf: [posix.PATH_MAX + 1]u8 = undefined;
    while (stack.pop()) |rel| {
        defer gpa.free(rel);
        const rel_z = gpa.dupeSentinel(u8, rel, 0) catch continue;
        defer gpa.free(rel_z);
        const dir_fd = posix.openatZ(root_fd, rel_z, .{ .ACCMODE = .RDONLY, .DIRECTORY = true, .NOFOLLOW = true, .CLOEXEC = true }, 0) catch continue;
        defer sys.close(dir_fd);

        var dir = std.Io.Dir{ .handle = dir_fd };
        var it = dir.iterate();
        while (it.next(sys.io()) catch null) |e| {
            if (e.name.len >= name_buf.len) continue;
            @memcpy(name_buf[0..e.name.len], e.name);
            name_buf[e.name.len] = 0;
            const z = name_buf[0..e.name.len :0];
            const st = sys.fstatatZ(dir_fd, z, posix.AT.SYMLINK_NOFOLLOW) catch continue;
            total.bytes += st.size;
            if ((st.mode & posix.S.IFMT) == posix.S.IFDIR) {
                const child = std.fmt.allocPrint(gpa, "{s}/{s}", .{ rel, e.name }) catch continue;
                stack.append(gpa, child) catch gpa.free(child);
            } else {
                total.files += 1;
            }
        }
    }
    return total;
}

const DuCtx = struct {
    root_fd: posix.fd_t,
    names: [][]const u8,
    totals: []DuTotals,
};

fn duWorker(raw: *anyopaque, start: usize, end: usize) void {
    const ctx: *DuCtx = @ptrCast(@alignCast(raw));
    var name_buf: [posix.PATH_MAX + 1]u8 = undefined;
    for (start..end) |i| {
        const nm = ctx.names[i];
        if (nm.len >= name_buf.len) continue;
        @memcpy(name_buf[0..nm.len], nm);
        name_buf[nm.len] = 0;
        const z = name_buf[0..nm.len :0];
        const st = sys.fstatatZ(ctx.root_fd, z, posix.AT.SYMLINK_NOFOLLOW) catch continue;
        var t = DuTotals{ .bytes = st.size, .files = 0 };
        if ((st.mode & posix.S.IFMT) == posix.S.IFDIR) {
            const sub = walkDuDir(ctx.root_fd, nm);
            t.bytes += sub.bytes;
            t.files += sub.files;
        } else {
            t.files = 1;
        }
        ctx.totals[i] = t;
    }
}

/// (fastbb.parallel/du path) -> [apparent-bytes file-count]
/// Walks immediate children in parallel across OS worker threads.
fn duF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: fastbb.parallel/du", .{args.len});
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "du: path must be a string", .{});
    const path = str.bytesOf(args[0]);
    var pbuf: [posix.PATH_MAX + 1]u8 = undefined;
    if (path.len >= pbuf.len) return err.throwf(.IOException, "path too long", .{});
    @memcpy(pbuf[0..path.len], path);
    pbuf[path.len] = 0;
    const z = pbuf[0..path.len :0];
    const st = sys.fstatatZ(posix.AT.FDCWD, z, posix.AT.SYMLINK_NOFOLLOW) catch {
        return coll.vectorFrom(&.{ Value.makeFix(0), Value.makeFix(0) });
    };
    if ((st.mode & posix.S.IFMT) != posix.S.IFDIR) {
        return coll.vectorFrom(&.{ try num.makeLong(st.size), Value.makeFix(1) });
    }
    var dir = std.Io.Dir.cwd().openDir(sys.io(), if (path.len == 0) "." else path, .{ .iterate = true }) catch {
        return coll.vectorFrom(&.{ try num.makeLong(st.size), Value.makeFix(0) });
    };
    defer dir.close(sys.io());

    const gpa = std.heap.page_allocator;
    var name_arena = std.ArrayListUnmanaged(u8).empty;
    defer name_arena.deinit(gpa);
    var spans = std.ArrayListUnmanaged(struct { off: u32, len: u32 }).empty;
    defer spans.deinit(gpa);
    var it = dir.iterate();
    while (it.next(sys.io()) catch null) |e| {
        const off: u32 = @intCast(name_arena.items.len);
        name_arena.appendSlice(gpa, e.name) catch return err.outOfMemory();
        spans.append(gpa, .{ .off = off, .len = @intCast(e.name.len) }) catch return err.outOfMemory();
    }
    const n = spans.items.len;
    if (n == 0) return coll.vectorFrom(&.{ try num.makeLong(st.size), Value.makeFix(0) });

    const names = gpa.alloc([]const u8, n) catch return err.outOfMemory();
    defer gpa.free(names);
    for (spans.items, 0..) |sp, i| names[i] = name_arena.items[sp.off .. sp.off + sp.len];
    const totals = gpa.alloc(DuTotals, n) catch return err.outOfMemory();
    defer gpa.free(totals);
    @memset(totals, .{});

    var ctx = DuCtx{ .root_fd = dir.handle, .names = names, .totals = totals };
    parallelFor(n, 4, &ctx, duWorker);

    var bytes: i64 = st.size;
    var files: i64 = 0;
    for (totals) |t| {
        bytes += t.bytes;
        files += t.files;
    }
    return coll.vectorFrom(&.{ try num.makeLong(bytes), try num.makeLong(files) });
}

// ---------------------------------------------------------------- parallel file read

const ReadFileCtx = struct {
    paths: [][]const u8,
    outs: []?[]u8,
};

fn readFilesWorker(raw: *anyopaque, start: usize, end: usize) void {
    const ctx: *ReadFileCtx = @ptrCast(@alignCast(raw));
    const gpa = std.heap.page_allocator;
    for (start..end) |i| {
        const f = std.Io.Dir.cwd().openFile(sys.io(), ctx.paths[i], .{}) catch continue;
        defer f.close(sys.io());
        ctx.outs[i] = sys.readToEndAlloc(f, gpa, 64 << 20) catch null;
    }
}

/// (fastbb.parallel/slurp-many paths) -> vector of strings (or nil on error),
/// read in parallel across OS worker threads.
fn slurpManyF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: fastbb.parallel/slurp-many", .{args.len});
    const items = try @import("seq.zig").toSlice(args[0]);
    if (items.len == 0) return coll.empty_vector;
    const gpa = std.heap.page_allocator;
    const paths = gpa.alloc([]const u8, items.len) catch return err.outOfMemory();
    defer gpa.free(paths);
    for (items, 0..) |it, i| {
        if (!it.is(.string)) return err.throwf(.IllegalArgumentException, "slurp-many: paths must be strings", .{});
        paths[i] = str.bytesOf(it);
    }
    const outs = gpa.alloc(?[]u8, items.len) catch return err.outOfMemory();
    defer {
        for (outs) |o| if (o) |b| gpa.free(b);
        gpa.free(outs);
    }
    @memset(outs, null);
    var ctx = ReadFileCtx{ .paths = paths, .outs = outs };
    parallelFor(items.len, 8, &ctx, readFilesWorker);
    const res: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8)));
    for (outs, 0..) |o, i| {
        res[i] = if (o) |b| try str.fromBytes(b) else .nil;
        @import("gc.zig").writeBarrier(@intFromPtr(res));
    }
    return coll.vectorFrom(res[0..items.len]);
}

pub const entries = [_]Entry{
    .{ .name = "fastbb.parallel/dir-stat", .f = dirStatF },
    .{ .name = "fastbb.parallel/du", .f = duF },
    .{ .name = "fastbb.parallel/slurp-many", .f = slurpManyF },
};
