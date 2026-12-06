//! Namespace images (docs/index.html#nsimages): the heap and code once a
//! classpath's namespaces have loaded, saved under ~/.cache/snabb by a
//! builder process, so a later start with the same binary, bb.edn and
//! classpath maps them instead of reading and evaluating the source. The
//! pages are clean and file backed, so every process that maps an image
//! shares them, and loading a 1,400-line program takes about a millisecond instead of 50.
//!
//! Key: the binary (device, inode, size, mtime), the bb.edn's absolute path
//! and bytes, the -cp string, and the working directory when an entry of it
//! is relative. Inputs: what loading read, each recorded while the builder
//! loads and checked at every start: every file read or tried (so a source
//! file edited or a .bb put before a .clj both show), environment
//! variables, the working directory, isatty. One that differs makes the
//! start load from source, and that run asks for a new image.
//!
//! Effects: a namespace whose loading does what a mapped image cannot do
//! again (output, time, randomness, processes, sockets, threads, FFI, file
//! writes, stdin) is left out, with each namespace that requires it; they
//! load from source on top of the image. The natives that count are the
//! effect modules' and a few named ones (guarded); output and stdin are
//! caught where they reach a descriptor.
//!
//! A run asks for an image when it loaded a namespace from source that the
//! image lacks and does not exclude: at its first idle wait or its exit it
//! starts a detached builder (`snabb --build-ns-image`) with the image's and
//! its own namespaces, in the order they finished loading, so each one's
//! dependencies come before it. The builder loads them with the collector
//! off; when one is tainted it runs again without it (FBB_NS_EXCLUDE), and
//! when none is, saves. A lock keeps builders of one key from overlapping.
//!
//! File: header | globals | inputs | pool | names | excluded | runs | pages.
//! A run is a span of pages, heap or code, that differs from the core
//! image: the rest maps from the binary as image.load maps it, and pages
//! never touched stay zero.
//!
//! Its functions sit in a section of their own (.text.nsimage): mixed in
//! with the rest they moved the hot start-up code onto ten more pages, and
//! an idle script's private memory with them (bench :idle).
//!
//! FBB_NO_NS_IMAGE=1 turns it off; FBB_NS_IMAGE_DIR names the directory;
//! FBB_NS_IMAGE_SYNC=1 makes a run wait for its builder (the tests);
//! FBB_NS_IMAGE_DEBUG=1 says on stderr what a run mapped or why not, and
//! what a builder excluded and why.
const std = @import("std");
const sys = @import("sys.zig");
const builtin = @import("builtin");
const posix = std.posix;
const linux = std.os.linux;
const heap = @import("heap.zig");
const image = @import("image.zig");
const err = @import("err.zig");
const regex = @import("regex.zig");
const eval = @import("eval.zig");
const value = @import("value.zig");
const Value = value.Value;
const E = err.Error;

const magic = "FBBNSI01".*;
/// Data starts on this boundary, a multiple of any page size in use.
const alignment: u64 = 64 << 10;
/// Images kept in the directory; the builder removes the oldest past it.
const keep_images = 8;
/// Builder rounds, each one excluding at least one more namespace.
const max_rounds = 16;
/// A builder whose heap passes this gives up: loading is not that big.
const build_heap_max: usize = 1 << 30;

/// This process builds an image (--build-ns-image).
pub var building = false;
/// Building, and past config!: effects taint, inputs are recorded.
pub var tracking = false;
/// A key was computed: this run may map an image and ask for one.
var enabled = false;
var mapped = false;
var requested = false;
var checked_len: usize = 0;
var sync_build = false;
var debugging = false;

fn debug(comptime fmt: []const u8, a: anytype) linksection(".text.nsimage") void {
    if (debugging) std.debug.print("snabb ns image: " ++ fmt ++ "\n", a);
}

var key: u64 = 0;
var exe_stamp: Stamp = .{};
var config_buf: [posix.PATH_MAX]u8 = undefined;
var config_abs: ?[]const u8 = null;
var cp_arg: ?[]const u8 = null;
var path_buf: [posix.PATH_MAX]u8 = undefined;
var img_path: []const u8 = "";
var dir_buf: [posix.PATH_MAX]u8 = undefined;
var dir: []const u8 = "";

// ---------------------------------------------------------------- records

pub const Stamp = extern struct {
    present: u64 = 0,
    size: u64 = 0,
    mtime_sec: i64 = 0,
    mtime_nsec: i64 = 0,
    ino: u64 = 0,
    dev: u64 = 0,
    /// Type and permissions: file-access* answers from them.
    mode: u64 = 0,
};

fn stampAt(path: []const u8, follow: bool) linksection(".text.nsimage") Stamp {
    const st = sys.fstatat(posix.AT.FDCWD, path, if (follow) 0 else posix.AT.SYMLINK_NOFOLLOW) catch return .{};
    const mt = st.mtime();
    return .{ .present = 1, .size = @bitCast(@as(i64, st.size)), .mtime_sec = mt.sec, .mtime_nsec = mt.nsec, .ino = @intCast(st.ino), .dev = @intCast(st.dev), .mode = st.mode };
}

const Kind = enum(u32) { file = 1, file_nofollow, env, cwd, tty };

const Input = extern struct {
    kind: Kind,
    /// tty: the descriptor.
    arg: u32 = 0,
    name_off: u32 = 0,
    name_len: u32 = 0,
    val_off: u32 = 0,
    val_len: u32 = 0,
    stamp: Stamp = .{},
};

const max_inputs = 4096;
var inputs: [max_inputs]Input = undefined;
var inputs_n: usize = 0;
var pool: [256 << 10]u8 = undefined;
var pool_len: usize = 0;
/// An input did not fit: the build cannot be trusted, so it saves nothing.
var overflow = false;

fn poolAdd(b: []const u8) linksection(".text.nsimage") ?u32 {
    if (pool_len + b.len > pool.len) return null;
    const off = pool_len;
    @memcpy(pool[off .. off + b.len], b);
    pool_len += b.len;
    return @intCast(off);
}

fn poolGet(off: u32, len: u32) linksection(".text.nsimage") []const u8 {
    return pool[off .. off + len];
}

fn record(kind: Kind, arg: u32, name: []const u8, val: []const u8, stamp: Stamp) linksection(".text.nsimage") void {
    for (inputs[0..inputs_n]) |in| {
        if (in.kind == kind and in.arg == arg and std.mem.eql(u8, poolGet(in.name_off, in.name_len), name)) return;
    }
    if (inputs_n == max_inputs) {
        overflow = true;
        return;
    }
    const no = poolAdd(name) orelse {
        overflow = true;
        return;
    };
    const vo = poolAdd(val) orelse {
        overflow = true;
        return;
    };
    inputs[inputs_n] = .{ .kind = kind, .arg = arg, .name_off = no, .name_len = @intCast(name.len), .val_off = vo, .val_len = @intCast(val.len), .stamp = stamp };
    inputs_n += 1;
}

/// Loading read or tried PATH (rt.readFile, file-stat* and the like).
pub inline fn inputPath(path: []const u8, follow: bool) void {
    if (tracking) inputPathSlow(path, follow);
}

fn inputPathSlow(path: []const u8, follow: bool) linksection(".text.nsimage") void {
    for ([_][]const u8{ "/proc/", "/dev/", "/sys/" }) |p| if (std.mem.startsWith(u8, path, p)) return effect();
    if (path.len == 0 or path[0] != '/') inputCwd();
    record(if (follow) .file else .file_nofollow, 0, path, "", stampAt(path, follow));
}

/// Loading read environment variable NAME.
pub inline fn inputEnv(name: []const u8) void {
    if (tracking) inputEnvSlow(name);
}

fn inputEnvSlow(name: []const u8) linksection(".text.nsimage") void {
    if (volatile_inputs.contains(name)) return effectNamed(name);
    const v = sys.getenv(name);
    record(.env, 0, name, v orelse "", .{ .present = @intFromBool(v != null) });
}

/// Loading read the working directory (user.dir, a relative path).
pub inline fn inputCwd() void {
    if (tracking) inputCwdSlow();
}

fn inputCwdSlow() linksection(".text.nsimage") void {
    record(.cwd, 0, "", @import("lib_fs.zig").userDir() orelse "", .{});
}

/// Loading asked whether descriptor FD is a terminal.
pub inline fn inputTty(fd: i32, tty: bool) void {
    if (tracking) inputTtySlow(fd, tty);
}

fn inputTtySlow(fd: i32, tty: bool) linksection(".text.nsimage") void {
    if (fd < 0) return;
    var b: [16]u8 = undefined;
    if (volatile_inputs.contains(std.fmt.bufPrint(&b, "tty:{d}", .{fd}) catch "tty")) return effectNamed("isatty*");
    record(.tty, @intCast(fd), "", "", .{ .present = @intFromBool(tty) });
}

fn inputHolds(in: Input) linksection(".text.nsimage") bool {
    const name = poolGet(in.name_off, in.name_len);
    const val = poolGet(in.val_off, in.val_len);
    return switch (in.kind) {
        .file, .file_nofollow => std.meta.eql(stampAt(name, in.kind == .file), in.stamp),
        .env => if (sys.getenv(name)) |v| in.stamp.present == 1 and std.mem.eql(u8, v, val) else in.stamp.present == 0,
        .cwd => std.mem.eql(u8, @import("lib_fs.zig").userDir() orelse "", val),
        .tty => sys.isatty(@intCast(in.arg)) == (in.stamp.present == 1),
    };
}

// ---------------------------------------------------------------- names

/// Namespace names, each followed by a space.
const Names = struct {
    buf: [32 << 10]u8 = undefined,
    len: usize = 0,

    fn slice(self: *const Names) linksection(".text.nsimage") []const u8 {
        return self.buf[0..self.len];
    }

    fn contains(self: *const Names, name: []const u8) linksection(".text.nsimage") bool {
        var it = std.mem.tokenizeScalar(u8, self.slice(), ' ');
        while (it.next()) |n| if (std.mem.eql(u8, n, name)) return true;
        return false;
    }

    fn add(self: *Names, name: []const u8) linksection(".text.nsimage") void {
        if (name.len == 0 or std.mem.indexOfScalar(u8, name, ' ') != null or self.contains(name)) return;
        if (self.len + name.len + 1 > self.buf.len) {
            overflow = true;
            return;
        }
        @memcpy(self.buf[self.len .. self.len + name.len], name);
        self.buf[self.len + name.len] = ' ';
        self.len += name.len + 1;
    }

    fn addAll(self: *Names, list: []const u8) linksection(".text.nsimage") void {
        var it = std.mem.tokenizeScalar(u8, list, ' ');
        while (it.next()) |n| self.add(n);
    }
};

/// The image's namespaces, in the order they finished loading.
var image_names: Names = .{};
/// Namespaces the image leaves out, as tainted.
var excluded: Names = .{};
/// This run: namespaces it loaded from source. The builder: those loaded.
var loaded_names: Names = .{};
/// The builder: namespaces whose loading did an effect or failed.
var tainted: Names = .{};
/// Environment variables (and tty:FD) that differed once between an image
/// and a run: reading one counts as an effect from then on, so a value that
/// changes per run, a session's id say, does not rebuild the image each time.
var volatile_inputs: Names = .{};

/// The namespaces being loaded, innermost last: an effect taints them all.
var stack: [64][]const u8 = undefined;
var stack_bufs: [64][256]u8 = undefined;
var depth: usize = 0;

/// Loading did what an image cannot do again.
pub inline fn effect() void {
    if (tracking) effectNamed("an effect");
}

fn effectNamed(what: []const u8) linksection(".text.nsimage") void {
    if (!tracking) return;
    if (debugging and depth > 0 and depth <= stack.len and !tainted.contains(stack[depth - 1])) debug("{s} in {s}", .{ what, stack[depth - 1] });
    for (stack[0..@min(depth, stack.len)]) |n| tainted.add(n);
}

/// Before loading namespace NAME from source. The builder refuses one the
/// image excludes, so whatever requires it fails and is excluded too.
pub inline fn enter(name: []const u8) E!void {
    if (building or enabled) try enterSlow(name);
}

fn enterSlow(name: []const u8) linksection(".text.nsimage") E!void {
    if (tracking and excluded.contains(name)) return err.throwf(.Exception, "{s} is left out of the namespace image", .{name});
    if (depth < stack.len) {
        const n = @min(name.len, stack_bufs[depth].len);
        @memcpy(stack_bufs[depth][0..n], name[0..n]);
        stack[depth] = stack_bufs[depth][0..n];
    }
    depth += 1;
}

/// NAME loaded; ok false when its loading threw.
pub inline fn leave(name: []const u8, ok: bool) void {
    if (building or enabled) leaveSlow(name, ok);
}

fn leaveSlow(name: []const u8, ok: bool) linksection(".text.nsimage") void {
    depth -|= 1;
    if (!ok) {
        if (tracking and !tainted.contains(name)) {
            debug("{s} failed to load", .{name});
            tainted.add(name);
        }
        return;
    }
    if (building and !tracking) return;
    if (!building and mapped and image_names.contains(name)) return;
    loaded_names.add(name);
}

// ---------------------------------------------------------------- guards

/// Which of a table's natives are effects: none, the listed ones, or all
/// but the excepted ones (the effect modules, so a new native there counts
/// until it is excepted).
pub const Policy = enum { pure, listed, all };

const listed_effects = [_][]const u8{
    "spit",          "system-currentTimeMillis", "system-nanoTime", "system-exit",
    "system-sleep",  "math-random",              "future-call",     "future-cancel*",
    "random-bytes*", "random-uuid",              "date-ms*",        "new-date*",
};

/// Pure, or recording their inputs themselves (inputPath, inputCwd).
const all_exceptions = [_][]const u8{
    "classpath*",      "file-stat*",       "file-access*",        "file-realpath*",
    "file-readlink*",  "file-read-bytes*", "file-cwd*",           "fiber-current*",
    "monitor-enter*",  "monitor-exit*",    "fiber-interrupted?*", "fiber-alive?*",
    // A global the image keeps (image.roots).
    "set-watch-hook*",
};

fn listedIn(comptime list: []const []const u8, comptime name: []const u8) bool {
    for (list) |n| if (std.mem.eql(u8, n, name)) return true;
    return false;
}

fn isEffect(comptime policy: Policy, comptime name: []const u8) bool {
    return switch (policy) {
        .pure => false,
        .listed => listedIn(&listed_effects, name),
        .all => !listedIn(&all_exceptions, name),
    };
}

fn Guard(comptime name: []const u8, comptime f: *const value.NativeFn) type {
    return struct {
        fn call(args: []Value) linksection(".text.nsimage") error{Thrown}!Value {
            if (tracking) effectNamed(name);
            return f(args);
        }
    };
}

/// ENTRIES' functions, each effect behind a guard that taints the
/// namespaces loading when it runs in a builder. Only effects pay for it:
/// a check in every native call (Native.f) made loop-sum 30% slower.
pub fn guarded(comptime policy: Policy, comptime entries: anytype) [entries.len]*const value.NativeFn {
    @setEvalBranchQuota(200_000);
    var out: [entries.len]*const value.NativeFn = undefined;
    for (entries, 0..) |e, i| out[i] = if (isEffect(policy, e.name)) &Guard(e.name, e.f).call else e.f;
    return out;
}

// ---------------------------------------------------------------- key

fn hashBytes(h: *std.hash.Wyhash, b: []const u8) linksection(".text.nsimage") void {
    h.update(std.mem.asBytes(&b.len));
    h.update(b);
}

/// From the command line, before anything allocates: sets the key, the
/// image's path, and whether this run may use images.
pub fn init(argv: []const [:0]const u8) linksection(".text.nsimage") void {
    if (std.c.getenv("FBB_NO_NS_IMAGE") != null or std.c.getenv("FBB_NO_IMAGE") != null) return;
    var i: usize = 1;
    if (argv.len > 1 and std.mem.eql(u8, argv[1], "--build-ns-image")) {
        building = true;
        i = 2;
    }
    var config: ?[]const u8 = null;
    while (i < argv.len) : (i += 1) {
        const a: []const u8 = argv[i];
        if ((std.mem.eql(u8, a, "-cp") or std.mem.eql(u8, a, "--classpath")) and i + 1 < argv.len) {
            i += 1;
            cp_arg = argv[i];
        } else if (std.mem.eql(u8, a, "--config") and i + 1 < argv.len) {
            i += 1;
            config = argv[i];
        } else if (std.mem.eql(u8, a, "--init") and i + 1 < argv.len) {
            i += 1;
        } else break;
    }
    const cwd = @import("lib_fs.zig").userDir() orelse return;
    if (config) |c| {
        config_abs = if (c.len > 0 and c[0] == '/') c else std.fmt.bufPrint(&config_buf, "{s}/{s}", .{ cwd, c }) catch return;
    } else if (std.Io.Dir.cwd().access(sys.io(), "bb.edn", .{})) |_| {
        config_abs = std.fmt.bufPrint(&config_buf, "{s}/bb.edn", .{cwd}) catch return;
    } else |_| {}
    if (config_abs == null and cp_arg == null) return;
    exe_stamp = stampAt("/proc/self/exe", true);
    if (exe_stamp.present == 0) return;
    var h = std.hash.Wyhash.init(0x6e73696d67);
    h.update(std.mem.asBytes(&exe_stamp));
    const check = image.checkValue();
    h.update(std.mem.asBytes(&check));
    hashBytes(&h, config_abs orelse "");
    if (config_abs) |c| {
        const f = std.Io.Dir.openFileAbsolute(sys.io(), c, .{}) catch return;
        defer f.close(sys.io());
        var chunk: [16 << 10]u8 = undefined;
        while (true) {
            const n = f.readStreaming(sys.io(), &.{&chunk}) catch |e| switch (e) {
                error.EndOfStream => 0,
                else => return,
            };
            if (n == 0) break;
            h.update(chunk[0..n]);
        }
    }
    hashBytes(&h, cp_arg orelse "");
    if (cp_arg) |cp| {
        var it = std.mem.splitScalar(u8, cp, ':');
        while (it.next()) |e| if (e.len == 0 or e[0] != '/') {
            hashBytes(&h, cwd);
            break;
        };
    }
    key = h.final();
    dir = if (std.c.getenv("FBB_NS_IMAGE_DIR")) |d|
        std.fmt.bufPrint(&dir_buf, "{s}", .{std.mem.span(d)}) catch return
    else if (std.c.getenv("XDG_CACHE_HOME")) |d|
        std.fmt.bufPrint(&dir_buf, "{s}/snabb", .{std.mem.span(d)}) catch return
    else if (std.c.getenv("HOME")) |d|
        std.fmt.bufPrint(&dir_buf, "{s}/.cache/snabb", .{std.mem.span(d)}) catch return
    else
        return;
    img_path = std.fmt.bufPrint(&path_buf, "{s}/ns-{x:0>16}.img", .{ dir, key }) catch return;
    sync_build = std.c.getenv("FBB_NS_IMAGE_SYNC") != null;
    debugging = std.c.getenv("FBB_NS_IMAGE_DEBUG") != null;
    enabled = true;
}

// ---------------------------------------------------------------- file

const Header = extern struct {
    magic: [8]u8,
    check: u64,
    page: u64,
    key: u64,
    exe: Stamp,
    globals_len: u64,
    inputs_n: u64,
    pool_len: u64,
    names_len: u64,
    volatile_len: u64,
    excl_len: u64,
    runs_n: u64,
    heap_end: u64,
    code_end: u64,
    data_off: u64,
    total_len: u64,
};

const Run = extern struct { addr: u64, len: u64, off: u64 };

const max_runs = 16 << 10;
var runs: [max_runs]Run = undefined;
var runs_n: usize = 0;

/// Map the image for this key over the core image when it holds; after
/// image.load and before anything allocates.
pub inline fn load() void {
    if (enabled and !building) loadSlow();
}

fn loadSlow() linksection(".text.nsimage") void {
    const f = std.Io.Dir.openFileAbsolute(sys.io(), img_path, .{}) catch return debug("none at {s}", .{img_path});
    defer f.close(sys.io());
    var h: Header = undefined;
    if ((f.readPositionalAll(sys.io(), std.mem.asBytes(&h), 0) catch return) != @sizeOf(Header)) return;
    const size = f.length(sys.io()) catch return;
    if (!std.mem.eql(u8, &h.magic, &magic) or h.check != image.checkValue() or h.page != std.heap.pageSize() or h.key != key or !std.meta.eql(h.exe, exe_stamp)) return;
    if (h.globals_len != image.globalsLen() or h.total_len != size or h.inputs_n > max_inputs or h.pool_len > pool.len or h.names_len > image_names.buf.len or h.volatile_len > volatile_inputs.buf.len or h.excl_len > excluded.buf.len or h.runs_n > max_runs) return;
    var off: u64 = @sizeOf(Header);
    var g: [image.globalsLen()]u8 = undefined;
    if (!readAt(f, &g, &off)) return;
    if (!readAt(f, std.mem.sliceAsBytes(inputs[0..h.inputs_n]), &off)) return;
    if (!readAt(f, pool[0..h.pool_len], &off)) return;
    inputs_n = h.inputs_n;
    pool_len = h.pool_len;
    // Names first: a run whose inputs changed still asks for all of them.
    if (!readAt(f, image_names.buf[0..h.names_len], &off)) return;
    image_names.len = h.names_len;
    if (!readAt(f, volatile_inputs.buf[0..h.volatile_len], &off)) return;
    volatile_inputs.len = h.volatile_len;
    for (inputs[0..inputs_n]) |in| if (!inputHolds(in)) {
        debug("{s} changed: {s}", .{ @tagName(in.kind), poolGet(in.name_off, in.name_len) });
        var b: [16]u8 = undefined;
        switch (in.kind) {
            .env => volatile_inputs.add(poolGet(in.name_off, in.name_len)),
            .tty => volatile_inputs.add(std.fmt.bufPrint(&b, "tty:{d}", .{in.arg}) catch return),
            else => {},
        }
        return;
    };
    if (!readAt(f, excluded.buf[0..h.excl_len], &off)) return;
    excluded.len = h.excl_len;
    if (!readAt(f, std.mem.sliceAsBytes(runs[0..h.runs_n]), &off)) return;
    runs_n = h.runs_n;
    for (runs[0..runs_n]) |r| {
        const inside = (r.addr >= heap.heap_base and r.addr + r.len <= heap.heap_base + heap.blocksCount() * heap.block_bytes) or
            (r.addr >= heap.code_base and r.addr + r.len <= heap.code_base + heap.code_len);
        if (!inside or r.off + r.len > size or r.off % h.page != 0 or r.addr % h.page != 0) return;
    }
    // From here the core image is overwritten: a failure cannot go back.
    for (runs[0..runs_n]) |r| {
        const p = posix.mmap(@ptrFromInt(r.addr), r.len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .FIXED = true }, f.handle, r.off) catch {
            std.debug.print("snabb: cannot map the namespace image {s}; remove it or set FBB_NO_NS_IMAGE=1\n", .{img_path});
            sys.exit(70);
        };
        posix.madvise(p.ptr, r.len, posix.MADV.RANDOM) catch {};
    }
    image.restoreGlobals(&g);
    heap.adoptImage(h.heap_end, h.code_end);
    mapped = true;
    debug("mapped {s}: {d} runs, excluded: {s}", .{ img_path, runs_n, excluded.slice() });
    // The newest use keeps it from eviction.
    _ = linux.utimensat(f.handle, null, null, 0);
}

fn readAt(f: std.Io.File, buf: []u8, off: *u64) linksection(".text.nsimage") bool {
    const n = f.readPositionalAll(sys.io(), buf, off.*) catch return false;
    off.* += buf.len;
    return n == buf.len;
}

/// Spans of pages in [lo, hi) written since start, or never mapped from a
/// file: what the image must hold.
fn collectRuns(pm: std.Io.File, lo: usize, hi: usize, page: usize) linksection(".text.nsimage") bool {
    var entries: [512]u64 = undefined;
    var p = std.mem.alignBackward(usize, lo, page);
    const end = std.mem.alignForward(usize, hi, page);
    while (p < end) {
        const n: usize = @min(entries.len, (end - p) / page);
        const got = pm.readPositionalAll(sys.io(), std.mem.sliceAsBytes(entries[0..n]), (p / page) * 8) catch return false;
        if (got != n * 8) return false;
        for (entries[0..n], 0..) |e, i| {
            const present = e >> 63 & 1 == 1;
            const swapped = e >> 62 & 1 == 1;
            const file = e >> 61 & 1 == 1;
            if (!(swapped or (present and !file))) continue;
            const a = p + i * page;
            if (runs_n > 0 and runs[runs_n - 1].addr + runs[runs_n - 1].len == a) {
                runs[runs_n - 1].len += page;
            } else {
                if (runs_n == max_runs) return false;
                runs[runs_n] = .{ .addr = a, .len = page, .off = 0 };
                runs_n += 1;
            }
        }
        p += n * page;
    }
    return true;
}

fn save() linksection(".text.nsimage") !void {
    regex.releaseForImage();
    if (regex.compiled_count != 0 or eval.bindings_len != 0 or eval.stack_top != 0) return error.NotQuiet;
    const page = std.heap.pageSize();
    const pm = try std.Io.Dir.openFileAbsolute(sys.io(), "/proc/self/pagemap", .{});
    defer pm.close(sys.io());
    runs_n = 0;
    if (!collectRuns(pm, heap.heap_base, heap.frontier, page)) return error.TooManyRuns;
    if (!collectRuns(pm, heap.code_base, heap.code_top, page)) return error.TooManyRuns;
    const g = image.globalsLen();
    var off: u64 = @sizeOf(Header) + g + inputs_n * @sizeOf(Input) + pool_len + loaded_names.len + volatile_inputs.len + excluded.len + runs_n * @sizeOf(Run);
    off = std.mem.alignForward(u64, off, alignment);
    const data_off = off;
    for (runs[0..runs_n]) |*r| {
        r.off = off;
        off += r.len;
    }
    const h = Header{ .magic = magic, .check = image.checkValue(), .page = page, .key = key, .exe = exe_stamp, .globals_len = g, .inputs_n = inputs_n, .pool_len = pool_len, .names_len = loaded_names.len, .volatile_len = volatile_inputs.len, .excl_len = excluded.len, .runs_n = runs_n, .heap_end = heap.frontier, .code_end = heap.code_top, .data_off = data_off, .total_len = off };
    var tmp_buf: [posix.PATH_MAX]u8 = undefined;
    const tmp = try std.fmt.bufPrint(&tmp_buf, "{s}.{d}.tmp", .{ img_path, linux.getpid() });
    const f = try std.Io.Dir.createFileAbsolute(sys.io(), tmp, .{});
    errdefer std.Io.Dir.deleteFileAbsolute(sys.io(), tmp) catch {};
    {
        defer f.close(sys.io());
        var w: u64 = 0;
        try writeAt(f, std.mem.asBytes(&h), &w);
        try image.writeGlobals(f, &w);
        try writeAt(f, std.mem.sliceAsBytes(inputs[0..inputs_n]), &w);
        try writeAt(f, pool[0..pool_len], &w);
        try writeAt(f, loaded_names.slice(), &w);
        try writeAt(f, volatile_inputs.slice(), &w);
        try writeAt(f, excluded.slice(), &w);
        try writeAt(f, std.mem.sliceAsBytes(runs[0..runs_n]), &w);
        for (runs[0..runs_n]) |r| {
            const p: [*]const u8 = @ptrFromInt(r.addr);
            try f.writePositionalAll(sys.io(), p[0..r.len], r.off);
        }
        // The last run may end short of a page in the file: give it its size.
        try f.setLength(sys.io(), off);
        // On disk before it is named: a crash cannot leave a short image, and
        // its pages are clean, not dirty page cache, for the first runs.
        try f.sync(sys.io());
    }
    try std.Io.Dir.renameAbsolute(tmp, img_path, sys.io());
    evict();
}

fn writeAt(f: std.Io.File, b: []const u8, off: *u64) linksection(".text.nsimage") !void {
    try f.writePositionalAll(sys.io(), b, off.*);
    off.* += b.len;
}

/// Keep the newest keep_images images; drop builders' leftovers.
fn evict() linksection(".text.nsimage") void {
    var d = std.Io.Dir.openDirAbsolute(sys.io(), dir, .{ .iterate = true }) catch return;
    defer d.close(sys.io());
    const Entry = struct { name: [64]u8, len: usize, mtime: i128 };
    var found: [64]Entry = undefined;
    var n: usize = 0;
    var it = d.iterate();
    while (it.next(sys.io()) catch null) |e| {
        if (!std.mem.startsWith(u8, e.name, "ns-") or e.name.len > 64) continue;
        const st = d.statFile(sys.io(), e.name, .{}) catch continue;
        if (std.mem.endsWith(u8, e.name, ".tmp")) {
            if (sys.nanoTimestamp() - st.mtime.toNanoseconds() > 3600 * std.time.ns_per_s) d.deleteFile(sys.io(), e.name) catch {};
            continue;
        }
        if (!std.mem.endsWith(u8, e.name, ".img") or n == found.len) continue;
        found[n] = .{ .name = undefined, .len = e.name.len, .mtime = st.mtime.toNanoseconds() };
        @memcpy(found[n].name[0..e.name.len], e.name);
        n += 1;
    }
    if (n <= keep_images) return;
    std.mem.sort(Entry, found[0..n], {}, struct {
        fn newer(_: void, a: Entry, b: Entry) bool {
            return a.mtime > b.mtime;
        }
    }.newer);
    for (found[keep_images..n]) |e| {
        d.deleteFile(sys.io(), e.name[0..e.len]) catch {};
        var lock: [80]u8 = undefined;
        d.deleteFile(sys.io(), std.fmt.bufPrint(&lock, "{s}.lock", .{e.name[0..e.len]}) catch continue) catch {};
    }
}

// ---------------------------------------------------------------- builder

/// The builder, after config!: load FBB_NS_BUILD's namespaces in order.
pub fn build(require: *const fn ([]const u8) void) linksection(".text.nsimage") void {
    std.Io.Dir.cwd().createDirPath(sys.io(), dir) catch {};
    var lock_buf: [posix.PATH_MAX]u8 = undefined;
    const lock_path = std.fmt.bufPrint(&lock_buf, "{s}.lock", .{img_path}) catch return;
    const lock = std.Io.Dir.createFileAbsolute(sys.io(), lock_path, .{ .truncate = false }) catch return;
    sys.flock(lock.handle, posix.LOCK.EX | posix.LOCK.NB) catch return;
    excluded.addAll(std.mem.span(std.c.getenv("FBB_NS_EXCLUDE") orelse ""));
    volatile_inputs.addAll(std.mem.span(std.c.getenv("FBB_NS_VOLATILE") orelse ""));
    tracking = true;
    var it = std.mem.tokenizeScalar(u8, std.mem.span(std.c.getenv("FBB_NS_BUILD") orelse ""), ' ');
    while (it.next()) |n| {
        if (excluded.contains(n) or loaded_names.contains(n) or tainted.contains(n)) continue;
        require(n);
        if (heap.used() > build_heap_max) return;
    }
    tracking = false;
    if (overflow) return;
    if (tainted.len > 0) {
        debug("round {s}: excluding {s}", .{ std.mem.span(std.c.getenv("FBB_NS_ROUND") orelse "0"), tainted.slice() });
        return again(lock);
    }
    save() catch |e| return std.debug.print("snabb: namespace image not saved: {s}\n", .{@errorName(e)});
    debug("saved {s}: {s}; excluded: {s}", .{ img_path, loaded_names.slice(), excluded.slice() });
}

/// Run the builder again, the tainted namespaces excluded: this one's heap
/// already holds what they did.
fn again(lock: std.Io.File) linksection(".text.nsimage") void {
    const round = std.fmt.parseInt(u32, std.mem.span(std.c.getenv("FBB_NS_ROUND") orelse "0"), 10) catch 0;
    if (round >= max_rounds) return;
    excluded.addAll(tainted.slice());
    var round_buf: [16]u8 = undefined;
    const round_s = std.fmt.bufPrint(&round_buf, "{d}", .{round + 1}) catch return;
    lock.close(sys.io());
    exec("/proc/self/exe", @import("main.zig").commandLine(), &.{ .{ "FBB_NS_EXCLUDE", excluded.slice() }, .{ "FBB_NS_VOLATILE", volatile_inputs.slice() }, .{ "FBB_NS_ROUND", round_s } });
}

// ---------------------------------------------------------------- asking

/// At the first idle wait and at exit: start a builder when this run
/// loaded a namespace from source that the image lacks.
pub inline fn request() void {
    if (enabled) requestSlow();
}

fn requestSlow() linksection(".text.nsimage") void {
    // Once per process, and again only when more namespaces loaded since.
    if (!enabled or building or requested or loaded_names.len == checked_len) return;
    checked_len = loaded_names.len;
    var any = false;
    var it = std.mem.tokenizeScalar(u8, loaded_names.slice(), ' ');
    // A stale image's names still give the order, but none counts as had.
    while (it.next()) |n| if (!mapped or (!image_names.contains(n) and !excluded.contains(n))) {
        any = true;
    };
    if (!any) return;
    requested = true;
    var all: Names = .{};
    all.addAll(image_names.slice());
    all.addAll(loaded_names.slice());
    var argv_buf: [6][:0]const u8 = undefined;
    var n: usize = 0;
    argv_buf[n] = "snabb";
    n += 1;
    argv_buf[n] = "--build-ns-image";
    n += 1;
    var cfg_z: [posix.PATH_MAX + 1]u8 = undefined;
    var cp_z: [16 << 10]u8 = undefined;
    if (config_abs) |c| {
        argv_buf[n] = "--config";
        argv_buf[n + 1] = std.fmt.bufPrintSentinel(&cfg_z, "{s}", .{c}, 0) catch return;
        n += 2;
    }
    if (cp_arg) |c| {
        argv_buf[n] = "-cp";
        argv_buf[n + 1] = std.fmt.bufPrintSentinel(&cp_z, "{s}", .{c}, 0) catch return;
        n += 2;
    }
    spawn(argv_buf[0..n], &.{ .{ "FBB_NS_BUILD", all.slice() }, .{ "FBB_NS_EXCLUDE", if (mapped) excluded.slice() else "" }, .{ "FBB_NS_VOLATILE", volatile_inputs.slice() }, .{ "FBB_NS_ROUND", "0" } });
}

const Env = struct { []const u8, []const u8 };

var env_store: [256 << 10]u8 = undefined;
var envp_buf: [1024:null]?[*:0]const u8 = undefined;
var argvp_buf: [64:null]?[*:0]const u8 = undefined;

/// envp: this process's environment with SETS replacing their names.
fn buildEnv(sets: []const Env) linksection(".text.nsimage") ?[*:null]const ?[*:0]const u8 {
    var used: usize = 0;
    var n: usize = 0;
    outer: for (sys.environ()) |entry| {
        const e = std.mem.span(entry);
        for (sets) |s| if (e.len > s[0].len and e[s[0].len] == '=' and std.mem.startsWith(u8, e, s[0])) continue :outer;
        if (n + sets.len >= envp_buf.len) return null;
        envp_buf[n] = entry;
        n += 1;
    }
    for (sets) |s| {
        const z = std.fmt.bufPrintSentinel(env_store[used..], "{s}={s}", .{ s[0], s[1] }, 0) catch return null;
        envp_buf[n] = z.ptr;
        n += 1;
        used += z.len + 1;
    }
    envp_buf[n] = null;
    return &envp_buf;
}

fn buildArgv(argv: []const [:0]const u8) linksection(".text.nsimage") ?[*:null]const ?[*:0]const u8 {
    if (argv.len >= argvp_buf.len) return null;
    for (argv, 0..) |a, i| argvp_buf[i] = a.ptr;
    argvp_buf[argv.len] = null;
    return &argvp_buf;
}

fn exec(path: [*:0]const u8, argv: []const [:0]const u8, sets: []const Env) linksection(".text.nsimage") void {
    const envp = buildEnv(sets) orelse return;
    const av = buildArgv(argv) orelse return;
    @import("lib_str.zig").flushStdout();
    _ = linux.execve(path, av, envp);
}

/// A builder detached from this run: its own session, stdio on /dev/null
/// (stderr kept when FBB_NS_IMAGE_SYNC is set), no other descriptor, and
/// reparented at once, so a caller reading this run's output never waits
/// for it and no zombie stays behind.
fn spawn(argv: []const [:0]const u8, sets: []const Env) linksection(".text.nsimage") void {
    const envp = buildEnv(sets) orelse return;
    const av = buildArgv(argv) orelse return;
    @import("lib_str.zig").flushStdout();
    const pid = linux.fork();
    if (@as(isize, @bitCast(pid)) < 0) return;
    if (pid == 0) {
        _ = linux.setsid();
        const null_fd = linux.open("/dev/null", .{ .ACCMODE = .RDWR }, 0);
        if (@as(isize, @bitCast(null_fd)) >= 0) {
            _ = linux.dup2(@intCast(null_fd), 0);
            _ = linux.dup2(@intCast(null_fd), 1);
            if (!sync_build) _ = linux.dup2(@intCast(null_fd), 2);
        }
        _ = linux.syscall3(.close_range, 3, std.math.maxInt(u32), 0);
        if (!sync_build) {
            const g = linux.fork();
            if (g != 0) linux.exit(0);
        }
        _ = linux.execve("/proc/self/exe", av, envp);
        linux.exit(127);
    }
    var status: i32 = 0;
    _ = linux.waitpid(@intCast(pid), &status, 0);
}
