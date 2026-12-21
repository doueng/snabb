//! The file system calls behind java.io.File and java.nio.file (clj/host.clj):
//! each native is one system call on a path string, and the classes around
//! them are Clojure. Names are snabb.impl/file-*.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const err = @import("err.zig");
const limits = @import("limits.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.implArity;
const Value = value.Value;
const E = err.Error;
const posix = std.posix;
const regex = @import("regex.zig");

/// A path argument as a NUL-terminated copy, for the C calls.
fn cpath(v: Value, buf: *[posix.PATH_MAX + 1]u8) E![:0]const u8 {
    if (!v.is(.string)) return err.throwf(.IllegalArgumentException, "path must be a string", .{});
    const s = str.bytesOf(v);
    if (s.len > posix.PATH_MAX) return err.throwf(.IOException, "path too long", .{});
    @memcpy(buf[0..s.len], s);
    buf[s.len] = 0;
    return buf[0..s.len :0];
}

/// (file-stat* path follow?) -> [type size mtime-ms mode uid gid atime-ms dev ino
/// nlink] or nil, type :file, :dir, :link or :other.
fn statF(args: []Value) E!Value {
    try arity(args, 2, "file-stat*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    @import("ns_image.zig").inputPath(p, args[1].truthy());
    const flags: u32 = if (args[1].truthy()) 0 else posix.AT.SYMLINK_NOFOLLOW;
    const st = sys.fstatatZ(posix.AT.FDCWD, p, flags) catch return .nil;
    const kind: []const u8 = switch (st.mode & posix.S.IFMT) {
        posix.S.IFREG => "file",
        posix.S.IFDIR => "dir",
        posix.S.IFLNK => "link",
        else => "other",
    };
    const ns = @import("ns.zig");
    const mt = st.mtime();
    const ms = mt.sec * 1000 + @divTrunc(mt.nsec, 1_000_000);
    const at = st.atime();
    const ams = at.sec * 1000 + @divTrunc(at.nsec, 1_000_000);
    return coll.vectorFrom(&.{ try ns.kw(kind), try num.makeLong(st.size), try num.makeLong(ms), try num.makeLong(st.mode & 0o7777), try num.makeLong(st.uid), try num.makeLong(st.gid), try num.makeLong(ams), try num.makeLong(@bitCast(@as(u64, st.dev))), try num.makeLong(@bitCast(@as(u64, st.ino))), try num.makeLong(@intCast(st.nlink)) });
}

/// (file-access* path mode): access(2), mode 4 read, 2 write, 1 execute.
fn accessF(args: []Value) E!Value {
    try arity(args, 2, "file-access*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    @import("ns_image.zig").inputPath(p, true);
    const mode: u32 = @intCast(try num.toLong(args[1]));
    sys.accessZ(p, mode) catch return .false;
    return .true;
}

/// (file-list* path) -> the names in a directory, unsorted, or nil.
fn listF(args: []Value) E!Value {
    try arity(args, 1, "file-list*");
    const path = str.bytesOf(args[0]);
    var d = std.Io.Dir.cwd().openDir(sys.io(), if (path.len == 0) "." else path, .{ .iterate = true }) catch return .nil;
    defer d.close(sys.io());
    var out = coll.empty_vector;
    var it = d.iterate();
    var n: u32 = 0;
    while (it.next(sys.io()) catch return .nil) |e| : (n += 1) {
        if (n >= 1 << 24) return err.throwf(.IOException, "directory too large: {s}", .{path});
        out = try coll.vecConj(out, try str.fromBytes(e.name));
    }
    return out;
}

/// (file-mkdir* path) -> true when made.
fn mkdirF(args: []Value) E!Value {
    try arity(args, 1, "file-mkdir*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    sys.mkdirZ(p, 0o777) catch return .false;
    return .true;
}

/// (file-delete* path) -> true when the file or empty directory went.
fn deleteF(args: []Value) E!Value {
    try arity(args, 1, "file-delete*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    sys.unlinkZ(p) catch {
        sys.rmdirZ(p) catch return .false;
    };
    return .true;
}

/// (file-rename* from to) -> true when moved.
fn renameF(args: []Value) E!Value {
    try arity(args, 2, "file-rename*");
    var a: [posix.PATH_MAX + 1]u8 = undefined;
    var b: [posix.PATH_MAX + 1]u8 = undefined;
    sys.renameZ(try cpath(args[0], &a), try cpath(args[1], &b)) catch return .false;
    return .true;
}

/// (file-create* path) -> true when a new empty file was made (O_EXCL).
fn createF(args: []Value) E!Value {
    try arity(args, 1, "file-create*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const fd = sys.openZ(p, .{ .ACCMODE = .WRONLY, .CREAT = true, .EXCL = true, .CLOEXEC = true }, 0o666) catch |e| switch (e) {
        error.PathAlreadyExists => return .false,
        else => return err.throwf(.IOException, "{s}", .{@errorName(e)}),
    };
    sys.close(fd);
    return .true;
}

/// (file-realpath* path) -> the canonical path, or nil when it does not exist.
fn realpathF(args: []Value) E!Value {
    try arity(args, 1, "file-realpath*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    @import("ns_image.zig").inputPath(p, true);
    var out: [posix.PATH_MAX]u8 = undefined;
    const r = sys.realpathZ(p, &out) catch return .nil;
    return str.fromBytes(r);
}

/// (file-writer* path append?) -> a writer on the file (lib_str.writeTo).
fn writerF(args: []Value) E!Value {
    try arity(args, 2, "file-writer*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const fd = sys.openZ(p, .{ .ACCMODE = .WRONLY, .CREAT = true, .TRUNC = !args[1].truthy(), .APPEND = args[1].truthy(), .CLOEXEC = true }, 0o666) catch |e| {
        const why = switch (e) {
            error.FileNotFound => "No such file or directory",
            error.AccessDenied, error.PermissionDenied => "Permission denied",
            error.IsDir => "Is a directory",
            else => @errorName(e),
        };
        return err.throwf(.FileNotFoundException, "{s} ({s})", .{ str.bytesOf(args[0]), why });
    };
    if (fd < 3 or fd >= @import("lib_str.zig").closed_writer) {
        sys.close(fd);
        return err.throwf(.IOException, "too many open files", .{});
    }
    return @import("lib_str.zig").makeWriter(@intCast(fd));
}

/// (classpath*) -> the -cp entries, in order.
fn classpathF(args: []Value) E!Value {
    try arity(args, 0, "classpath*");
    const rt = @import("rt.zig");
    var out = coll.empty_vector;
    for (rt.classpath[0..rt.classpath_len]) |p| out = try coll.vecConj(out, try str.fromBytes(p));
    return out;
}

/// Paths added at run time (babashka.classpath/add-classpath) live here,
/// since rt.classpath holds slices and a string on the heap can move away.
var added_paths: [limits.classpath_added_bytes_max]u8 = undefined;
var added_used: usize = 0;

/// (add-classpath* path): path joins the classpath, after the -cp entries;
/// "a:b" adds both.
fn addClasspathF(args: []Value) E!Value {
    try arity(args, 1, "add-classpath*");
    const rt = @import("rt.zig");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "add-classpath takes a string", .{});
    var parts = std.mem.splitScalar(u8, str.bytesOf(args[0]), ':');
    while (parts.next()) |p| {
        if (p.len == 0) continue;
        if (rt.classpath_len == rt.classpath.len) return err.throwf(.IllegalStateException, "classpath full: {d} entries", .{rt.classpath.len});
        if (p.len > added_paths.len - added_used) return err.throwf(.IllegalStateException, "classpath full: limits.classpath_added_bytes_max", .{});
        const dst = added_paths[added_used .. added_used + p.len];
        @memcpy(dst, p);
        added_used += p.len;
        rt.classpath[rt.classpath_len] = dst;
        rt.classpath_len += 1;
    }
    return .nil;
}

var user_dir_buf: [posix.PATH_MAX]u8 = undefined;
var user_dir: ?[]const u8 = null;

/// Java's user.dir: the working directory snabb started in (main reads it
/// first thing), fixed from then on as the JVM's is, so a chdir through
/// babashka.ffi, or the directory's removal, leaves it be.
pub fn userDir() ?[]const u8 {
    if (user_dir == null) user_dir = sys.getcwd(&user_dir_buf) catch null;
    return user_dir;
}

/// (file-cwd*) -> the working directory (Java's user.dir).
fn cwdF(args: []Value) E!Value {
    try arity(args, 0, "file-cwd*");
    @import("ns_image.zig").inputCwd();
    const r = userDir() orelse return err.throwf(.IOException, "getcwd failed", .{});
    return str.fromBytes(r);
}

/// Linux struct statfs (aarch64/x86_64 64-bit ABI).
const Statfs = extern struct {
    f_type: isize,
    f_bsize: isize,
    f_blocks: u64,
    f_bfree: u64,
    f_bavail: u64,
    f_files: u64,
    f_ffree: u64,
    f_fsid: [2]i32,
    f_namelen: isize,
    f_frsize: isize,
    f_flags: isize,
    f_spare: [4]isize,
};

/// (file-space* path) -> [total free usable] bytes of the file system path
/// is on, Java's File.getTotalSpace, getFreeSpace and getUsableSpace, or
/// nil when path cannot be stat'ed (Java then answers 0).
fn spaceF(args: []Value) E!Value {
    try arity(args, 1, "file-space*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    var st: Statfs = undefined;
    const rc = std.os.linux.syscall2(.statfs, @intFromPtr(p.ptr), @intFromPtr(&st));
    if (std.os.linux.errno(rc) != .SUCCESS) return .nil;
    const f: u64 = @intCast(if (st.f_frsize != 0) st.f_frsize else st.f_bsize);
    return coll.vectorFrom(&.{ try num.makeLong(@bitCast(st.f_blocks *% f)), try num.makeLong(@bitCast(st.f_bfree *% f)), try num.makeLong(@bitCast(st.f_bavail *% f)) });
}

/// (file-set-mtime* path ms) -> true when set.
fn setMtimeF(args: []Value) E!Value {
    try arity(args, 2, "file-set-mtime*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const ms = try num.toLong(args[1]);
    const t = std.os.linux.timespec{ .sec = @divFloor(ms, 1000), .nsec = @mod(ms, 1000) * 1_000_000 };
    var times = [2]std.os.linux.timespec{ t, t };
    const rc = std.os.linux.utimensat(std.os.linux.AT.FDCWD, p, &times, 0);
    if (std.os.linux.errno(rc) != .SUCCESS) return .false;
    return .true;
}

/// (file-chmod* path mode) -> true when set.
fn chmodF(args: []Value) E!Value {
    try arity(args, 2, "file-chmod*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const mode: posix.mode_t = @intCast(try num.toLong(args[1]));
    const rc = std.os.linux.fchmodat(std.os.linux.AT.FDCWD, p, mode);
    if (std.os.linux.errno(rc) != .SUCCESS) return .false;
    return .true;
}

/// (file-read-bytes* path) -> the file's bytes as a byte[], or nil.
fn readBytesF(args: []Value) E!Value {
    try arity(args, 1, "file-read-bytes*");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "path must be a string", .{});
    const text = @import("rt.zig").readFile(str.bytesOf(args[0])) orelse return .nil;
    return @import("lib_str.zig").byteArray(text);
}

/// (file-write-bytes* path bytes append? [mode]) -> true; creates the file
/// with mode, 0666 by default as Java's, less the umask.
fn writeBytesF(args: []Value) E!Value {
    if (args.len != 3 and args.len != 4) try arity(args, 3, "file-write-bytes*");
    const mode: posix.mode_t = if (args.len == 4) @intCast(try num.toLong(args[3]) & 0o7777) else 0o666;
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const bytes = try @import("lib_str.zig").bytesArg(args[1]);
    const flags: posix.O = .{ .ACCMODE = .WRONLY, .CREAT = true, .APPEND = args[2].truthy(), .TRUNC = !args[2].truthy(), .CLOEXEC = true };
    const fd = sys.openZ(p, flags, mode) catch return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{p});
    defer sys.close(fd);
    var off: usize = 0;
    var tries: u32 = 0;
    while (off < bytes.len and tries < 1 << 20) : (tries += 1) {
        off += sys.write(fd, bytes[off..]) catch return err.throwf(.IOException, "write failed: {s}", .{p});
    }
    return .true;
}

/// (file-truncate* path len) -> true; creates the file. RandomAccessFile's
/// setLength: a sparse 200 MB file costs no 200 MB array (1.6 GB of heap,
/// 8 bytes an element), which no capped heap holds (memcap.zig).
fn truncateF(args: []Value) E!Value {
    try arity(args, 2, "file-truncate*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    const len = try num.toLong(args[1]);
    if (len < 0) return err.throwf(.IOException, "Negative seek offset", .{});
    const fd = sys.openZ(p, .{ .ACCMODE = .WRONLY, .CREAT = true, .CLOEXEC = true }, 0o666) catch return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{p});
    defer sys.close(fd);
    sys.ftruncate(fd, @intCast(len)) catch |e| return err.throwf(.IOException, "{s}: {s}", .{ p, @errorName(e) });
    return .true;
}

/// (file-symlink* target link) -> nil, or the errno name when it failed.
fn symlinkF(args: []Value) E!Value {
    try arity(args, 2, "file-symlink*");
    var a: [posix.PATH_MAX + 1]u8 = undefined;
    var b: [posix.PATH_MAX + 1]u8 = undefined;
    sys.symlinkZ(try cpath(args[0], &a), try cpath(args[1], &b)) catch |e| return str.fromBytes(@errorName(e));
    return .nil;
}

/// (file-link* existing link) -> nil, or the errno name when it failed.
fn linkF(args: []Value) E!Value {
    try arity(args, 2, "file-link*");
    var a: [posix.PATH_MAX + 1]u8 = undefined;
    var b: [posix.PATH_MAX + 1]u8 = undefined;
    sys.linkZ(try cpath(args[0], &a), try cpath(args[1], &b)) catch |e| return str.fromBytes(@errorName(e));
    return .nil;
}

/// (file-readlink* path) -> the link's target as written, or nil.
fn readlinkF(args: []Value) E!Value {
    try arity(args, 1, "file-readlink*");
    var buf: [posix.PATH_MAX + 1]u8 = undefined;
    const p = try cpath(args[0], &buf);
    @import("ns_image.zig").inputPath(p, false);
    var out: [posix.PATH_MAX]u8 = undefined;
    const r = sys.readlinkZ(p, &out) catch return .nil;
    return str.fromBytes(r);
}

/// One walk of file-glob*: the pattern, babashka.fs/match's options, the
/// matches so far and the path being visited, built in place.
const Glob = struct {
    rx: *value.Regex,
    hidden: bool,
    max_depth: i64,
    out: Value,
    arena: @import("raw.zig").Allocator,
    buf: [posix.PATH_MAX + 1]u8 = undefined,
    len: usize = 0,

    fn path(g: *Glob) []const u8 {
        return g.buf[0..g.len];
    }

    /// Files/isHidden on Linux: the name starts with a dot.
    fn hiddenName(p: []const u8) bool {
        const i = if (std.mem.lastIndexOfScalar(u8, p, '/')) |k| k + 1 else 0;
        return i < p.len and p[i] == '.';
    }

    fn match(g: *Glob) E!void {
        const p = g.path();
        // A name that is not UTF-8 cannot be matched by the UTF pattern.
        if (!std.unicode.utf8ValidateSlice(p)) return;
        if ((try regex.exec(g.rx, p, 0, .full, true)) != null) g.out = try coll.vecConj(g.out, try str.fromBytes(p));
    }

    /// Files/walkFileTree without FOLLOW_LINKS under match's visitor: a
    /// directory at max-depth is visited as a file, one that cannot be
    /// opened fails (and is not matched), and a hidden one below the root is
    /// skipped unless hidden.
    fn walk(g: *Glob, depth: i64) E!void {
        if (depth > limits.fs_walk_depth_max) return err.throwf(.IOException, "directory tree deeper than {d} levels: {s}", .{ limits.fs_walk_depth_max, g.path() });
        g.buf[g.len] = 0;
        const st = sys.fstatatZ(posix.AT.FDCWD, g.buf[0..g.len :0], posix.AT.SYMLINK_NOFOLLOW) catch return;
        const is_dir = (st.mode & posix.S.IFMT) == posix.S.IFDIR;
        if (!is_dir or depth >= g.max_depth) {
            if (g.hidden or !hiddenName(g.path())) try g.match();
            return;
        }
        var d = std.Io.Dir.cwd().openDir(sys.io(), g.path(), .{ .iterate = true }) catch return;
        defer d.close(sys.io());
        if (depth > 0) {
            if (!g.hidden and hiddenName(g.path())) return;
            try g.match();
        }
        var names: @import("raw.zig").List([]const u8) = .empty;
        var it = d.iterate();
        while (it.next(sys.io()) catch null) |e| {
            if (names.items().len >= 1 << 24) return err.throwf(.IOException, "directory too large: {s}", .{g.path()});
            names.append(g.arena, g.arena.dupe(u8, e.name) catch return err.outOfMemory()) catch return err.outOfMemory();
        }
        std.mem.sort([]const u8, names.items(), {}, struct {
            fn lt(_: void, a: []const u8, b: []const u8) bool {
                return std.mem.order(u8, a, b) == .lt;
            }
        }.lt);
        const base = g.len;
        for (names.items()) |n| {
            const sep: usize = if (base == 1 and g.buf[0] == '/') 0 else 1;
            if (base + sep + n.len > posix.PATH_MAX) return err.throwf(.IOException, "path too long under {s}", .{g.buf[0..base]});
            if (sep == 1) g.buf[base] = '/';
            @memcpy(g.buf[base + sep ..][0..n.len], n);
            g.len = base + sep + n.len;
            try g.walk(depth + 1);
            g.len = base;
        }
    }
};

/// (file-glob* root pattern hidden? max-depth) -> the paths under
/// root, root itself never, whose whole text pattern matches, in walk order
/// with each directory's names sorted: babashka.fs/match without
/// :follow-links, in one call instead of a Clojure visitor per entry.
fn globF(args: []Value) E!Value {
    try arity(args, 4, "file-glob*");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "path must be a string", .{});
    const root = str.bytesOf(args[0]);
    if (root.len == 0 or root.len > posix.PATH_MAX) return err.throwf(.IOException, "bad root path", .{});
    var arena = @import("raw.zig").Arena.init(@import("raw.zig").page);
    defer arena.deinit();
    var g = Glob{
        .rx = try regex.regexArg(args[1], "file-glob*"),
        .hidden = args[2].truthy(),
        .max_depth = try num.toLong(args[3]),
        .out = coll.empty_vector,
        .arena = arena.allocator(),
    };
    @memcpy(g.buf[0..root.len], root);
    g.len = root.len;
    try g.walk(0);
    return g.out;
}

pub const entries = [_]Entry{
    .{ .name = "file-glob*", .f = globF, .internal = true },
    .{ .name = "file-symlink*", .f = symlinkF, .internal = true },
    .{ .name = "file-link*", .f = linkF, .internal = true },
    .{ .name = "file-readlink*", .f = readlinkF, .internal = true },
    .{ .name = "file-read-bytes*", .f = readBytesF, .internal = true },
    .{ .name = "file-write-bytes*", .f = writeBytesF, .internal = true },
    .{ .name = "file-truncate*", .f = truncateF, .internal = true },
    .{ .name = "file-stat*", .f = statF, .internal = true },
    .{ .name = "file-access*", .f = accessF, .internal = true },
    .{ .name = "file-list*", .f = listF, .internal = true },
    .{ .name = "file-mkdir*", .f = mkdirF, .internal = true },
    .{ .name = "file-delete*", .f = deleteF, .internal = true },
    .{ .name = "file-rename*", .f = renameF, .internal = true },
    .{ .name = "file-create*", .f = createF, .internal = true },
    .{ .name = "file-realpath*", .f = realpathF, .internal = true },
    .{ .name = "file-cwd*", .f = cwdF, .internal = true },
    .{ .name = "file-writer*", .f = writerF, .internal = true },
    .{ .name = "classpath*", .f = classpathF, .internal = true },
    .{ .name = "add-classpath*", .f = addClasspathF, .internal = true },
    .{ .name = "file-set-mtime*", .f = setMtimeF, .internal = true },
    .{ .name = "file-chmod*", .f = chmodF, .internal = true },
    .{ .name = "file-space*", .f = spaceF, .internal = true },
};
