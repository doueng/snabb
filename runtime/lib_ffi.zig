//! babashka.ffi's native half (clj/ffi.clj): C functions linked into the
//! binary, found by name, called with the AAPCS64 convention; native memory
//! read and written by address; and callbacks, a fixed pool of C entry points
//! that call Clojure fns. snabb is static and cannot dlopen, so the libraries
//! are the ones linked in: SQLite (build.zig) and libc.
//!
//! A call passes up to 8 integer or pointer arguments in x0-x7, up to 8
//! doubles or floats in v0-v7, and integer arguments past 8 on the stack, in
//! order; variadic calls pass the same way on Linux. The Clojure side turns
//! every argument into a long or a double and narrows the return.
const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const linux = std.os.linux;
const sys = @import("sys");
const value = @import("value.zig");
const err = @import("err.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const coll = @import("coll.zig");
const eval = @import("eval.zig");
const lib_str = @import("lib_str.zig");
const lib_proc = @import("lib_proc.zig");
const limits = @import("limits.zig");
const fiber = @import("lib_fiber.zig");
const spawn = @import("ffi_spawn.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.implArity;
const Value = value.Value;
const E = err.Error;

// ---------------------------------------------------------------- symbols

/// SQLite's API as this build compiles it (THREADSAFE=0 leaves out the
/// mutexes, OMIT_LOAD_EXTENSION the loader).
const sqlite_names = [_][]const u8{
    "sqlite3_aggregate_context",
    "sqlite3_aggregate_count",
    "sqlite3_auto_extension",
    "sqlite3_autovacuum_pages",
    "sqlite3_backup_finish",
    "sqlite3_backup_init",
    "sqlite3_backup_pagecount",
    "sqlite3_backup_remaining",
    "sqlite3_backup_step",
    "sqlite3_bind_blob",
    "sqlite3_bind_blob64",
    "sqlite3_bind_double",
    "sqlite3_bind_int",
    "sqlite3_bind_int64",
    "sqlite3_bind_null",
    "sqlite3_bind_parameter_count",
    "sqlite3_bind_parameter_index",
    "sqlite3_bind_parameter_name",
    "sqlite3_bind_pointer",
    "sqlite3_bind_text",
    "sqlite3_bind_text16",
    "sqlite3_bind_text64",
    "sqlite3_bind_value",
    "sqlite3_bind_zeroblob",
    "sqlite3_bind_zeroblob64",
    "sqlite3_blob_bytes",
    "sqlite3_blob_close",
    "sqlite3_blob_open",
    "sqlite3_blob_read",
    "sqlite3_blob_reopen",
    "sqlite3_blob_write",
    "sqlite3_busy_handler",
    "sqlite3_busy_timeout",
    "sqlite3_cancel_auto_extension",
    "sqlite3_changes",
    "sqlite3_changes64",
    "sqlite3_clear_bindings",
    "sqlite3_close",
    "sqlite3_close_v2",
    "sqlite3_collation_needed",
    "sqlite3_collation_needed16",
    "sqlite3_column_blob",
    "sqlite3_column_bytes",
    "sqlite3_column_bytes16",
    "sqlite3_column_count",
    "sqlite3_column_database_name",
    "sqlite3_column_database_name16",
    "sqlite3_column_decltype",
    "sqlite3_column_decltype16",
    "sqlite3_column_double",
    "sqlite3_column_int",
    "sqlite3_column_int64",
    "sqlite3_column_name",
    "sqlite3_column_name16",
    "sqlite3_column_origin_name",
    "sqlite3_column_origin_name16",
    "sqlite3_column_table_name",
    "sqlite3_column_table_name16",
    "sqlite3_column_text",
    "sqlite3_column_text16",
    "sqlite3_column_type",
    "sqlite3_column_value",
    "sqlite3_commit_hook",
    "sqlite3_compileoption_get",
    "sqlite3_compileoption_used",
    "sqlite3_complete",
    "sqlite3_complete16",
    "sqlite3_config",
    "sqlite3_context_db_handle",
    "sqlite3_create_collation",
    "sqlite3_create_collation16",
    "sqlite3_create_collation_v2",
    "sqlite3_create_filename",
    "sqlite3_create_function",
    "sqlite3_create_function16",
    "sqlite3_create_function_v2",
    "sqlite3_create_module",
    "sqlite3_create_module_v2",
    "sqlite3_create_window_function",
    "sqlite3_data_count",
    "sqlite3_database_file_object",
    "sqlite3_db_cacheflush",
    "sqlite3_db_config",
    "sqlite3_db_filename",
    "sqlite3_db_handle",
    "sqlite3_db_mutex",
    "sqlite3_db_name",
    "sqlite3_db_readonly",
    "sqlite3_db_release_memory",
    "sqlite3_db_status",
    "sqlite3_db_status64",
    "sqlite3_declare_vtab",
    "sqlite3_deserialize",
    "sqlite3_drop_modules",
    "sqlite3_enable_shared_cache",
    "sqlite3_errcode",
    "sqlite3_errmsg",
    "sqlite3_errmsg16",
    "sqlite3_error_offset",
    "sqlite3_errstr",
    "sqlite3_exec",
    "sqlite3_expanded_sql",
    "sqlite3_expired",
    "sqlite3_extended_errcode",
    "sqlite3_extended_result_codes",
    "sqlite3_file_control",
    "sqlite3_filename_database",
    "sqlite3_filename_journal",
    "sqlite3_filename_wal",
    "sqlite3_finalize",
    "sqlite3_free",
    "sqlite3_free_filename",
    "sqlite3_free_table",
    "sqlite3_get_autocommit",
    "sqlite3_get_auxdata",
    "sqlite3_get_clientdata",
    "sqlite3_get_table",
    "sqlite3_global_recover",
    "sqlite3_hard_heap_limit64",
    "sqlite3_initialize",
    "sqlite3_interrupt",
    "sqlite3_is_interrupted",
    "sqlite3_keyword_check",
    "sqlite3_keyword_count",
    "sqlite3_keyword_name",
    "sqlite3_last_insert_rowid",
    "sqlite3_libversion",
    "sqlite3_libversion_number",
    "sqlite3_limit",
    "sqlite3_log",
    "sqlite3_malloc",
    "sqlite3_malloc64",
    "sqlite3_memory_alarm",
    "sqlite3_memory_highwater",
    "sqlite3_memory_used",
    "sqlite3_mprintf",
    "sqlite3_msize",
    "sqlite3_next_stmt",
    "sqlite3_open",
    "sqlite3_open16",
    "sqlite3_open_v2",
    "sqlite3_os_end",
    "sqlite3_os_init",
    "sqlite3_overload_function",
    "sqlite3_prepare",
    "sqlite3_prepare16",
    "sqlite3_prepare16_v2",
    "sqlite3_prepare16_v3",
    "sqlite3_prepare_v2",
    "sqlite3_prepare_v3",
    "sqlite3_profile",
    "sqlite3_progress_handler",
    "sqlite3_randomness",
    "sqlite3_realloc",
    "sqlite3_realloc64",
    "sqlite3_release_memory",
    "sqlite3_reset",
    "sqlite3_reset_auto_extension",
    "sqlite3_result_blob",
    "sqlite3_result_blob64",
    "sqlite3_result_double",
    "sqlite3_result_error",
    "sqlite3_result_error16",
    "sqlite3_result_error_code",
    "sqlite3_result_error_nomem",
    "sqlite3_result_error_toobig",
    "sqlite3_result_int",
    "sqlite3_result_int64",
    "sqlite3_result_null",
    "sqlite3_result_pointer",
    "sqlite3_result_subtype",
    "sqlite3_result_text",
    "sqlite3_result_text16",
    "sqlite3_result_text16be",
    "sqlite3_result_text16le",
    "sqlite3_result_text64",
    "sqlite3_result_value",
    "sqlite3_result_zeroblob",
    "sqlite3_result_zeroblob64",
    "sqlite3_rollback_hook",
    "sqlite3_rtree_geometry_callback",
    "sqlite3_rtree_query_callback",
    "sqlite3_serialize",
    "sqlite3_set_authorizer",
    "sqlite3_set_auxdata",
    "sqlite3_set_clientdata",
    "sqlite3_set_errmsg",
    "sqlite3_set_last_insert_rowid",
    "sqlite3_setlk_timeout",
    "sqlite3_shutdown",
    "sqlite3_sleep",
    "sqlite3_snprintf",
    "sqlite3_soft_heap_limit",
    "sqlite3_soft_heap_limit64",
    "sqlite3_sourceid",
    "sqlite3_sql",
    "sqlite3_status",
    "sqlite3_status64",
    "sqlite3_step",
    "sqlite3_stmt_busy",
    "sqlite3_stmt_explain",
    "sqlite3_stmt_isexplain",
    "sqlite3_stmt_readonly",
    "sqlite3_stmt_status",
    "sqlite3_str_append",
    "sqlite3_str_appendall",
    "sqlite3_str_appendchar",
    "sqlite3_str_appendf",
    "sqlite3_str_errcode",
    "sqlite3_str_finish",
    "sqlite3_str_free",
    "sqlite3_str_length",
    "sqlite3_str_new",
    "sqlite3_str_reset",
    "sqlite3_str_truncate",
    "sqlite3_str_value",
    "sqlite3_str_vappendf",
    "sqlite3_strglob",
    "sqlite3_stricmp",
    "sqlite3_strlike",
    "sqlite3_strnicmp",
    "sqlite3_system_errno",
    "sqlite3_table_column_metadata",
    "sqlite3_test_control",
    "sqlite3_thread_cleanup",
    "sqlite3_threadsafe",
    "sqlite3_total_changes",
    "sqlite3_total_changes64",
    "sqlite3_trace",
    "sqlite3_trace_v2",
    "sqlite3_transfer_bindings",
    "sqlite3_txn_state",
    "sqlite3_unlock_notify",
    "sqlite3_update_hook",
    "sqlite3_uri_boolean",
    "sqlite3_uri_int64",
    "sqlite3_uri_key",
    "sqlite3_uri_parameter",
    "sqlite3_user_data",
    "sqlite3_value_blob",
    "sqlite3_value_bytes",
    "sqlite3_value_bytes16",
    "sqlite3_value_double",
    "sqlite3_value_dup",
    "sqlite3_value_encoding",
    "sqlite3_value_free",
    "sqlite3_value_frombind",
    "sqlite3_value_int",
    "sqlite3_value_int64",
    "sqlite3_value_nochange",
    "sqlite3_value_numeric_type",
    "sqlite3_value_pointer",
    "sqlite3_value_subtype",
    "sqlite3_value_text",
    "sqlite3_value_text16",
    "sqlite3_value_text16be",
    "sqlite3_value_text16le",
    "sqlite3_value_type",
    "sqlite3_vfs_find",
    "sqlite3_vfs_register",
    "sqlite3_vfs_unregister",
    "sqlite3_vmprintf",
    "sqlite3_vsnprintf",
    "sqlite3_vtab_collation",
    "sqlite3_vtab_config",
    "sqlite3_vtab_distinct",
    "sqlite3_vtab_in",
    "sqlite3_vtab_in_first",
    "sqlite3_vtab_in_next",
    "sqlite3_vtab_nochange",
    "sqlite3_vtab_on_conflict",
    "sqlite3_vtab_rhs_value",
    "sqlite3_wal_autocheckpoint",
    "sqlite3_wal_checkpoint",
    "sqlite3_wal_checkpoint_v2",
    "sqlite3_wal_hook",
};

/// The libc calls scripts make through babashka.ffi (a job-control shell's).
const libc_names = [_][]const u8{
    "getpid",                        "getppid",                          "getpgrp",                          "setpgid",                           "getuid",                           "geteuid",                              "isatty",                    "tcgetpgrp",                     "tcsetpgrp",
    "tcgetattr",                     "tcsetattr",                        "ioctl",                            "kill",                              "signal",                           "sigemptyset",                          "sigaddset",                 "sigprocmask",                   "waitpid",
    "pipe",                          "pipe2",                            "close",                            "dup",                               "dup2",                             "read",                                 "write",                     "open",                          "chdir",
    "getcwd",                        "strerror",                         "strlen",                           "getenv",                            "setenv",                           "unsetenv",                             "malloc",                    "calloc",                        "free",
    "memcpy",                        "memmove",                          "memset",                           "posix_spawnattr_init",              "posix_spawnattr_destroy",          "posix_spawnattr_setflags",             "posix_spawnattr_setpgroup", "posix_spawnattr_setsigdefault", "posix_spawnattr_setsigmask",
    "posix_spawn_file_actions_init", "posix_spawn_file_actions_destroy", "posix_spawn_file_actions_adddup2", "posix_spawn_file_actions_addclose", "posix_spawn_file_actions_addopen", "posix_spawn_file_actions_addchdir_np", "div",                       "abs",                           "atoi",
    "strtol",                        "snprintf",                         "time",                             "usleep",                            "sleep",
};

const Sym = struct { name: []const u8, addr: *const anyopaque };

/// snabb's own: posix_spawn with glibc's closefrom and tcsetpgrp actions.
const own_syms = [_]Sym{
    .{ .name = "posix_spawn", .addr = @ptrCast(&spawn.spawn) },
    .{ .name = "posix_spawnp", .addr = @ptrCast(&spawn.spawnp) },
    .{ .name = "posix_spawn_file_actions_addclosefrom_np", .addr = @ptrCast(&spawn.addclosefrom) },
    .{ .name = "posix_spawn_file_actions_addtcsetpgrp_np", .addr = @ptrCast(&spawn.addtcsetpgrp) },
};

/// Pure-Zig aligned allocator for babashka.ffi when libc is not linked.
const FfiAllocHdr = struct {
    base: usize,
    total: usize,
};

fn ffiAlloc(n: usize, al_in: usize) ?[*]u8 {
    const al = @max(al_in, @alignOf(FfiAllocHdr));
    const total = n + al + @sizeOf(FfiAllocHdr);
    const buf = @import("raw.zig").smp.alloc(u8, total) catch return null;
    const base = @intFromPtr(buf.ptr);
    const aligned = std.mem.alignForward(usize, base + @sizeOf(FfiAllocHdr), al);
    const hdr: *FfiAllocHdr = @ptrFromInt(aligned - @sizeOf(FfiAllocHdr));
    hdr.* = .{ .base = base, .total = total };
    return @ptrFromInt(aligned);
}

fn ffiFree(addr: usize) void {
    if (addr == 0) return;
    const hdr: *const FfiAllocHdr = @ptrFromInt(addr - @sizeOf(FfiAllocHdr));
    const base: [*]u8 = @ptrFromInt(hdr.base);
    @import("raw.zig").smp.free(base[0..hdr.total]);
}

/// Pure-Zig POSIX shims for babashka.ffi when link_libc == false.
const shims = struct {
    fn retI32(rc: usize) c_int {
        return if (linux.errno(rc) != .SUCCESS) -1 else @intCast(@as(isize, @bitCast(rc)));
    }
    fn retIsize(rc: usize) isize {
        return if (linux.errno(rc) != .SUCCESS) -1 else @bitCast(rc);
    }

    fn getpid() callconv(.c) c_int {
        return linux.getpid();
    }
    fn getppid() callconv(.c) c_int {
        return @intCast(linux.syscall0(.getppid));
    }
    fn getpgrp() callconv(.c) c_int {
        return retI32(linux.syscall1(.getpgid, 0));
    }
    fn setpgid(pid: c_int, pgid: c_int) callconv(.c) c_int {
        return retI32(linux.setpgid(pid, pgid));
    }
    fn getuid() callconv(.c) c_uint {
        return linux.getuid();
    }
    fn geteuid() callconv(.c) c_uint {
        return linux.geteuid();
    }
    fn isatty(fd: c_int) callconv(.c) c_int {
        var ws: std.posix.winsize = undefined;
        return if (linux.errno(linux.ioctl(fd, linux.T.IOCGWINSZ, @intFromPtr(&ws))) == .SUCCESS) 1 else 0;
    }
    fn tcgetpgrp(fd: c_int) callconv(.c) c_int {
        var pgid: c_int = 0;
        const rc = linux.ioctl(fd, linux.T.IOCGPGRP, @intFromPtr(&pgid));
        return if (linux.errno(rc) != .SUCCESS) -1 else pgid;
    }
    fn tcsetpgrp(fd: c_int, pgrp: c_int) callconv(.c) c_int {
        var pg: i32 = pgrp;
        return retI32(linux.tcsetpgrp(fd, &pg));
    }
    fn tcgetattr(fd: c_int, tio: *linux.termios) callconv(.c) c_int {
        return retI32(linux.tcgetattr(fd, tio));
    }
    fn tcsetattr(fd: c_int, opt: c_int, tio: *const linux.termios) callconv(.c) c_int {
        const req: u32 = switch (opt) {
            0 => linux.T.CSETS,
            1 => linux.T.CSETSW,
            2 => linux.T.CSETSF,
            else => return -1,
        };
        return retI32(linux.ioctl(fd, req, @intFromPtr(tio)));
    }
    fn ioctl_(fd: c_int, req: c_ulong, arg: usize) callconv(.c) c_int {
        return retI32(linux.ioctl(fd, @truncate(req), arg));
    }
    fn kill(pid: c_int, sig: c_int) callconv(.c) c_int {
        return retI32(linux.kill(pid, @fromBackingInt(@as(u6, @intCast(sig)))));
    }
    fn signal_(sig: c_int, handler: usize) callconv(.c) usize {
        const s: linux.SIG = @fromBackingInt(@as(u6, @intCast(sig)));
        var act = linux.Sigaction{
            .handler = .{ .handler = @ptrFromInt(handler) },
            .mask = linux.sigemptyset(),
            .flags = linux.SA.RESTART,
        };
        var old: linux.Sigaction = undefined;
        if (linux.errno(linux.sigaction(s, &act, &old)) != .SUCCESS) return std.math.maxInt(usize);
        return @intFromPtr(old.handler.handler);
    }
    fn sigemptyset_(set: *[16]c_ulong) callconv(.c) c_int {
        @memset(set, 0);
        return 0;
    }
    fn sigaddset_(set: *[16]c_ulong, sig: c_int) callconv(.c) c_int {
        if (sig < 1 or sig >= linux.NSIG) return -1;
        const idx: usize = @intCast(sig - 1);
        const bits = @bitSizeOf(c_ulong);
        set[idx / bits] |= @as(c_ulong, 1) << @intCast(idx % bits);
        return 0;
    }
    fn sigprocmask_(how: c_int, set: ?*const linux.sigset_t, old: ?*linux.sigset_t) callconv(.c) c_int {
        return retI32(linux.sigprocmask(@intCast(how), set, old));
    }
    fn waitpid_(pid: c_int, status: ?*c_int, flags: c_int) callconv(.c) c_int {
        var st: i32 = 0;
        const rc = linux.waitpid(pid, &st, @bitCast(flags));
        if (linux.errno(rc) != .SUCCESS) return -1;
        if (status) |s| s.* = st;
        return @intCast(rc);
    }
    fn pipe_(fds: *[2]i32) callconv(.c) c_int {
        return retI32(linux.pipe2(fds, .{}));
    }
    fn pipe2_(fds: *[2]i32, flags: c_int) callconv(.c) c_int {
        return retI32(linux.pipe2(fds, @bitCast(@as(u32, @bitCast(flags)))));
    }
    fn close_(fd: c_int) callconv(.c) c_int {
        return retI32(linux.close(fd));
    }
    fn dup_(fd: c_int) callconv(.c) c_int {
        return retI32(linux.dup(fd));
    }
    fn dup2_(oldfd: c_int, newfd: c_int) callconv(.c) c_int {
        return retI32(linux.dup2(oldfd, newfd));
    }
    fn read_(fd: c_int, buf: [*]u8, count: usize) callconv(.c) isize {
        return retIsize(linux.read(fd, buf, count));
    }
    fn write_(fd: c_int, buf: [*]const u8, count: usize) callconv(.c) isize {
        return retIsize(linux.write(fd, buf, count));
    }
    fn open_(path: [*:0]const u8, flags: c_int, mode: c_uint) callconv(.c) c_int {
        return retI32(linux.open(path, @bitCast(@as(u32, @bitCast(flags))), mode));
    }
    fn chdir_(path: [*:0]const u8) callconv(.c) c_int {
        return retI32(linux.chdir(path));
    }
    fn getcwd_(buf: [*]u8, size: usize) callconv(.c) ?[*]u8 {
        const rc = linux.getcwd(buf, size);
        return if (linux.errno(rc) != .SUCCESS) null else buf;
    }
    fn strerror_(errnum: c_int) callconv(.c) [*:0]const u8 {
        return lib_proc.errnoString(errnum);
    }
    fn strlen_(s: [*:0]const u8) callconv(.c) usize {
        return std.mem.len(s);
    }
    fn getenv_(name: [*:0]const u8) callconv(.c) ?[*:0]const u8 {
        const v = sys.getenv(std.mem.span(name)) orelse return null;
        return v.ptr;
    }
    fn setenv_(_: [*:0]const u8, _: [*:0]const u8, _: c_int) callconv(.c) c_int {
        return -1;
    }
    fn unsetenv_(_: [*:0]const u8) callconv(.c) c_int {
        return -1;
    }
    fn malloc_(n: usize) callconv(.c) ?*anyopaque {
        return ffiAlloc(@max(1, n), 16);
    }
    fn calloc_(nmemb: usize, size: usize) callconv(.c) ?*anyopaque {
        const total = std.math.mul(usize, nmemb, size) catch return null;
        const p = ffiAlloc(@max(1, total), 16) orelse return null;
        @memset(p[0..total], 0);
        return p;
    }
    fn free_(p: ?*anyopaque) callconv(.c) void {
        if (p) |q| ffiFree(@intFromPtr(q));
    }
    fn memcpy_(dst: [*]u8, src: [*]const u8, n: usize) callconv(.c) [*]u8 {
        @memcpy(dst[0..n], src[0..n]);
        return dst;
    }
    fn memmove_(dst: [*]u8, src: [*]const u8, n: usize) callconv(.c) [*]u8 {
        @memmove(dst[0..n], src[0..n]);
        return dst;
    }
    fn memset_(dst: [*]u8, ch: c_int, n: usize) callconv(.c) [*]u8 {
        @memset(dst[0..n], @truncate(@as(c_uint, @bitCast(ch))));
        return dst;
    }
    fn abs_(x: c_int) callconv(.c) c_int {
        return if (x < 0) -%x else x;
    }
    fn atoi_(s: [*:0]const u8) callconv(.c) c_int {
        const trimmed = std.mem.trimStart(u8, std.mem.span(s), " \t\n\r\x0b\x0c");
        return std.fmt.parseInt(c_int, trimmed, 10) catch 0;
    }
    fn strtol_(s: [*:0]const u8, endptr: ?*[*:0]const u8, base_in: c_int) callconv(.c) c_long {
        const full = std.mem.span(s);
        var i: usize = 0;
        while (i < full.len and (full[i] == ' ' or full[i] == '\t' or full[i] == '\n' or full[i] == '\r')) i += 1;
        var neg = false;
        if (i < full.len and (full[i] == '-' or full[i] == '+')) {
            neg = full[i] == '-';
            i += 1;
        }
        var base: u8 = if (base_in >= 2 and base_in <= 36) @intCast(base_in) else 0;
        if (base == 0) {
            if (i + 1 < full.len and full[i] == '0' and (full[i + 1] == 'x' or full[i + 1] == 'X')) {
                base = 16;
                i += 2;
            } else if (i < full.len and full[i] == '0') {
                base = 8;
            } else base = 10;
        } else if (base == 16 and i + 1 < full.len and full[i] == '0' and (full[i + 1] == 'x' or full[i + 1] == 'X')) {
            i += 2;
        }
        var acc: i64 = 0;
        while (i < full.len) : (i += 1) {
            const d = std.fmt.charToDigit(full[i], base) catch break;
            acc = acc *% base +% d;
        }
        if (endptr) |ep| ep.* = s + i;
        return @intCast(if (neg) -%acc else acc);
    }
    fn time_(tloc: ?*i64) callconv(.c) i64 {
        const sec: i64 = @intCast(@divFloor(sys.nanoTimestamp(), std.time.ns_per_s));
        if (tloc) |p| p.* = sec;
        return sec;
    }
    fn usleep_(usec: c_uint) callconv(.c) c_int {
        var req = linux.timespec{ .sec = @intCast(usec / 1_000_000), .nsec = @intCast((usec % 1_000_000) * 1000) };
        return retI32(linux.nanosleep(&req, null));
    }
    fn sleep_(sec: c_uint) callconv(.c) c_uint {
        var req = linux.timespec{ .sec = @intCast(sec), .nsec = 0 };
        var rem: linux.timespec = .{ .sec = 0, .nsec = 0 };
        if (linux.errno(linux.nanosleep(&req, &rem)) == .INTR) return @intCast(@max(0, rem.sec));
        return 0;
    }

    const table = [_]Sym{
        .{ .name = "getpid", .addr = @ptrCast(&getpid) },
        .{ .name = "getppid", .addr = @ptrCast(&getppid) },
        .{ .name = "getpgrp", .addr = @ptrCast(&getpgrp) },
        .{ .name = "setpgid", .addr = @ptrCast(&setpgid) },
        .{ .name = "getuid", .addr = @ptrCast(&getuid) },
        .{ .name = "geteuid", .addr = @ptrCast(&geteuid) },
        .{ .name = "isatty", .addr = @ptrCast(&isatty) },
        .{ .name = "tcgetpgrp", .addr = @ptrCast(&tcgetpgrp) },
        .{ .name = "tcsetpgrp", .addr = @ptrCast(&tcsetpgrp) },
        .{ .name = "tcgetattr", .addr = @ptrCast(&tcgetattr) },
        .{ .name = "tcsetattr", .addr = @ptrCast(&tcsetattr) },
        .{ .name = "ioctl", .addr = @ptrCast(&ioctl_) },
        .{ .name = "kill", .addr = @ptrCast(&kill) },
        .{ .name = "signal", .addr = @ptrCast(&signal_) },
        .{ .name = "sigemptyset", .addr = @ptrCast(&sigemptyset_) },
        .{ .name = "sigaddset", .addr = @ptrCast(&sigaddset_) },
        .{ .name = "sigprocmask", .addr = @ptrCast(&sigprocmask_) },
        .{ .name = "waitpid", .addr = @ptrCast(&waitpid_) },
        .{ .name = "pipe", .addr = @ptrCast(&pipe_) },
        .{ .name = "pipe2", .addr = @ptrCast(&pipe2_) },
        .{ .name = "close", .addr = @ptrCast(&close_) },
        .{ .name = "dup", .addr = @ptrCast(&dup_) },
        .{ .name = "dup2", .addr = @ptrCast(&dup2_) },
        .{ .name = "read", .addr = @ptrCast(&read_) },
        .{ .name = "write", .addr = @ptrCast(&write_) },
        .{ .name = "open", .addr = @ptrCast(&open_) },
        .{ .name = "chdir", .addr = @ptrCast(&chdir_) },
        .{ .name = "getcwd", .addr = @ptrCast(&getcwd_) },
        .{ .name = "strerror", .addr = @ptrCast(&strerror_) },
        .{ .name = "strlen", .addr = @ptrCast(&strlen_) },
        .{ .name = "getenv", .addr = @ptrCast(&getenv_) },
        .{ .name = "setenv", .addr = @ptrCast(&setenv_) },
        .{ .name = "unsetenv", .addr = @ptrCast(&unsetenv_) },
        .{ .name = "malloc", .addr = @ptrCast(&malloc_) },
        .{ .name = "calloc", .addr = @ptrCast(&calloc_) },
        .{ .name = "free", .addr = @ptrCast(&free_) },
        .{ .name = "memcpy", .addr = @ptrCast(&memcpy_) },
        .{ .name = "memmove", .addr = @ptrCast(&memmove_) },
        .{ .name = "memset", .addr = @ptrCast(&memset_) },
        .{ .name = "posix_spawnattr_init", .addr = @ptrCast(&spawn.attrInit) },
        .{ .name = "posix_spawnattr_destroy", .addr = @ptrCast(&spawn.attrDestroy) },
        .{ .name = "posix_spawnattr_setflags", .addr = @ptrCast(&spawn.attrSetFlags) },
        .{ .name = "posix_spawnattr_setpgroup", .addr = @ptrCast(&spawn.attrSetPgroup) },
        .{ .name = "posix_spawnattr_setsigdefault", .addr = @ptrCast(&spawn.attrSetSigDefault) },
        .{ .name = "posix_spawnattr_setsigmask", .addr = @ptrCast(&spawn.attrSetSigMask) },
        .{ .name = "posix_spawn_file_actions_init", .addr = @ptrCast(&spawn.actionsInit) },
        .{ .name = "posix_spawn_file_actions_destroy", .addr = @ptrCast(&spawn.actionsDestroy) },
        .{ .name = "posix_spawn_file_actions_adddup2", .addr = @ptrCast(&spawn.actionsAddDup2) },
        .{ .name = "posix_spawn_file_actions_addclose", .addr = @ptrCast(&spawn.actionsAddClose) },
        .{ .name = "posix_spawn_file_actions_addopen", .addr = @ptrCast(&spawn.actionsAddOpen) },
        .{ .name = "posix_spawn_file_actions_addchdir_np", .addr = @ptrCast(&spawn.actionsAddChdir) },
        .{ .name = "abs", .addr = @ptrCast(&abs_) },
        .{ .name = "atoi", .addr = @ptrCast(&atoi_) },
        .{ .name = "strtol", .addr = @ptrCast(&strtol_) },
        .{ .name = "time", .addr = @ptrCast(&time_) },
        .{ .name = "usleep", .addr = @ptrCast(&usleep_) },
        .{ .name = "sleep", .addr = @ptrCast(&sleep_) },
    };
};

const symbols = blk: {
    @setEvalBranchQuota(100_000);
    const sql = if (build_options.sqlite) sqlite_names else [_][]const u8{};
    if (builtin.link_libc) {
        var t: [own_syms.len + sql.len + libc_names.len]Sym = undefined;
        for (own_syms, 0..) |s, i| t[i] = s;
        // Typed as a function: as *const anyopaque, a name std.c also declares
        // (close, pipe2, strerror...) bound to an unrelated rodata constant.
        for (sql ++ libc_names, own_syms.len..) |n, i| t[i] = .{ .name = n, .addr = @ptrCast(@extern(*const fn () callconv(.c) void, .{ .name = n })) };
        break :blk t;
    } else {
        var t: [own_syms.len + sql.len + shims.table.len]Sym = undefined;
        for (own_syms, 0..) |s, i| t[i] = s;
        for (sql, own_syms.len..) |n, i| t[i] = .{ .name = n, .addr = @ptrCast(@extern(*const fn () callconv(.c) void, .{ .name = n })) };
        for (shims.table, own_syms.len + sql.len..) |s, i| t[i] = s;
        break :blk t;
    }
};

/// (ffi-sym* name) -> the address of a linked-in C function, or nil.
fn sym(args: []Value) E!Value {
    try arity(args, 1, "ffi-sym*");
    const n = try strArg(args[0]);
    for (&symbols) |s| if (std.mem.eql(u8, s.name, n)) return num.makeLong(@bitCast(@intFromPtr(s.addr)));
    return .nil;
}

fn strArg(v: Value) E![]const u8 {
    if (!v.is(.string)) return err.throwf(.IllegalArgumentException, "expected a string", .{});
    return str.bytesOf(v);
}

fn addrArg(v: Value) E!usize {
    return @bitCast(try num.toLong(v));
}

// ---------------------------------------------------------------- calls

const X = [8]u64;
const D = [8]f64;

fn Fn(comptime R: type, comptime k: usize) type {
    return switch (k) {
        0 => *const fn (u64, u64, u64, u64, u64, u64, u64, u64, f64, f64, f64, f64, f64, f64, f64, f64) callconv(.c) R,
        1 => *const fn (u64, u64, u64, u64, u64, u64, u64, u64, f64, f64, f64, f64, f64, f64, f64, f64, u64) callconv(.c) R,
        2 => *const fn (u64, u64, u64, u64, u64, u64, u64, u64, f64, f64, f64, f64, f64, f64, f64, f64, u64, u64) callconv(.c) R,
        3 => *const fn (u64, u64, u64, u64, u64, u64, u64, u64, f64, f64, f64, f64, f64, f64, f64, f64, u64, u64, u64) callconv(.c) R,
        4 => *const fn (u64, u64, u64, u64, u64, u64, u64, u64, f64, f64, f64, f64, f64, f64, f64, f64, u64, u64, u64, u64) callconv(.c) R,
        else => unreachable,
    };
}

fn callK(comptime R: type, comptime k: usize, addr: usize, x: X, d: D, s: []const u64) R {
    const f: Fn(R, k) = @ptrFromInt(addr);
    return switch (k) {
        0 => f(x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7]),
        1 => f(x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7], s[0]),
        2 => f(x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7], s[0], s[1]),
        3 => f(x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7], s[0], s[1], s[2]),
        4 => f(x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7], s[0], s[1], s[2], s[3]),
        else => unreachable,
    };
}

fn callR(comptime R: type, addr: usize, x: X, d: D, s: []const u64) R {
    return switch (s.len) {
        0 => callK(R, 0, addr, x, d, s),
        1 => callK(R, 1, addr, x, d, s),
        2 => callK(R, 2, addr, x, d, s),
        3 => callK(R, 3, addr, x, d, s),
        else => callK(R, 4, addr, x, d, s),
    };
}

/// (ffi-call* addr kinds ret args) -> the raw return: a long for "i", a
/// double for "d" and "f", nil for "v". kinds has one letter per
/// argument, i (an integer or pointer, a long in args), d (a double) or f
/// (a float, a double in args).
fn call(args: []Value) E!Value {
    try arity(args, 4, "ffi-call*");
    const addr = try addrArg(args[0]);
    if (addr == 0) return err.throwf(.NullPointerException, "babashka.ffi: call through a NULL function pointer", .{});
    const kinds = try strArg(args[1]);
    const ret = try strArg(args[2]);
    if (!args[3].is(.vector) or coll.vecCount(args[3]) != kinds.len) return err.throwf(.IllegalArgumentException, "ffi-call*: one value per kind", .{});
    var x: X = @splat(0);
    var d: D = @splat(0);
    var s: [limits.ffi_stack_args_max]u64 = @splat(0);
    var nx: usize = 0;
    var nd: usize = 0;
    var ns: usize = 0;
    for (kinds, 0..) |k, i| {
        const a = coll.vecNth(args[3], @intCast(i));
        switch (k) {
            'i' => {
                const v: u64 = @bitCast(try num.toLong(a));
                if (nx < 8) {
                    x[nx] = v;
                    nx += 1;
                } else if (ns < s.len) {
                    s[ns] = v;
                    ns += 1;
                } else return err.throwf(.IllegalArgumentException, "babashka.ffi: more than {d} integer arguments", .{8 + s.len});
            },
            'd', 'f' => {
                if (nd == 8) return err.throwf(.IllegalArgumentException, "babashka.ffi: more than 8 floating-point arguments", .{});
                const f = try num.toDouble(a);
                // A float travels in the low half of its register.
                d[nd] = if (k == 'd') f else @bitCast(@as(u64, @as(u32, @bitCast(@as(f32, @floatCast(f))))));
                nd += 1;
            },
            else => return err.throwf(.IllegalArgumentException, "ffi-call*: kind {c}", .{k}),
        }
    }
    const r: u8 = if (ret.len > 0) ret[0] else 'v';
    if (addr == @intFromPtr(waitpid_addr) and r == 'i' and kinds.len == 3) return waitpidAmongFibers(x);
    // No fiber switch until C returns, callbacks included (lib_fiber.holdSlice).
    const held = fiber.holdSlice();
    defer fiber.releaseSlice(held);
    return switch (r) {
        'v' => blk: {
            callR(void, addr, x, d, s[0..ns]);
            break :blk .nil;
        },
        'i' => num.makeLong(@bitCast(callR(u64, addr, x, d, s[0..ns]))),
        'd' => num.makeDouble(callR(f64, addr, x, d, s[0..ns])),
        'f' => num.makeDouble(callR(f32, addr, x, d, s[0..ns])),
        else => err.throwf(.IllegalArgumentException, "ffi-call*: return kind {s}", .{ret}),
    };
}

/// waitpid as linked: a call to it goes through waitpidAmongFibers.
const waitpid_addr = blk: {
    for (symbols) |s| if (std.mem.eql(u8, s.name, "waitpid")) break :blk s.addr;
    unreachable;
};

/// waitpid(pid, status, flags) for a script whose other threads must go on
/// meanwhile. bb runs a Thread on an OS thread of its own, so its blocking
/// waitpid stops only that one; here every fiber shares one OS thread, and
/// a shell's wait for a pipeline starved the fiber writing a value into it
/// (`(range 5) | head -n 1` hung). Without WNOHANG, and with another fiber
/// alive, it looks with WNOHANG and parks between looks, 1 ms doubling to
/// limits.ffi_waitpid_poll_ms; alone, it blocks in C as before. A pid
/// stopping (WUNTRACED) wakes no descriptor, hence the polling.
fn waitpidAmongFibers(x: X) E!Value {
    const pid: i32 = @truncate(@as(i64, @bitCast(x[0])));
    const status: ?*c_int = @ptrFromInt(x[1]);
    const flags: c_int = @truncate(@as(i64, @bitCast(x[2])));
    const nohang: c_int = 1;
    var ms: i64 = 1;
    while (flags & nohang == 0 and fiber.others()) {
        const rc = shims.waitpid_(pid, status, flags | nohang);
        if (rc != 0) return num.makeLong(rc);
        _ = try fiber.park(0, -1, 0, ms);
        ms = @min(ms * 2, limits.ffi_waitpid_poll_ms);
    }
    const held = fiber.holdSlice();
    defer fiber.releaseSlice(held);
    return num.makeLong(shims.waitpid_(pid, status, flags));
}

// ---------------------------------------------------------------- memory

/// (ffi-malloc* n align) -> the address of n zeroed bytes.
fn malloc(args: []Value) E!Value {
    try arity(args, 2, "ffi-malloc*");
    const n: usize = @intCast(@max(1, try num.toLong(args[0])));
    const al: usize = @intCast(std.math.clamp(try num.toLong(args[1]), 8, 4096));
    if (builtin.link_libc) {
        var p: ?*anyopaque = null;
        if (std.c.posix_memalign(&p, al, n) != 0 or p == null) return err.throwf(.OutOfMemoryError, "babashka.ffi: cannot allocate {d} bytes", .{n});
        @memset(@as([*]u8, @ptrCast(p.?))[0..n], 0);
        return num.makeLong(@bitCast(@intFromPtr(p.?)));
    }
    const q = ffiAlloc(n, al) orelse return err.throwf(.OutOfMemoryError, "babashka.ffi: cannot allocate {d} bytes", .{n});
    @memset(q[0..n], 0);
    return num.makeLong(@bitCast(@intFromPtr(q)));
}

fn free(args: []Value) E!Value {
    try arity(args, 1, "ffi-free*");
    const a = try addrArg(args[0]);
    if (a != 0) {
        if (builtin.link_libc) std.c.free(@ptrFromInt(a)) else ffiFree(a);
    }
    return .nil;
}

/// Scalar codes shared with clj/ffi.clj.
const Code = enum(u8) { i8, u8, i16, u16, i32, u32, i64, f32, f64, bool };

fn codeArg(v: Value) E!Code {
    const c = try num.toLong(v);
    if (c < 0 or c > @backingInt(Code.bool)) return err.throwf(.IllegalArgumentException, "babashka.ffi: type code {d}", .{c});
    return @fromBackingInt(@intCast(@as(u8, @intCast(c))));
}

fn readAt(a: usize, c: Code) E!Value {
    return switch (c) {
        .i8 => num.makeLong(@as(*align(1) const i8, @ptrFromInt(a)).*),
        .u8 => num.makeLong(@as(*align(1) const u8, @ptrFromInt(a)).*),
        .i16 => num.makeLong(@as(*align(1) const i16, @ptrFromInt(a)).*),
        .u16 => num.makeLong(@as(*align(1) const u16, @ptrFromInt(a)).*),
        .i32 => num.makeLong(@as(*align(1) const i32, @ptrFromInt(a)).*),
        .u32 => num.makeLong(@as(*align(1) const u32, @ptrFromInt(a)).*),
        .i64 => num.makeLong(@as(*align(1) const i64, @ptrFromInt(a)).*),
        .f32 => num.makeDouble(@as(*align(1) const f32, @ptrFromInt(a)).*),
        .f64 => num.makeDouble(@as(*align(1) const f64, @ptrFromInt(a)).*),
        .bool => Value.bool_(@as(*align(1) const u8, @ptrFromInt(a)).* != 0),
    };
}

fn writeAt(a: usize, c: Code, v: Value) E!void {
    switch (c) {
        .i8, .u8, .bool => @as(*align(1) u8, @ptrFromInt(a)).* = if (c == .bool) @intFromBool(v.truthy()) else @truncate(@as(u64, @bitCast(try num.toLong(v)))),
        .i16, .u16 => @as(*align(1) u16, @ptrFromInt(a)).* = @truncate(@as(u64, @bitCast(try num.toLong(v)))),
        .i32, .u32 => @as(*align(1) u32, @ptrFromInt(a)).* = @truncate(@as(u64, @bitCast(try num.toLong(v)))),
        .i64 => @as(*align(1) i64, @ptrFromInt(a)).* = try num.toLong(v),
        .f32 => @as(*align(1) f32, @ptrFromInt(a)).* = @floatCast(try num.toDouble(v)),
        .f64 => @as(*align(1) f64, @ptrFromInt(a)).* = try num.toDouble(v),
    }
}

fn nonNull(a: usize) E!usize {
    if (a == 0) return err.throwf(.NullPointerException, "babashka.ffi: access through a NULL pointer", .{});
    return a;
}

/// (ffi-read* addr code) -> the scalar there.
fn read(args: []Value) E!Value {
    try arity(args, 2, "ffi-read*");
    return readAt(try nonNull(try addrArg(args[0])), try codeArg(args[1]));
}

/// (ffi-write* addr code v)
fn write(args: []Value) E!Value {
    try arity(args, 3, "ffi-write*");
    try writeAt(try nonNull(try addrArg(args[0])), try codeArg(args[1]), args[2]);
    return .nil;
}

/// (ffi-read-vec* addr code n) -> n scalars as a vector (a byte[] for code
/// i8, as read-array gives).
fn readVec(args: []Value) E!Value {
    try arity(args, 3, "ffi-read-vec*");
    const n: usize = @intCast(@max(0, try num.toLong(args[2])));
    if (n == 0) return if ((try codeArg(args[1])) == .i8) lib_str.byteArray(&.{}) else coll.empty_vector;
    const a = try nonNull(try addrArg(args[0]));
    const c = try codeArg(args[1]);
    if (c == .i8) return lib_str.byteArray(@as([*]const u8, @ptrFromInt(a))[0..n]);
    const w = width(c);
    var v = coll.empty_vector;
    var i: usize = 0;
    while (i < n) : (i += 1) v = try coll.vecConj(v, try readAt(a + i * w, c));
    return v;
}

/// (ffi-write-seq* addr code xs) for write-array: xs a byte[] or any
/// indexed collection of numbers.
fn writeSeq(args: []Value) E!Value {
    try arity(args, 3, "ffi-write-seq*");
    const c = try codeArg(args[1]);
    const xs = args[2];
    if (c == .i8 and (xs.is(.array) or xs.is(.string))) {
        const b = try lib_str.bytesArg(xs);
        if (b.len > 0) @memcpy(@as([*]u8, @ptrFromInt(try nonNull(try addrArg(args[0]))))[0..b.len], b);
        return .nil;
    }
    const a = try nonNull(try addrArg(args[0]));
    if (xs.is(.array)) {
        const arr = xs.as(value.Array);
        if (c == .i64 and arr.kind == 1) {
            if (arr.len > 0) @memcpy(@as([*]u8, @ptrFromInt(a))[0 .. arr.len * 8], arr.rawBytes()[0 .. arr.len * 8]);
        } else if (c == .i32 and arr.kind == 5) {
            if (arr.len > 0) @memcpy(@as([*]u8, @ptrFromInt(a))[0 .. arr.len * 4], arr.rawBytes()[0 .. arr.len * 4]);
        } else if (c == .f64 and arr.kind == 4) {
            if (arr.len > 0) @memcpy(@as([*]u8, @ptrFromInt(a))[0 .. arr.len * 8], arr.rawBytes()[0 .. arr.len * 8]);
        } else {
            const lib_arr = @import("lib_arr.zig");
            for (0..arr.len) |i| try writeAt(a + i * width(c), c, try lib_arr.getElem(arr, i));
        }
    } else if (xs.is(.vector)) {
        var i: u32 = 0;
        while (i < coll.vecCount(xs)) : (i += 1) try writeAt(a + i * width(c), c, coll.vecNth(xs, i));
    } else return err.throwf(.IllegalArgumentException, "babashka.ffi: write-array takes an array", .{});
    return .nil;
}

fn width(c: Code) usize {
    return switch (c) {
        .i8, .u8, .bool => 1,
        .i16, .u16 => 2,
        .i32, .u32, .f32 => 4,
        .i64, .f64 => 8,
    };
}

/// (ffi-cstr* s) -> a malloc'd NUL-terminated copy of s's UTF-8.
fn cstr(args: []Value) E!Value {
    try arity(args, 1, "ffi-cstr*");
    const s = try strArg(args[0]);
    const q: [*]u8 = if (builtin.link_libc) blk: {
        const p: ?[*]u8 = @ptrCast(std.c.malloc(s.len + 1));
        break :blk p orelse return err.throwf(.OutOfMemoryError, "babashka.ffi: cannot allocate a string", .{});
    } else ffiAlloc(s.len + 1, 1) orelse return err.throwf(.OutOfMemoryError, "babashka.ffi: cannot allocate a string", .{});
    @memcpy(q[0..s.len], s);
    q[s.len] = 0;
    return num.makeLong(@bitCast(@intFromPtr(q)));
}

/// (ffi-string-at* addr limit) -> the UTF-8 string up to the first NUL, nil
/// for address 0; limit < 0 reads to the NUL, else nil when no NUL comes
/// within limit bytes.
fn stringAt(args: []Value) E!Value {
    try arity(args, 2, "ffi-string-at*");
    const a = try addrArg(args[0]);
    if (a == 0) return .nil;
    const limit = try num.toLong(args[1]);
    const p: [*]const u8 = @ptrFromInt(a);
    if (limit < 0) return str.fromBytes(std.mem.span(@as([*:0]const u8, @ptrCast(p))));
    const n = std.mem.indexOfScalar(u8, p[0..@intCast(limit)], 0) orelse return .nil;
    return str.fromBytes(p[0..n]);
}

// ---------------------------------------------------------------- callbacks

/// Clojure fns behind the stubs, by slot; .nil is a free slot. In .data, so
/// the collector scans them as roots.
var cb_fns: [limits.ffi_callbacks_max]Value = @splat(.nil);
var cb_kinds: [limits.ffi_callbacks_max][8]u8 = undefined;
var cb_nargs: [limits.ffi_callbacks_max]u8 = @splat(0);
var cb_ret: [limits.ffi_callbacks_max]u8 = @splat('v');

fn upcall(i: usize, x: X, d: D) Value {
    var a: [8]Value = undefined;
    var nx: usize = 0;
    var nd: usize = 0;
    const n = cb_nargs[i];
    for (cb_kinds[i][0..n], 0..) |k, j| {
        if (k == 'i') {
            a[j] = num.makeLong(@bitCast(x[nx])) catch .nil;
            nx += 1;
        } else {
            a[j] = num.makeDouble(d[nd]) catch .nil;
            nd += 1;
        }
    }
    // An exception cannot cross C: the Clojure side catches what it can,
    // and anything left becomes a zero return.
    return eval.call(cb_fns[i], a[0..n]) catch .nil;
}

fn Stub(comptime i: usize) type {
    return struct {
        fn int(x0: u64, x1: u64, x2: u64, x3: u64, x4: u64, x5: u64, x6: u64, x7: u64, d0: f64, d1: f64, d2: f64, d3: f64, d4: f64, d5: f64, d6: f64, d7: f64) callconv(.c) u64 {
            const r = upcall(i, .{ x0, x1, x2, x3, x4, x5, x6, x7 }, .{ d0, d1, d2, d3, d4, d5, d6, d7 });
            return @bitCast(num.toLong(r) catch 0);
        }
        fn dbl(x0: u64, x1: u64, x2: u64, x3: u64, x4: u64, x5: u64, x6: u64, x7: u64, d0: f64, d1: f64, d2: f64, d3: f64, d4: f64, d5: f64, d6: f64, d7: f64) callconv(.c) f64 {
            const r = upcall(i, .{ x0, x1, x2, x3, x4, x5, x6, x7 }, .{ d0, d1, d2, d3, d4, d5, d6, d7 });
            return num.toDouble(r) catch 0;
        }
    };
}

const stubs = blk: {
    var t: [limits.ffi_callbacks_max][2]*const anyopaque = undefined;
    for (0..limits.ffi_callbacks_max) |i| t[i] = .{ @ptrCast(&Stub(i).int), @ptrCast(&Stub(i).dbl) };
    break :blk t;
};

/// (ffi-callback* f kinds ret) -> the address of a C entry point that calls
/// f with a long or double per kind (i or d) and returns f's value as ret
/// (i or v: a long, d: a double).
fn callback(args: []Value) E!Value {
    try arity(args, 3, "ffi-callback*");
    const kinds = try strArg(args[1]);
    const ret = try strArg(args[2]);
    if (kinds.len > 8) return err.throwf(.IllegalArgumentException, "babashka.ffi: a callback takes at most 8 arguments", .{});
    var ni: usize = 0;
    for (kinds) |k| switch (k) {
        'i' => ni += 1,
        'd' => {},
        else => return err.throwf(.IllegalArgumentException, "babashka.ffi: callbacks take integers, pointers and doubles", .{}),
    };
    if (ni > 8 or kinds.len - ni > 8) return err.throwf(.IllegalArgumentException, "babashka.ffi: too many callback arguments", .{});
    for (&cb_fns, 0..) |*f, i| if (f.* == .nil) {
        f.* = args[0];
        @memcpy(cb_kinds[i][0..kinds.len], kinds);
        cb_nargs[i] = @intCast(kinds.len);
        cb_ret[i] = if (ret.len > 0) ret[0] else 'v';
        const which: usize = if (cb_ret[i] == 'd') 1 else 0;
        return num.makeLong(@bitCast(@intFromPtr(stubs[i][which])));
    };
    return err.throwf(.OutOfMemoryError, "babashka.ffi: more than {d} callbacks at once (limits.ffi_callbacks_max)", .{limits.ffi_callbacks_max});
}

/// (ffi-callback-free* addr): the slot is free once its arena closes.
fn callbackFree(args: []Value) E!Value {
    try arity(args, 1, "ffi-callback-free*");
    const a = try addrArg(args[0]);
    for (stubs, 0..) |s, i| if (@intFromPtr(s[0]) == a or @intFromPtr(s[1]) == a) {
        cb_fns[i] = .nil;
    };
    return .nil;
}

pub const entries = [_]Entry{
    .{ .name = "ffi-sym*", .f = sym, .internal = true },
    .{ .name = "ffi-call*", .f = call, .internal = true },
    .{ .name = "ffi-malloc*", .f = malloc, .internal = true },
    .{ .name = "ffi-free*", .f = free, .internal = true },
    .{ .name = "ffi-read*", .f = read, .internal = true },
    .{ .name = "ffi-write*", .f = write, .internal = true },
    .{ .name = "ffi-read-vec*", .f = readVec, .internal = true },
    .{ .name = "ffi-write-seq*", .f = writeSeq, .internal = true },
    .{ .name = "ffi-cstr*", .f = cstr, .internal = true },
    .{ .name = "ffi-string-at*", .f = stringAt, .internal = true },
    .{ .name = "ffi-callback*", .f = callback, .internal = true },
    .{ .name = "ffi-callback-free*", .f = callbackFree, .internal = true },
};
