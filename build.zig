const std = @import("std");

// snabb's runtime: one executable, build/snabb (bench/runtimes.edn).
// zig build -p build --release  installs it as build/snabb, in ReleaseSafe,
// which keeps assertions on; without --release it is a Debug build, 7x slower.
//
// Regex is PCRE2 with its JIT (docs/index.html), compiled from source into
// the binary so snabb stays one static file. So is SQLite, which babashka.ffi
// finds in the binary (runtime/lib_ffi.zig), since a static snabb cannot
// dlopen libsqlite3; -Dsqlite=DIR names the unpacked sqlite-autoconf
// source (`guix build --source sqlite`), by default
// ~/.cache/snabb/src/sqlite-autoconf-3530400. -Dpcre2=DIR names the unpacked
// pcre2 source; the default is where `guix build --source pcre2` was
// unpacked for development, ~/.cache/snabb/src/pcre2-10.47. -Dzlib=DIR names
// the unpacked zlib source (`guix build --source zlib`), by default
// ~/.cache/snabb/src/zlib-1.3.1; snabb deflates and inflates with it (runtime/lib_zip.zig),
// as Java's java.util.zip does.
//
// zig build cdeps  installs lib/libsnabbc.a, those three compiled for the
// target and mode; -Dcdeps=FILE links such an archive instead of compiling
// the C sources, whose headers still come from the source directories. Guix
// builds the archive once per target (guix.scm), so a package build skips
// the minute the C takes.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .safe });
    const home = b.graph.environ_map.get("HOME") orelse "/";
    const pcre2_dir = b.option([]const u8, "pcre2", "unpacked pcre2 source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/pcre2-10.47" });
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/sqlite-autoconf-3530400" });
    const zlib_dir = b.option([]const u8, "zlib", "unpacked zlib source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/zlib-1.3.1" });
    // -Dprofile keeps symbols and frame pointers (perf, samply); -Dtracy
    // turns on the Tracy zones (read, macroexpand, compile, gc) of virke's
    // trace module. docs/zig-perf-tooling.html in ~/guix.
    const prof = @import("virke").profileOption(b);
    const tracy = b.option(bool, "tracy", "Tracy zones (virke's trace module)") orelse false;
    const cdeps = b.option([]const u8, "cdeps", "prebuilt libsnabbc.a (zig build cdeps) to link instead of compiling PCRE2, SQLite and zlib");

    const mod = b.createModule(.{
        .root_source_file = b.path("runtime/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        // The canary check costs every call of the evaluator about 5%; the
        // runtime's own bounds checks (ReleaseSafe) stay on.
        .stack_protector = false,
        // -Dstrip drops debug info before the image is appended; a strip
        // afterwards would cut the image off (guix.scm).
        .strip = if (prof) |p| p.strip else b.option(bool, "strip", "strip debug info (default false)"),
        .omit_frame_pointer = if (prof) |p| p.omit_frame_pointer else null,
    });
    // sys, the posix wrappers, is virke's (github.com/doueng/virke), shared
    // with Tern, segel and skal; build.zig.zon pins it. trace is its Tracy
    // toggle, empty without -Dtracy.
    const virke = b.dependency("virke", .{ .target = target, .optimize = optimize, .tracy = tracy });
    mod.addImport("sys", virke.module("sys"));
    mod.addImport("trace", virke.module("trace"));
    addCDeps(b, mod, pcre2_dir, sqlite_dir, zlib_dir, null, cdeps);
    const exe = b.addExecutable(.{ .name = "snabb", .root_module = mod, .linkage = .static });
    // build/snabb is the runtime with its core image appended (runtime/image.zig):
    // the raw binary boots from core.clj and saves the image, which then
    // goes on the end of a copy, padded so it starts on a 64K boundary.
    // -Dimage=false installs the raw binary.
    if (b.option(bool, "image", "append the core image (default true)") orelse true) {
        const dump = b.addRunArtifact(exe);
        dump.addArg("--dump-image");
        const img = dump.addOutputFileArg("snabb.img");
        const join = b.addSystemCommand(&.{ "sh", "-c", "cp \"$1\" \"$3\" && chmod u+w \"$3\" && truncate -s %65536 \"$3\" && cat \"$2\" >> \"$3\"", "_" });
        join.addArtifactArg(exe);
        join.addFileArg(img);
        const out = join.addOutputFileArg("snabb");
        const install = b.addInstallFileWithDir(out, .prefix, "snabb");
        b.getInstallStep().dependOn(&install.step);
    } else {
        const install = b.addInstallArtifact(exe, .{ .dest_dir = .{ .override = .prefix } });
        b.getInstallStep().dependOn(&install.step);
    }

    // The runtime as a module, for a program that embeds it (runtime/main.zig,
    // Embed): b.dependency("snabb", .{ .target, .optimize }).module("snabb").
    const embed_mod = b.addModule("snabb", .{
        .root_source_file = b.path("runtime/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
    });
    // pcre2_c, the translated pcre2.h, is public too: an embedder that
    // matches with the same PCRE2 imports it (Tern's search).
    embed_mod.addImport("sys", virke.module("sys"));
    embed_mod.addImport("trace", virke.module("trace"));
    addCDeps(b, embed_mod, pcre2_dir, sqlite_dir, zlib_dir, "pcre2_c", cdeps);

    // The C alone, as an archive for -Dcdeps.
    // An empty Zig root: Zig 0.17 compiles a library from one.
    const croot = b.addWriteFiles().add("cdeps.zig", "");
    const cmod = b.createModule(.{ .root_source_file = croot, .target = target, .optimize = optimize, .link_libc = true, .stack_protector = false });
    addCDeps(b, cmod, pcre2_dir, sqlite_dir, zlib_dir, null, null);
    const clib = b.addLibrary(.{ .name = "snabbc", .root_module = cmod, .linkage = .static });
    b.step("cdeps", "install lib/libsnabbc.a: PCRE2, SQLite and zlib compiled, for -Dcdeps").dependOn(&b.addInstallArtifact(clib, .{}).step);

    const tests = b.addTest(.{ .root_module = mod });
    const run_tests = b.addRunArtifact(tests);
    const test_step = b.step("test", "structure invariants of the runtime, and that it reaches into no other project");
    test_step.dependOn(&run_tests.step);
    test_step.dependOn(@import("virke").guard(b, virke, &.{}));

    // The benchmarks (bench/main.zig) on the runtime as snabb ships it,
    // ReleaseSafe, with symbols and frame pointers: zig build bench, perf,
    // check-allocations and profile (virke's benchSteps). bench/baseline.json
    // is the baseline the perf gate compares with.
    const bench_mod = b.createModule(.{
        .root_source_file = b.path("runtime/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = true,
        .stack_protector = false,
        .strip = false,
        .omit_frame_pointer = false,
    });
    bench_mod.addImport("sys", virke.module("sys"));
    bench_mod.addImport("trace", virke.module("trace"));
    addCDeps(b, bench_mod, pcre2_dir, sqlite_dir, zlib_dir, null, cdeps);
    @import("virke").benchSteps(b, virke, .{
        .project = "snabb",
        .root_source_file = b.path("bench/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = true,
        .imports = &.{.{ .name = "snabb", .module = bench_mod }},
        .sizes = &.{.{ .name = "snabb", .artifact = exe }},
    });
}

/// PCRE2, SQLite and zlib: their headers, and their code compiled here or,
/// with LIB, linked from a prebuilt archive.
fn addCDeps(b: *std.Build, mod: *std.Build.Module, pcre2_dir: []const u8, sqlite_dir: []const u8, zlib_dir: []const u8, pcre2_public: ?[]const u8, lib: ?[]const u8) void {
    const compile = lib == null;
    addPcre2(b, mod, pcre2_dir, pcre2_public, compile);
    addSqlite(b, mod, sqlite_dir, compile);
    addZlib(b, mod, zlib_dir, compile);
    if (lib) |path| mod.addObjectFile(.{ .cwd_relative = path });
}

const pcre2_sources = [_][]const u8{
    "pcre2_auto_possess.c",  "pcre2_chkdint.c",      "pcre2_compile.c",    "pcre2_compile_cgroup.c",
    "pcre2_compile_class.c", "pcre2_context.c",      "pcre2_extuni.c",     "pcre2_find_bracket.c",
    "pcre2_jit_compile.c",   "pcre2_match.c",        "pcre2_match_data.c", "pcre2_newline.c",
    "pcre2_ord2utf.c",       "pcre2_pattern_info.c", "pcre2_script_run.c", "pcre2_string_utils.c",
    "pcre2_study.c",         "pcre2_substring.c",    "pcre2_tables.c",     "pcre2_ucd.c",
    "pcre2_valid_utf.c",     "pcre2_xclass.c",       "pcre2_error.c",
};

/// SQLite's amalgamation, with the options Guix's libsqlite3 has that change
/// what SQL does (DQS=0, SECURE_DELETE, FTS, R-Tree, math functions), single
/// threaded (fibers share the one OS thread, and a mutex held by a parked
/// fiber would deadlock the next) and without extension loading.
fn addSqlite(b: *std.Build, mod: *std.Build.Module, dir: []const u8, compile: bool) void {
    mod.addIncludePath(.{ .cwd_relative = dir });
    const flags = [_][]const u8{
        "-DSQLITE_THREADSAFE=0",            "-DSQLITE_OMIT_LOAD_EXTENSION",
        "-DSQLITE_DEFAULT_MEMSTATUS=0",     "-DSQLITE_DQS=0",
        "-DSQLITE_SECURE_DELETE",           "-DSQLITE_ENABLE_FTS3",
        "-DSQLITE_ENABLE_FTS3_PARENTHESIS", "-DSQLITE_ENABLE_FTS4",
        "-DSQLITE_ENABLE_FTS5",             "-DSQLITE_ENABLE_RTREE",
        "-DSQLITE_ENABLE_MATH_FUNCTIONS",   "-DSQLITE_ENABLE_COLUMN_METADATA",
        "-DSQLITE_ENABLE_DBSTAT_VTAB",      "-DSQLITE_ENABLE_PERCENTILE",
        "-DSQLITE_ENABLE_UNLOCK_NOTIFY",    "-DSQLITE_TEMP_STORE=1",
        "-fno-sanitize=undefined",
    };
    if (compile) mod.addCSourceFile(.{ .file = .{ .cwd_relative = b.pathJoin(&.{ dir, "sqlite3.c" }) }, .flags = &flags });
}

/// zlib's compressor and decompressor (runtime/lib_zip.zig), as Java's.
const zlib_sources = [_][]const u8{ "adler32.c", "crc32.c", "deflate.c", "trees.c", "zutil.c", "inflate.c", "inftrees.c", "inffast.c" };

/// Zig 0.17 has no @cImport: the C headers snabb calls are translated by the
/// build (b.addTranslateC) and imported as modules, zlib_c and pcre2_c.
fn translateC(b: *std.Build, mod: *std.Build.Module, header: std.Build.LazyPath, include: []const std.Build.LazyPath, macros: []const [2][]const u8) *std.Build.Step.TranslateC {
    const tc = b.addTranslateC(.{
        .root_source_file = header,
        .target = mod.resolved_target.?,
        .optimize = mod.optimize.?,
    });
    for (include) |dir| tc.addIncludePath(dir);
    for (macros) |m| tc.defineCMacro(m[0], m[1]);
    return tc;
}

fn addZlib(b: *std.Build, mod: *std.Build.Module, dir: []const u8, compile: bool) void {
    mod.addIncludePath(.{ .cwd_relative = dir });
    const tc = translateC(b, mod, .{ .cwd_relative = b.pathJoin(&.{ dir, "zlib.h" }) }, &.{.{ .cwd_relative = dir }}, &.{});
    mod.addImport("zlib_c", tc.createModule());
    const flags = [_][]const u8{ "-DHAVE_UNISTD_H", "-fno-sanitize=undefined" };
    if (compile) mod.addCSourceFiles(.{ .root = .{ .cwd_relative = dir }, .files = &zlib_sources, .flags = &flags });
}

fn addPcre2(b: *std.Build, mod: *std.Build.Module, dir: []const u8, public_name: ?[]const u8, compile: bool) void {
    const src = b.pathJoin(&.{ dir, "src" });
    // The generic config and header, and the default character tables, as
    // the pcre2 build would generate them.
    const gen = b.addWriteFiles();
    _ = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "config.h.generic" }) }, "config.h");
    _ = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "pcre2.h.generic" }) }, "pcre2.h");
    const tables = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "pcre2_chartables.c.dist" }) }, "pcre2_chartables.c");
    mod.addIncludePath(gen.getDirectory());
    mod.addIncludePath(.{ .cwd_relative = src });
    const tc = translateC(b, mod, gen.getDirectory().path(b, "pcre2.h"), &.{gen.getDirectory()}, &.{ .{ "PCRE2_CODE_UNIT_WIDTH", "8" }, .{ "PCRE2_STATIC", "1" } });
    mod.addImport("pcre2_c", if (public_name) |name| tc.addModule(name) else tc.createModule());
    const flags = [_][]const u8{
        "-DHAVE_CONFIG_H",         "-DPCRE2_CODE_UNIT_WIDTH=8", "-DSUPPORT_UNICODE",
        "-DSUPPORT_JIT",           "-DPCRE2_STATIC",            "-DHAVE_MEMMOVE",
        "-fno-sanitize=undefined",
    };
    if (!compile) return;
    mod.addCSourceFiles(.{ .root = .{ .cwd_relative = src }, .files = &pcre2_sources, .flags = &flags });
    mod.addCSourceFile(.{ .file = tables, .flags = &flags });
}
