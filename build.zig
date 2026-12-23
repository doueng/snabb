const std = @import("std");

// snabb's runtime: one executable, build/snabb (bench/runtimes.edn).
// zig build -p build --release  installs it as build/snabb, in ReleaseSafe,
// which keeps assertions on; without --release it is a Debug build, 7x slower.
//
// Regex (runtime/regex_engine.zig) and deflate/inflate (runtime/lib_zip.zig)
// are pure Zig. The only optional C library is SQLite (enabled by default;
// disable with -Dsqlite_enabled=false for a completely libc-free build),
// which babashka.ffi finds in the binary (runtime/lib_ffi.zig), since a
// static snabb cannot dlopen libsqlite3; -Dsqlite=DIR names the unpacked
// sqlite-autoconf source (`guix build --source sqlite`), by default
// ~/.cache/snabb/src/sqlite-autoconf-3530400.
//
// zig build cdeps  installs lib/libsnabbc.a, SQLite compiled for the target
// and mode; -Dcdeps=FILE links such an archive instead of compiling sqlite3.c.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .safe });
    const home = b.graph.environ_map.get("HOME") orelse "/";
    const enable_sqlite = b.option(bool, "sqlite_enabled", "compile SQLite into snabb (default true)") orelse true;
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/sqlite-autoconf-3530400" });
    // -Dprofile keeps symbols and frame pointers (perf, samply); -Dtracy
    // turns on the Tracy zones (read, macroexpand, compile, gc) of virke's
    // trace module. docs/zig-perf-tooling.html in ~/guix.
    const prof = @import("virke").profileOption(b);
    const tracy = b.option(bool, "tracy", "Tracy zones (virke's trace module)") orelse false;
    const sim_mode = b.option(bool, "sim", "Build snabb-sim linked with virke.sim and snabb.sim namespace (default false)") orelse false;
    const cdeps = b.option([]const u8, "cdeps", "prebuilt libsnabbc.a (zig build cdeps) to link instead of compiling SQLite");
    // -Dgc-stress bakes FBB_GC_STRESS=1 and a 64 KB budget into the binary,
    // so a child process a test spawns (snabb.facts' reader, a script's own
    // snabb) collects at every allocation without the environment passing
    // through (test/runtime/gc_roots_props.clj).
    const gc_stress = b.option(bool, "gc-stress", "collect at every allocation, 64 KB budget (tests; default false)") orelse false;
    const link_libc = enable_sqlite;

    const build_opts = b.addOptions();
    build_opts.addOption(bool, "sqlite", enable_sqlite);
    build_opts.addOption(bool, "sim", sim_mode);
    build_opts.addOption(bool, "gc_stress", gc_stress);

    // Public pure-Zig regex engine module for embedders (Tern's search).
    const regex_engine_mod = b.addModule("regex_engine", .{
        .root_source_file = b.path("runtime/regex_engine.zig"),
        .target = target,
        .optimize = optimize,
    });

    const mod = b.createModule(.{
        .root_source_file = b.path("runtime/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = link_libc,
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
    const virke = b.dependency("virke", .{ .target = target, .optimize = optimize, .tracy = tracy, .sim = sim_mode });
    mod.addImport("sys", virke.module("sys"));
    mod.addImport("sim", virke.module("sim"));
    mod.addImport("trace", virke.module("trace"));
    mod.addImport("facts", virke.module("facts"));
    mod.addImport("regex_engine", regex_engine_mod);
    mod.addOptions("build_options", build_opts);
    if (enable_sqlite) addCDeps(b, mod, sqlite_dir, cdeps);
    const bin_name: []const u8 = if (sim_mode) "snabb-sim" else if (gc_stress) "snabb-gc-stress" else "snabb";
    const exe = b.addExecutable(.{ .name = bin_name, .root_module = mod, .linkage = .static });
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
        const out = join.addOutputFileArg(bin_name);
        const install = b.addInstallFileWithDir(out, .prefix, bin_name);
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
        .link_libc = link_libc,
        .stack_protector = false,
    });
    embed_mod.addImport("sys", virke.module("sys"));
    embed_mod.addImport("sim", virke.module("sim"));
    embed_mod.addImport("trace", virke.module("trace"));
    embed_mod.addImport("facts", virke.module("facts"));
    embed_mod.addImport("regex_engine", regex_engine_mod);
    embed_mod.addOptions("build_options", build_opts);
    if (enable_sqlite) addCDeps(b, embed_mod, sqlite_dir, cdeps);

    // SQLite alone, as an archive for -Dcdeps.
    const croot = b.addWriteFiles().add("cdeps.zig", "");
    const cmod = b.createModule(.{ .root_source_file = croot, .target = target, .optimize = optimize, .link_libc = true, .stack_protector = false });
    addCDeps(b, cmod, sqlite_dir, null);
    const clib = b.addLibrary(.{ .name = "snabbc", .root_module = cmod, .linkage = .static });
    b.step("cdeps", "install lib/libsnabbc.a: SQLite compiled, for -Dcdeps").dependOn(&b.addInstallArtifact(clib, .{}).step);

    const tests = b.addTest(.{ .root_module = mod });
    const run_tests = b.addRunArtifact(tests);
    const regex_tests = b.addTest(.{ .root_module = regex_engine_mod });
    const run_regex_tests = b.addRunArtifact(regex_tests);
    const test_step = b.step("test", "structure invariants of the runtime, and that it reaches into no other project");
    test_step.dependOn(&run_tests.step);
    test_step.dependOn(&run_regex_tests.step);
    test_step.dependOn(@import("virke").guard(b, virke, &.{"deps/virke"}));

    const daemon_mod = b.createModule(.{ .root_source_file = b.path("test/runtime/facts_daemon.zig"), .target = target, .optimize = .safe, .link_libc = true });
    daemon_mod.addImport("sys", virke.module("sys"));
    daemon_mod.addImport("facts", virke.module("facts"));
    const daemon = b.addExecutable(.{ .name = "facts-daemon", .root_module = daemon_mod, .linkage = .static });
    b.step("facts-daemon", "install facts-daemon, the store writer the facts tests talk to")
        .dependOn(&b.addInstallArtifact(daemon, .{ .dest_dir = .{ .override = .prefix } }).step);

    // The benchmarks (bench/main.zig) on the runtime as snabb ships it,
    // ReleaseSafe, with symbols and frame pointers: zig build bench, perf,
    // check-allocations and profile (virke's benchSteps). bench/baseline.json
    // is the baseline the perf gate compares with.
    const bench_mod = b.createModule(.{
        .root_source_file = b.path("runtime/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = link_libc,
        .stack_protector = false,
        .strip = false,
        .omit_frame_pointer = false,
    });
    // sim imports alloc, and so does the harness: a file belongs to one
    // module, so both get this one, in the bench's mode.
    const bench_opts: std.Build.Module.CreateOptions = .{
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = link_libc,
        .strip = false,
        .omit_frame_pointer = false,
    };
    var alloc_opts = bench_opts;
    alloc_opts.root_source_file = virke.path("src/alloc.zig");
    const bench_alloc = b.createModule(alloc_opts);
    var sim_opts = bench_opts;
    sim_opts.root_source_file = virke.path("src/sim.zig");
    const bench_sim = b.createModule(sim_opts);
    bench_sim.addImport("sys", virke.module("sys"));
    bench_sim.addImport("alloc", bench_alloc);
    bench_mod.addImport("sys", virke.module("sys"));
    bench_mod.addImport("sim", bench_sim);
    bench_mod.addImport("trace", virke.module("trace"));
    bench_mod.addImport("facts", virke.module("facts"));
    bench_mod.addImport("regex_engine", regex_engine_mod);
    bench_mod.addOptions("build_options", build_opts);
    if (enable_sqlite) addCDeps(b, bench_mod, sqlite_dir, cdeps);
    @import("virke").benchSteps(b, virke, .{
        .project = "snabb",
        .root_source_file = b.path("bench/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = link_libc,
        .imports = &.{.{ .name = "snabb", .module = bench_mod }},
        .sizes = &.{.{ .name = "snabb", .artifact = exe }},
        .alloc = bench_alloc,
    });
}

/// SQLite: its headers, and its code compiled here or, with LIB, linked from
/// a prebuilt archive.
fn addCDeps(b: *std.Build, mod: *std.Build.Module, sqlite_dir: []const u8, lib: ?[]const u8) void {
    const compile = lib == null;
    addSqlite(b, mod, sqlite_dir, compile);
    if (lib) |path| mod.addObjectFile(.{ .cwd_relative = path });
}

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
