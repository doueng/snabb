//! snabb: snabb's runtime. Usage as bb's: snabb [-cp PATH] [-e EXPR | FILE] [ARGS...]
//! Start-up maps the heap, interns the core's symbols, defines the natives
//! and loads clojure.core's Clojure part (core.clj, embedded), then runs
//! the script on a thread with a stack sized for limits.call_depth_max.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const heap = @import("heap.zig");
const gc = @import("gc.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const analyze = @import("analyze.zig");
const classes = @import("classes.zig");
const builtins = @import("builtins.zig");
const printer = @import("printer.zig");
const lib_str = @import("lib_str.zig");
const memcap = @import("memcap.zig");
const Value = value.Value;

const core_src = @embedFile("core.clj");
const host_src = @embedFile("clj/host.clj");
const jdk_src = @embedFile("clj/jdk.clj");
const jline_src = @embedFile("clj/jline.clj");
const time_src = @embedFile("clj/time.clj");
const nio_src = @embedFile("clj/nio.clj");
const files_src = @embedFile("clj/files.clj");
const net_src = @embedFile("clj/net.clj");
const process_src = @embedFile("clj/process.clj");
const cli_src = @embedFile("clj/cli.clj");

/// An embedded library's source, in a section of its own: the sources are
/// read only when required, and among the hot read-only data they spread
/// what an idle process touches over more pages (bench :idle).
fn lib(comptime path: []const u8) []const u8 {
    return &struct {
        const data linksection("fbb_libs") = @embedFile(path).*;
    }.data;
}

/// A namespace's source that require finds without the classpath.
pub const Lib = struct { name: []const u8, src: []const u8 };

/// A program that embeds the runtime, such as an editor scripted in
/// Clojure: its main sets embed, then calls this
/// file's main. init runs at the end of a boot from source, so the core
/// image keeps the natives it defines and the namespaces it loads; main
/// runs on the evaluator thread instead of snabb's command line, with the
/// arguments after the program name. --dump-image still saves the image.
pub const Embed = struct {
    init: *const fn () anyerror!void,
    main: *const fn (args: []const [:0]const u8) anyerror!void,
    libs: []const Lib = &.{},
};
pub var embed: ?Embed = null;

/// The runtime's modules, for an embedder's natives.
pub const api = struct {
    pub const value = @import("value.zig");
    pub const heap = @import("heap.zig");
    pub const gc = @import("gc.zig");
    pub const err = @import("err.zig");
    pub const coll = @import("coll.zig");
    pub const ns = @import("ns.zig");
    pub const str = @import("str.zig");
    pub const rt = @import("rt.zig");
    pub const eval = @import("eval.zig");
    pub const builtins = @import("builtins.zig");
    pub const printer = @import("printer.zig");
    pub const fiber = @import("lib_fiber.zig");
    pub const lib_str = @import("lib_str.zig");
    pub const seq = @import("seq.zig");
    pub const limits = @import("limits.zig");
    pub const reader = @import("reader.zig");
    pub const analyze = @import("analyze.zig");
};

pub const embedded_libs = [_]Lib{
    .{ .name = "clojure.set", .src = lib("clj/set.clj") },
    .{ .name = "clojure.walk", .src = lib("clj/walk.clj") },
    .{ .name = "clojure.edn", .src = lib("clj/edn.clj") },
    .{ .name = "clojure.java.io", .src = lib("clj/io.clj") },
    .{ .name = "clojure.data", .src = lib("clj/data.clj") },
    .{ .name = "clojure.core.protocols", .src = lib("clj/protocols.clj") },
    .{ .name = "clojure.datafy", .src = lib("clj/datafy.clj") },
    .{ .name = "clojure.pprint", .src = lib("clj/pprint.clj") },
    .{ .name = "clojure.repl", .src = lib("clj/repl.clj") },
    .{ .name = "clojure.template", .src = lib("clj/template.clj") },
    .{ .name = "clojure.stacktrace", .src = lib("clj/stacktrace.clj") },
    .{ .name = "clojure.test", .src = lib("clj/test.clj") },
    .{ .name = "cheshire.core", .src = lib("clj/cheshire.clj") },
    .{ .name = "clojure.tools.reader", .src = lib("clj/tools_reader.clj") },
    .{ .name = "clojure.tools.reader.edn", .src = lib("clj/tools_reader_edn.clj") },
    .{ .name = "clojure.tools.reader.reader-types", .src = lib("clj/tools_reader_types.clj") },
    .{ .name = "cheshire.generate", .src = lib("clj/cheshire_generate.clj") },
    .{ .name = "clojure.main", .src = lib("clj/main.clj") },
    .{ .name = "babashka.classes", .src = lib("clj/babashka_classes.clj") },
    .{ .name = "babashka.wait", .src = lib("clj/babashka_wait.clj") },
    .{ .name = "babashka.tasks", .src = lib("clj/tasks.clj") },
    .{ .name = "babashka.ffi", .src = lib("clj/ffi.clj") },
    .{ .name = "snabb.sim", .src = lib("clj/sim.clj") },
    .{ .name = "clojure.test.check.random", .src = lib("clj/test_check_random.clj") },
    .{ .name = "clojure.test.check.rose-tree", .src = lib("clj/test_check_rose_tree.clj") },
    .{ .name = "clojure.test.check.generators", .src = lib("clj/test_check_generators.clj") },
    .{ .name = "clojure.test.check.properties", .src = lib("clj/test_check_properties.clj") },
    .{ .name = "clojure.test.check.results", .src = lib("clj/test_check_results.clj") },
    .{ .name = "clojure.test.check.impl", .src = lib("clj/test_check_impl.clj") },
    .{ .name = "clojure.test.check", .src = lib("clj/test_check.clj") },
    .{ .name = "hiccup.util", .src = lib("clj/hiccup_util.clj") },
    .{ .name = "hiccup.compiler", .src = lib("clj/hiccup_compiler.clj") },
    .{ .name = "hiccup.core", .src = lib("clj/hiccup_core.clj") },
    .{ .name = "hiccup2.core", .src = lib("clj/hiccup2_core.clj") },
    .{ .name = "sci.core", .src = lib("clj/sci_core.clj") },
    .{ .name = "clojure.data.csv", .src = lib("clj/data_csv.clj") },
    .{ .name = "clojure.data.json", .src = lib("clj/data_json.clj") },
    .{ .name = "snabb.tools-reader.impl.utils", .src = lib("clj/tr_impl_utils.clj") },
    .{ .name = "snabb.tools-reader.impl.inspect", .src = lib("clj/tr_impl_inspect.clj") },
    .{ .name = "snabb.tools-reader.impl.errors", .src = lib("clj/tr_impl_errors.clj") },
    .{ .name = "snabb.tools-reader.impl.commons", .src = lib("clj/tr_impl_commons.clj") },
    .{ .name = "snabb.tools-reader.reader-types", .src = lib("clj/tr_reader_types.clj") },
    .{ .name = "snabb.tools-reader.edn", .src = lib("clj/tr_edn.clj") },
    .{ .name = "edamame.impl.ns-parser", .src = lib("clj/edamame_ns_parser.clj") },
    .{ .name = "edamame.impl.read-fn", .src = lib("clj/edamame_read_fn.clj") },
    .{ .name = "edamame.impl.syntax-quote", .src = lib("clj/edamame_syntax_quote.clj") },
    .{ .name = "edamame.impl.parser", .src = lib("clj/edamame_parser.clj") },
    .{ .name = "edamame.core", .src = lib("clj/edamame_core.clj") },
    .{ .name = "babashka.fs", .src = lib("clj/babashka_fs.clj") },
    .{ .name = "babashka.process", .src = lib("clj/babashka_process.clj") },
    .{ .name = "clojure.java.shell", .src = lib("clj/java_shell.clj") },
    .{ .name = "babashka.classpath", .src = lib("clj/babashka_classpath.clj") },
    .{ .name = "snabb.watch", .src = lib("clj/watch.clj") },
    .{ .name = "snabb.pty", .src = lib("clj/pty.clj") },
    .{ .name = "org.httpkit.server", .src = lib("clj/httpkit_server.clj") },
    .{ .name = "babashka.nrepl.server", .src = lib("clj/nrepl_server.clj") },
    .{ .name = "org.httpkit.client", .src = lib("clj/httpkit_client.clj") },
    .{ .name = "bencode.core", .src = lib("clj/bencode_core.clj") },
    .{ .name = "babashka.http-client", .src = lib("clj/babashka_http_client.clj") },
    .{ .name = "babashka.http-client.internal", .src = lib("clj/babashka_http_client_internal.clj") },
    .{ .name = "babashka.http-client.interceptors", .src = lib("clj/babashka_http_client_interceptors.clj") },
    .{ .name = "babashka.http-client.websocket", .src = lib("clj/babashka_http_client_websocket.clj") },
    .{ .name = "babashka.http-client.internal.helpers", .src = lib("clj/babashka_http_client_helpers.clj") },
    .{ .name = "babashka.http-client.internal.multipart", .src = lib("clj/babashka_http_client_multipart.clj") },
    .{ .name = "babashka.http-client.internal.websocket", .src = lib("clj/babashka_http_client_internal_websocket.clj") },
    .{ .name = "babashka.http-client.internal.version", .src = lib("clj/babashka_http_client_version.clj") },
    .{ .name = "clojure.zip", .src = lib("clj/zip.clj") },
    .{ .name = "rewrite-clj.custom-zipper.core", .src = lib("clj/rewrite_clj_custom_zipper_core.clj") },
    .{ .name = "rewrite-clj.custom-zipper.switchable", .src = lib("clj/rewrite_clj_custom_zipper_switchable.clj") },
    .{ .name = "rewrite-clj.custom-zipper.utils", .src = lib("clj/rewrite_clj_custom_zipper_utils.clj") },
    .{ .name = "rewrite-clj.interop", .src = lib("clj/rewrite_clj_interop.clj") },
    .{ .name = "rewrite-clj.node", .src = lib("clj/rewrite_clj_node.clj") },
    .{ .name = "rewrite-clj.node.coercer", .src = lib("clj/rewrite_clj_node_coercer.clj") },
    .{ .name = "rewrite-clj.node.comment", .src = lib("clj/rewrite_clj_node_comment.clj") },
    .{ .name = "rewrite-clj.node.extras", .src = lib("clj/rewrite_clj_node_extras.clj") },
    .{ .name = "rewrite-clj.node.fn", .src = lib("clj/rewrite_clj_node_fn.clj") },
    .{ .name = "rewrite-clj.node.forms", .src = lib("clj/rewrite_clj_node_forms.clj") },
    .{ .name = "rewrite-clj.node.integer", .src = lib("clj/rewrite_clj_node_integer.clj") },
    .{ .name = "rewrite-clj.node.keyword", .src = lib("clj/rewrite_clj_node_keyword.clj") },
    .{ .name = "rewrite-clj.node.meta", .src = lib("clj/rewrite_clj_node_meta.clj") },
    .{ .name = "rewrite-clj.node.namespaced-map", .src = lib("clj/rewrite_clj_node_namespaced_map.clj") },
    .{ .name = "rewrite-clj.node.protocols", .src = lib("clj/rewrite_clj_node_protocols.clj") },
    .{ .name = "rewrite-clj.node.quote", .src = lib("clj/rewrite_clj_node_quote.clj") },
    .{ .name = "rewrite-clj.node.reader-macro", .src = lib("clj/rewrite_clj_node_reader_macro.clj") },
    .{ .name = "rewrite-clj.node.regex", .src = lib("clj/rewrite_clj_node_regex.clj") },
    .{ .name = "rewrite-clj.node.seq", .src = lib("clj/rewrite_clj_node_seq.clj") },
    .{ .name = "rewrite-clj.node.stringz", .src = lib("clj/rewrite_clj_node_stringz.clj") },
    .{ .name = "rewrite-clj.node.token", .src = lib("clj/rewrite_clj_node_token.clj") },
    .{ .name = "rewrite-clj.node.uneval", .src = lib("clj/rewrite_clj_node_uneval.clj") },
    .{ .name = "rewrite-clj.node.whitespace", .src = lib("clj/rewrite_clj_node_whitespace.clj") },
    .{ .name = "rewrite-clj.paredit", .src = lib("clj/rewrite_clj_paredit.clj") },
    .{ .name = "rewrite-clj.parser", .src = lib("clj/rewrite_clj_parser.clj") },
    .{ .name = "rewrite-clj.parser.core", .src = lib("clj/rewrite_clj_parser_core.clj") },
    .{ .name = "rewrite-clj.parser.impl", .src = lib("clj/rewrite_clj_parser_impl.clj") },
    .{ .name = "rewrite-clj.parser.keyword", .src = lib("clj/rewrite_clj_parser_keyword.clj") },
    .{ .name = "rewrite-clj.parser.namespaced-map", .src = lib("clj/rewrite_clj_parser_namespaced_map.clj") },
    .{ .name = "rewrite-clj.parser.string", .src = lib("clj/rewrite_clj_parser_string.clj") },
    .{ .name = "rewrite-clj.parser.token", .src = lib("clj/rewrite_clj_parser_token.clj") },
    .{ .name = "rewrite-clj.parser.whitespace", .src = lib("clj/rewrite_clj_parser_whitespace.clj") },
    .{ .name = "rewrite-clj.reader", .src = lib("clj/rewrite_clj_reader.clj") },
    .{ .name = "rewrite-clj.zip", .src = lib("clj/rewrite_clj_zip.clj") },
    .{ .name = "rewrite-clj.zip.base", .src = lib("clj/rewrite_clj_zip_base.clj") },
    .{ .name = "rewrite-clj.zip.context", .src = lib("clj/rewrite_clj_zip_context.clj") },
    .{ .name = "rewrite-clj.zip.editz", .src = lib("clj/rewrite_clj_zip_editz.clj") },
    .{ .name = "rewrite-clj.zip.findz", .src = lib("clj/rewrite_clj_zip_findz.clj") },
    .{ .name = "rewrite-clj.zip.insert", .src = lib("clj/rewrite_clj_zip_insert.clj") },
    .{ .name = "rewrite-clj.zip.move", .src = lib("clj/rewrite_clj_zip_move.clj") },
    .{ .name = "rewrite-clj.zip.options", .src = lib("clj/rewrite_clj_zip_options.clj") },
    .{ .name = "rewrite-clj.zip.removez", .src = lib("clj/rewrite_clj_zip_removez.clj") },
    .{ .name = "rewrite-clj.zip.seqz", .src = lib("clj/rewrite_clj_zip_seqz.clj") },
    .{ .name = "rewrite-clj.zip.subedit", .src = lib("clj/rewrite_clj_zip_subedit.clj") },
    .{ .name = "rewrite-clj.zip.walk", .src = lib("clj/rewrite_clj_zip_walk.clj") },
    .{ .name = "rewrite-clj.zip.whitespace", .src = lib("clj/rewrite_clj_zip_whitespace.clj") },
};

/// Embedded libraries loaded at boot, and so in the core image.
const preloaded = [_][]const u8{ "clojure.java.io", "babashka.fs", "babashka.process", "cheshire.core", "clojure.pprint" };

var exit_code: u8 = 0;
/// --dump-image PATH: boot from source and save the core image.
var dumping = false;
var argv: []const [:0]const u8 = &.{};

fn dynVar(n: *value.Namespace, name: []const u8, root: Value) !*value.Var {
    const v = try ns.defNative(n, name, root);
    v.dynamic = true;
    return v;
}

/// The builder's (require 'NAME), at top level so the stacks are empty
/// after; a failure is ns_image's to note.
fn requireForImage(name: []const u8) void {
    var b = str.Builder{};
    b.append("(require '") catch return;
    b.append(name) catch return;
    b.append(")") catch return;
    _ = rt.loadString(b.slice(), .nil) catch {};
}

/// The command line, for a builder that runs itself again.
pub fn commandLine() []const [:0]const u8 {
    return argv;
}

fn boot() !void {
    try memcap.initMem();
    try heap.init();
    try heap.initCode();
    try eval.init();
    if (!dumping and @import("image.zig").load()) {
        @import("ns_image.zig").load();
        return;
    }
    try ns.init();
    try coll.init();
    try classes.init();
    try err.init();
    try ns.init2();
    try analyze.init();
    try builtins.init();
    rt.ns_var = try dynVar(ns.core, "*ns*", Value.fromObj(ns.user));
    rt.print_length_var = try dynVar(ns.core, "*print-length*", .nil);
    rt.print_level_var = try dynVar(ns.core, "*print-level*", .nil);
    rt.out_var = try dynVar(ns.core, "*out*", try lib_str.makeWriter(1));
    rt.file_var = try dynVar(ns.core, "*file*", .nil);
    _ = try dynVar(ns.core, "*err*", try lib_str.makeWriter(2));
    @import("lib_io.zig").in_var = try dynVar(ns.core, "*in*", try @import("lib_io.zig").wrap(.LineNumberingPushbackReader, try @import("lib_io.zig").source(.InputStreamReader, .nil)));
    rt.print_meta_var = try dynVar(ns.core, "*print-meta*", .false);
    rt.print_readably_var = try dynVar(ns.core, "*print-readably*", .true);
    // bb's root is true, as in a REPL: pr writes #:a{:b 1}.
    rt.print_ns_maps_var = try dynVar(ns.core, "*print-namespace-maps*", .true);
    rt.flush_on_newline_var = try dynVar(ns.core, "*flush-on-newline*", .true);
    _ = try dynVar(ns.core, "*warn-on-reflection*", .false);
    _ = try dynVar(ns.core, "*unchecked-math*", .false);
    _ = try dynVar(ns.core, "*assert*", .true);
    rt.data_readers_var = try dynVar(ns.core, "*data-readers*", coll.empty_map);
    rt.default_reader_var = try dynVar(ns.core, "*default-data-reader-fn*", .nil);
    _ = try dynVar(ns.core, "*clojure-version*", try coll.mapFromKvs(&.{ try ns.kw("major"), Value.makeFix(1), try ns.kw("minor"), Value.makeFix(12), try ns.kw("incremental"), Value.makeFix(0) }, false));
    _ = try dynVar(ns.core, "*command-line-args*", .nil);
    // clojure.core loads in clojure.core.
    try eval.pushBindings(try coll.mapFromKvs(&.{ Value.fromObj(rt.ns_var), Value.fromObj(ns.core) }, false));
    rt.booting = true;
    _ = try rt.loadString(core_src, try str.fromBytes("clojure/core.clj"));
    rt.booting = false;
    _ = try rt.loadString(host_src, try str.fromBytes("snabb/host.clj"));
    _ = try rt.loadString(jdk_src, try str.fromBytes("snabb/jdk.clj"));
    _ = try rt.loadString(jline_src, try str.fromBytes("snabb/jline.clj"));
    _ = try rt.loadString(time_src, try str.fromBytes("snabb/time.clj"));
    _ = try rt.loadString(nio_src, try str.fromBytes("snabb/nio.clj"));
    _ = try rt.loadString(files_src, try str.fromBytes("snabb/files.clj"));
    _ = try rt.loadString(net_src, try str.fromBytes("snabb/net.clj"));
    _ = try rt.loadString(process_src, try str.fromBytes("snabb/process.clj"));
    _ = try rt.loadString(cli_src, try str.fromBytes("snabb/cli.clj"));
    eval.popBindings();
    // bb preloads its libraries; snabb creates their namespaces empty and
    // fills one on first use (rt.ensureLoaded). The user namespace starts
    // with bb's default aliases for the ones snabb has.
    for (embedded_libs) |l| _ = try ns.findOrCreateNs(try ns.intern(null, l.name));
    // The libraries most scripts require go into the image loaded, so a
    // require of them costs nothing at start (bench/programs/libs.clj).
    for (preloaded) |name| try rt.ensureLoaded(ns.findNs(try ns.intern(null, name)).?);
    const aliases = [_][2][]const u8{ .{ "str", "clojure.string" }, .{ "set", "clojure.set" }, .{ "edn", "clojure.edn" }, .{ "io", "clojure.java.io" }, .{ "json", "cheshire.core" }, .{ "wait", "babashka.wait" }, .{ "fs", "babashka.fs" }, .{ "shell", "clojure.java.shell" } };
    for (aliases) |a| {
        const target = ns.findNs(try ns.intern(null, a[1])) orelse continue;
        try ns.data(ns.user).aliases.put(try ns.intern(null, a[0]), Value.fromObj(target));
    }
    if (embed) |e| {
        for (e.libs) |l| _ = try ns.findOrCreateNs(try ns.intern(null, l.name));
        try e.init();
    }
}

pub fn embeddedSource(name: []const u8) ?[]const u8 {
    for (embedded_libs) |l| if (std.mem.eql(u8, l.name, name)) return l.src;
    if (embed) |e| for (e.libs) |l| if (std.mem.eql(u8, l.name, name)) return l.src;
    return null;
}

/// An uncaught exception's report on stderr, and the exit code: 1, or
/// the :babashka/exit of an ex-info's data, whose message alone is printed
/// (none when nil), as bb does.
fn reportUncaught() u8 {
    const ex = err.thrown;
    var b = str.Builder{};
    if (ex.is(.exception)) {
        const e = ex.as(value.Exception);
        if (e.data != .nil and coll.isMap(e.data)) {
            const k = ns.kw("babashka/exit") catch return 1;
            const code = coll.mapGet(e.data, k, .nil) catch .nil;
            if (code.isFix()) {
                if (e.msg != .nil) {
                    b.append(e.msg.as(value.Str).bytes()) catch return 1;
                    b.byte('\n') catch return 1;
                }
                lib_str.flushStdout();
                _ = sys.write(2, b.slice()) catch {};
                return @truncate(@as(u64, @bitCast(code.fix())));
            }
        }
    }
    b.append("----- Error --------------------------------------------------------------------\n") catch return 1;
    if (ex.is(.exception)) {
        const e = ex.as(value.Exception);
        b.append("Type:     ") catch return 1;
        b.append(e.class.name.as(value.Str).bytes()) catch return 1;
        b.append("\nMessage:  ") catch return 1;
        if (e.msg != .nil) b.append(e.msg.as(value.Str).bytes()) catch return 1;
        if (e.data != .nil and coll.isMap(e.data) and coll.mapCount(e.data) > 0) {
            b.append("\nData:     ") catch return 1;
            printer.prStr(&b, e.data, true) catch {};
        }
        if (e.trace != .nil and e.trace.is(.vector) and coll.vecCount(e.trace) > 0) {
            b.append("\n\n----- Stack trace --------------------------------------------------------------\n") catch return 1;
            const n = @min(coll.vecCount(e.trace), 16);
            const k_ns = ns.kw("ns") catch return 1;
            const k_name = ns.kw("name") catch return 1;
            const k_file = ns.kw("file") catch return 1;
            const k_line = ns.kw("line") catch return 1;
            var i: u32 = 0;
            while (i < n) : (i += 1) {
                const fr = coll.vecNth(e.trace, i);
                const fn_ns = coll.mapGet(fr, k_ns, .nil) catch .nil;
                const fn_nm = coll.mapGet(fr, k_name, .nil) catch .nil;
                const fn_fl = coll.mapGet(fr, k_file, .nil) catch .nil;
                const fn_ln = coll.mapGet(fr, k_line, Value.makeFix(0)) catch Value.makeFix(0);
                b.append(if (fn_ns.is(.string)) str.bytesOf(fn_ns) else "?") catch return 1;
                b.byte('/') catch return 1;
                b.append(if (fn_nm.is(.string)) str.bytesOf(fn_nm) else "fn") catch return 1;
                b.append(" - ") catch return 1;
                b.append(if (fn_fl.is(.string)) str.bytesOf(fn_fl) else "NO_SOURCE_PATH") catch return 1;
                if (fn_ln.isFix() and fn_ln.fix() > 0) {
                    var lbuf: [24]u8 = undefined;
                    const ls = std.fmt.bufPrint(&lbuf, ":{d}", .{fn_ln.fix()}) catch "";
                    b.append(ls) catch return 1;
                }
                b.byte('\n') catch return 1;
            }
        }
    } else {
        printer.prStr(&b, ex, true) catch {};
    }
    b.byte('\n') catch return 1;
    lib_str.flushStdout();
    _ = sys.write(2, b.slice()) catch {};
    return 1;
}

/// Set once boot has reserved and filled the heap: before that nothing of
/// the runtime may run, not even the shutdown hooks.
var booted = false;

fn run() void {
    // Frames above this one hold no values: the collector's stack ends here.
    gc.stack_hi = @frameAddress() + 16 * 8;
    // The thread's stack is the eval_stack bytes below its top, which is a
    // little above this frame: the estimate errs low, inside the guard.
    const stack_lo = @frameAddress() - memcap.sizes.eval_stack + (256 << 10);
    @import("lib_fiber.zig").init(stack_lo);
    if (runChecked()) |_| {
        // As the JVM, the script ends when its non-daemon Threads have.
        @import("lib_fiber.zig").awaitNonDaemon();
    } else |e| {
        if (e == error.Thrown) {
            exit_code = reportUncaught();
        } else if (!booted and (e == error.OutOfMemory or e == error.CapTooSmall or e == error.Overflow)) {
            memcap.reportTooSmall("reserving the heap");
            exit_code = 1;
        } else {
            std.debug.print("snabb: {s}\n", .{@errorName(e)});
            exit_code = 1;
        }
    }
    if (booted) rt.runShutdownHooks();
    lib_str.flushStdout();
}

/// bb --version: the bb version snabb follows (babashka.version).
fn version() void {
    lib_str.flushStdout();
    _ = sys.write(1, "babashka v1.13.232\n") catch {};
}

fn usage() noreturn {
    std.debug.print("usage: snabb [-cp PATH] [-e EXPR | FILE] [ARGS...]\n", .{});
    sys.exit(2);
}

/// FBB_STATS=1: heap and code use on stderr, after boot and at exit.
fn stats(when: []const u8) void {
    if (sys.getenv("FBB_STATS") == null) return;
    const ps = gc.pauses();
    std.debug.print("snabb {s}: heap {d} KB, code {d} KB, {d} collections in {d} ms (pauses p50 {d} us, p99 {d} us, max {d} us), {d} KB released, {d} mark rescans\n", .{ when, heap.used() >> 10, heap.codeUsed() >> 10, gc.collections, gc.collect_ns / std.time.ns_per_ms, ps.p50_ns / 1000, ps.p99_ns / 1000, ps.max_ns / 1000, gc.released_bytes >> 10, gc.mark_rescans });
    if (std.mem.eql(u8, when, "boot")) {
        const s = memcap.sizes;
        std.debug.print("snabb sizes: heap {d} MB, code {d} MB, eval stack {d} MB, fiber stack {d} MB; caps: address space {?d} MB, memory.max {?d} MB\n", .{ s.heap >> 20, s.code >> 20, s.eval_stack >> 20, s.fiber_stack >> 20, if (memcap.caps.as_bytes) |a| a >> 20 else null, if (memcap.caps.mem_bytes) |m| m >> 20 else null });
    }
}

var config_buf: [std.fs.max_path_bytes]u8 = undefined;
var file_buf: [std.fs.max_path_bytes]u8 = undefined;

/// PATH made absolute against the working directory, as Java's
/// File.getAbsolutePath: not resolved, so .. and links stay. PATH itself
/// when it does not fit.
fn absolute(buf: []u8, path: []const u8) []const u8 {
    if (path.len > 0 and path[0] == '/') return path;
    const cwd = @import("lib_fs.zig").userDir() orelse return path;
    return std.fmt.bufPrint(buf, "{s}/{s}", .{ cwd, path }) catch path;
}

/// Calls snabb.cli/NAME (clj/cli.clj) on args.
fn cli(name: []const u8, args: []const Value) !Value {
    const n = ns.findNs(try ns.intern(null, "snabb.cli")).?;
    const v = ns.lookup(n, try ns.intern(null, name)).?;
    return eval.call(try eval.deref(v.as(value.Var)), args);
}

fn runChecked() !void {
    _ = @import("lib_fs.zig").userDir();
    dumping = argv.len > 1 and std.mem.eql(u8, argv[1], "--dump-image");
    const nsi = @import("ns_image.zig");
    if (!dumping) nsi.init(argv);
    // A builder saves compiled regexes uncompiled, as --dump-image does.
    @import("regex.zig").tracking = dumping or nsi.building;
    try boot();
    booted = true;
    if (!dumping) {
        // Booting from source: what it allocated is permanent, like an image.
        if (heap.coll_lo == heap.heap_base) heap.seal();
        // A builder's heap is saved whole: no collection may reuse it.
        if (!nsi.building) {
            @import("lib_proc.zig").initRing();
            if (sys.getenv("FBB_ARENA") != null) heap.enterArena() else gc.enable();
        }
    }
    stats("boot");
    defer stats("exit");
    if (embed) |e| {
        if (dumping) {
            if (argv.len < 3) usage();
            return @import("image.zig").save(argv[2]);
        }
        return e.main(argv[1..]);
    }
    defer nsi.request();
    var i: usize = if (nsi.building) 2 else 1;
    var expr: ?[]const u8 = null;
    var file: ?[]const u8 = null;
    var init_file: ?[]const u8 = null;
    var config: ?[]const u8 = null;
    var main_ns: ?[]const u8 = null;
    while (i < argv.len) : (i += 1) {
        const a = argv[i];
        if ((std.mem.eql(u8, a, "-cp") or std.mem.eql(u8, a, "--classpath")) and i + 1 < argv.len) {
            i += 1;
            var it = std.mem.splitScalar(u8, argv[i], ':');
            while (it.next()) |p| {
                if (rt.classpath_len < rt.classpath.len) {
                    rt.classpath[rt.classpath_len] = p;
                    rt.classpath_len += 1;
                }
            }
        } else if (std.mem.eql(u8, a, "--config") and i + 1 < argv.len) {
            i += 1;
            config = argv[i];
        } else if ((std.mem.eql(u8, a, "-m") or std.mem.eql(u8, a, "--main")) and i + 1 < argv.len) {
            i += 1;
            main_ns = argv[i];
            i += 1;
            break;
        } else if (std.mem.eql(u8, a, "--init") and i + 1 < argv.len) {
            i += 1;
            init_file = argv[i];
        } else if (std.mem.eql(u8, a, "-e") and i + 1 < argv.len) {
            i += 1;
            expr = argv[i];
            i += 1;
            break;
        } else if (std.mem.eql(u8, a, "--dump-image") and i + 1 < argv.len) {
            return @import("image.zig").save(argv[i + 1]);
        } else if (std.mem.eql(u8, a, "-h") or std.mem.eql(u8, a, "--help")) {
            usage();
        } else if (std.mem.eql(u8, a, "--version") or std.mem.eql(u8, a, "version")) {
            return version();
        } else if (std.mem.startsWith(u8, a, "-X") or std.mem.startsWith(u8, a, "-J")) {
            // bb's native-image options (-Xmx32m): snabb's heap is its own
            // (FBB_HEAP_MB), so they are accepted and do nothing.
        } else if (std.mem.startsWith(u8, a, "-D") and a.len > 2) {
            // -Dkey=value, as bb's: a system property (-Djava.io.tmpdir=DIR).
            const kv = a[2..];
            const eq = std.mem.indexOfScalar(u8, kv, '=') orelse kv.len;
            const v = if (eq < kv.len) kv[eq + 1 ..] else "";
            _ = try cli("property!", &.{ try str.fromBytes(kv[0..eq]), try str.fromBytes(v) });
        } else if ((std.mem.eql(u8, a, "-f") or std.mem.eql(u8, a, "--file")) and i + 1 < argv.len) {
            i += 1;
            file = argv[i];
            i += 1;
            break;
        } else {
            file = a;
            i += 1;
            break;
        }
    }
    var rest = coll.empty_list;
    var k = argv.len;
    while (k > i) {
        k -= 1;
        rest = try coll.cons(try str.fromBytes(argv[k]), rest);
    }
    if (argv.len > i) {
        const v = ns.data(ns.core).mappings.get(try ns.intern(null, "*command-line-args*")).?;
        v.as(value.Var).root = try @import("seq.zig").seq(rest);
    }
    // bb.edn: --config's, or the working directory's when there is one.
    const lr = @import("lib_ref.zig");
    if (config) |c| {
        lr.config_file = absolute(&config_buf, c);
    } else if (std.Io.Dir.cwd().access(sys.io(), "bb.edn", .{})) |_| {
        lr.config_file = absolute(&config_buf, "bb.edn");
    } else |_| {}
    if (lr.config_file) |c| _ = try cli("config!", &.{try str.fromBytes(c)});
    if (nsi.building) return nsi.build(&requireForImage);
    if (init_file) |f| _ = try rt.loadFile(f);
    if (main_ns) |m| {
        _ = try cli("main!", &.{ try str.fromBytes(m), rest });
        return;
    }
    if (expr) |e| {
        const r = try rt.loadString(e, .nil);
        if (r != .nil) {
            var b = str.Builder{};
            try printer.prStr(&b, r, true);
            try b.byte('\n');
            try lib_str.writeTo(try eval.deref(rt.out_var), b.slice());
        }
        return;
    }
    if (file) |f| {
        // bb's NAME that is no file: a task, `tasks` or `run TASK`.
        const is_file = if (std.Io.Dir.cwd().statFile(sys.io(), f, .{})) |st| st.kind != .directory else |_| false;
        if (!is_file) {
            if (try cli("task!", &.{ try str.fromBytes(f), try @import("seq.zig").seq(rest) }) == .true) return;
        }
        lr.script_file = absolute(&file_buf, f);
        // *file* is the absolute path, as bb's, so the script's own
        // (= *file* (System/getProperty "babashka.file")) holds when it is
        // run by a relative path.
        _ = try rt.loadFile(lr.script_file orelse f);
        return;
    }
    usage();
}

/// Transparent huge pages only where the heap asks for them (MADV_HUGEPAGE,
/// heap.zig). This kernel's THP is "always" and one huge page is 32 MB, so
/// the evaluator thread's stack, the binary's data or PCRE2's JIT memory
/// could each take one on first touch, when the kernel has 32 MB free in
/// one piece: an idle script at 36 MB instead of 4, now and then. Linux
/// 6.18 and later; an older kernel refuses it and keeps its policy.
fn thpOnlyAdvised() void {
    const PR_SET_THP_DISABLE = 41;
    const PR_THP_DISABLE_EXCEPT_ADVISED = 1 << 1;
    _ = std.os.linux.prctl(PR_SET_THP_DISABLE, 1, PR_THP_DISABLE_EXCEPT_ADVISED, 0, 0);
}

/// No fault-around in the binary's read-only segments: a read of one page
/// would map its 64 KB neighbourhood, and which neighbours depends on how
/// the linker happened to lay constants out.
fn noFaultAround() void {
    const start = @intFromPtr(@extern([*]const u8, .{ .name = "__ehdr_start" }));
    const etext = @intFromPtr(@extern([*]const u8, .{ .name = "etext" }));
    const len = std.mem.alignForward(usize, etext - start, std.heap.pageSize());
    std.posix.madvise(@ptrFromInt(start), len, std.posix.MADV.RANDOM) catch {};
}

pub fn main(init: std.process.Init.Minimal) !void {
    sys.setEnviron(init.environ);
    thpOnlyAdvised();
    noFaultAround();
    memcap.init() catch {
        memcap.reportTooSmall("sizing the heap");
        sys.exit(1);
    };
    argv = init.args.toSlice(@import("raw.zig").page.stdAlloc()) catch {
        memcap.reportTooSmall("reading the arguments");
        sys.exit(1);
    };
    const t = std.Thread.spawn(.{ .stack_size = memcap.sizes.eval_stack }, run, .{}) catch {
        memcap.reportTooSmall("starting the evaluator's thread");
        sys.exit(1);
    };
    t.join();
    sys.exit(exit_code);
}

test {
    _ = @import("memcap.zig");
    _ = @import("raw.zig");
    _ = @import("uring.zig");
    _ = @import("lib_crypto.zig");
    _ = @import("lib_facts.zig");
    _ = @import("lib_time.zig");
    _ = @import("deflate.zig");
}
