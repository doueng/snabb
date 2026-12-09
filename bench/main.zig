//! snabb's microbenchmarks: the runtime's hot operations in process, on a
//! P-core, with counters and the heap's allocations per op (virke's bench
//! harness; docs/zig-perf-tooling.html in ~/guix). bench/workloads.edn and
//! `bb bench` stay the whole-program benchmarks (startup, peak memory).
//!
//!   zig build bench [-- --filter read --long]
//!   zig build perf                 the gate check.sh runs, vs bench/baseline.json
//!   zig build check-allocations    the cases that must not allocate
//!   zig build profile -- --filter eval/fib
//!
//! The runtime boots from source (no image) and runs this as its embedder's
//! main on the evaluator thread, as skal and Tern run.
const std = @import("std");
const snabb = @import("snabb");
const bench = @import("bench");
const api = snabb.api;
const Value = api.value.Value;

/// Turns on the heap's allocation counters (heap.count_allocs).
pub const snabb_count_allocs = true;

var process_init: std.process.Init = undefined;

pub fn main(init: std.process.Init) !void {
    process_init = init;
    snabb.embed = .{ .init = noInit, .main = run };
    return snabb.main(init.minimal);
}

fn noInit() anyerror!void {}

fn heapProbe() bench.Probe {
    return .{ .allocs = api.heap.alloc_count, .bytes = api.heap.alloc_total_bytes };
}

fn load(src: []const u8) !Value {
    return api.rt.loadString(src, .nil);
}

/// Calls a Clojure function of no arguments, or of one.
const Call = struct {
    f: Value,
    args: [1]Value = .{.nil},
    n: usize = 0,
    fn op(c: *Call) !void {
        bench.keep(try api.eval.call(c.f, c.args[0..c.n]));
    }
};

const Read = struct {
    src: []const u8,
    fn op(r: *Read) !void {
        var rd = api.reader.Reader{ .src = r.src };
        while (try rd.read()) |v| bench.keep(v);
    }
};

const Print = struct {
    v: Value,
    fn op(p: *Print) !void {
        var b = api.str.Builder{};
        try api.printer.prStr(&b, p.v, true);
        bench.keep(b.len);
    }
};

const Expand = struct {
    form: Value,
    fn op(e: *Expand) !void {
        bench.keep(try api.analyze.macroexpand1(e.form));
    }
};

const Load = struct {
    src: []const u8,
    fn op(l: *Load) !void {
        bench.keep(try load(l.src));
    }
};

const Collect = struct {
    major: bool,
    fn op(c: *Collect) void {
        if (c.major) api.gc.collectMajor() else api.gc.collect();
    }
};

/// Clojure as programs are written: defns, docstrings, maps, vectors,
/// keywords, strings, threading.
const code_chunk =
    \\(defn parse-entry
    \\  "Splits a log line into a map of its fields."
    \\  [line {:keys [sep keep?] :or {sep \space}}]
    \\  (let [[ts level & more] (clojure.string/split line #" ")
    \\        msg (clojure.string/join " " more)]
    \\    (cond-> {:ts (parse-long ts) :level (keyword level) :msg msg}
    \\      keep? (assoc :raw line)
    \\      (= level "ERROR") (update :alerts (fnil conj []) [:page "on-call" 42 3.5]))))
    \\
;

pub fn run(args: []const [:0]const u8) anyerror!void {
    _ = args;
    var h = try bench.Harness.init(process_init);
    h.probe = heapProbe;
    h.before_sample = api.gc.collectMajor;
    h.isolate = true;
    const gpa = process_init.gpa;
    try h.metric("heap/after-boot", @floatFromInt(api.heap.used()), .{ .unit = "bytes", .tolerance = 0.03 });

    // The reader: code, and string-heavy EDN (T392's SIMD candidate).
    const code = try gpa.alloc(u8, code_chunk.len * 40);
    defer gpa.free(code);
    for (0..40) |i| @memcpy(code[i * code_chunk.len ..][0..code_chunk.len], code_chunk);
    var read_code: Read = .{ .src = code };
    try h.run("read/code-16k", .{ .bytes = code.len }, &read_code, Read.op);
    var edn: std.ArrayList(u8) = .empty;
    defer edn.deinit(gpa);
    try edn.appendSlice(gpa, "[");
    for (0..64) |i| try edn.print(gpa, "{{:id {d} :title \"{s}\"}} ", .{ i, "a fairly long string of words that a note or a log line would hold, with no escapes in it at all" });
    try edn.appendSlice(gpa, "]");
    var read_edn: Read = .{ .src = edn.items };
    try h.run("read/edn-strings", .{ .bytes = edn.items.len }, &read_edn, Read.op);

    // The printer.
    var print: Print = .{ .v = try load("(def bench-data (vec (for [i (range 50)] {:id i :name (str \"item-\" i) :tags #{:a :b} :score (* i 1.5)})))") };
    print.v = try load("bench-data");
    try h.run("print/pr-str-50-maps", .{}, &print, Print.op);

    // Calls and the VM: call overhead, recursion, a loop. A call on small
    // integers allocates nothing.
    _ = try load("(defn bench-inc [x] (+ x 1))");
    _ = try load("(defn bench-fib [n] (if (< n 2) n (+ (bench-fib (- n 1)) (bench-fib (- n 2)))))");
    var call_inc: Call = .{ .f = try load("bench-inc"), .args = .{Value.makeFix(41)}, .n = 1 };
    try h.run("eval/call-inc", .{ .max_allocs = 0 }, &call_inc, Call.op);
    var fib: Call = .{ .f = try load("(fn [] (bench-fib 15))") };
    try h.run("eval/fib-15", .{ .max_allocs = 0 }, &fib, Call.op);
    var loop: Call = .{ .f = try load("(fn [] (loop [i 0 s 0] (if (< i 1000) (recur (inc i) (+ s i)) s)))") };
    try h.run("eval/loop-sum-1000", .{ .max_allocs = 0 }, &loop, Call.op);

    // The front end: macroexpansion, and read + analyze + compile + eval of a fn.
    var expand: Expand = .{ .form = try load("'(defn f [x] (when (pos? x) (-> x inc (* 2))))") };
    try h.run("macroexpand/defn", .{}, &expand, Expand.op);
    var load_fn: Load = .{ .src = "(fn [x] (if (pos? x) (* x 2) (- x)))" };
    try h.run("compile/fn-form", .{}, &load_fn, Load.op);

    // Collections and strings.
    var assoc: Call = .{ .f = try load("(fn [] (loop [m {} i 0] (if (< i 100) (recur (assoc m i i) (inc i)) m)))") };
    try h.run("coll/assoc-100", .{}, &assoc, Call.op);
    var conj: Call = .{ .f = try load("(fn [] (loop [v [] i 0] (if (< i 1000) (recur (conj v i) (inc i)) v)))") };
    try h.run("coll/conj-vec-1000", .{}, &conj, Call.op);
    _ = try load("(def bench-map (zipmap (map keyword (map str (range 64))) (range 64)))");
    var get: Call = .{ .f = try load("(fn [] (get bench-map :42))") };
    try h.run("coll/get-kw-map-64", .{ .max_allocs = 0 }, &get, Call.op);
    _ = try load("(def bench-text (apply str (repeat 400 \"the quick brown fox jumps over the lazy dog \")))");
    var index_of: Call = .{ .f = try load("(fn [] (clojure.string/index-of bench-text \"needle\"))") };
    try h.run("str/index-of-miss-17k", .{ .max_allocs = 0, .bytes = 400 * 44 }, &index_of, Call.op);
    var count: Call = .{ .f = try load("(fn [] (count bench-text))") };
    try h.run("str/count-17k", .{ .max_allocs = 0, .bytes = 400 * 44 }, &count, Call.op);

    // The collector: a pause with 20k maps live.
    _ = try load("(def bench-live (vec (for [i (range 20000)] {:i i :s (str i)})))");
    var minor: Collect = .{ .major = false };
    try h.run("gc/minor-20k-live", .{}, &minor, Collect.op);
    var major: Collect = .{ .major = true };
    try h.run("gc/major-20k-live", .{}, &major, Collect.op);

    const code_ = try h.finish();
    h.deinit();
    std.process.exit(code_);
}
