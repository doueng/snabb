//! The hot seq library as natives: map, filter, reduce, range and the
//! lazy steps behind them, chunk-aware as Clojure's (lazy.qnt: chunks of
//! 32 realised whole). Transducer arities call Clojure helpers in core.clj.
//! Estimate: a chunked map step costs one call per element plus one
//! 32-slot allocation per chunk, about 10 ns per element over a native fn.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const eq = @import("eq.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const builtins = @import("builtins.zig");
const Value = value.Value;
const E = err.Error;
const arity = builtins.arity;
const Entry = builtins.Entry;

fn xform(name: []const u8, args: []const Value) E!Value {
    const v = ns.data(ns.core).mappings.get(try ns.intern(null, name)) orelse return err.throwf(.IllegalStateException, "missing {s}", .{name});
    return eval.call(try eval.deref(v.as(value.Var)), args);
}

// ---------------------------------------------------------------- map

fn mapStep(ls: *value.LazySeq) E!Value {
    const f = ls.a;
    const s = try seq.seq(ls.b);
    if (s == .nil) return .nil;
    if (seq.isChunked(s)) {
        const ch = (try seq.chunkFirst(s)).as(value.Chunk);
        const vals = ch.vals();
        const out: [*]Value = @ptrCast(@alignCast(try heap.bytes(vals.len * 8)));
        for (vals, 0..) |x, i| {
            out[i] = try eval.call(f, &.{x});
            @import("gc.zig").writeBarrier(@intFromPtr(out));
        }
        const more = try seq.lazy(mapStep, f, try seq.chunkRest(s), .nil);
        return seq.chunkedCons(try seq.chunkOwned(out[0..vals.len]), more);
    }
    const x = try eval.call(f, &.{try seq.first(s)});
    return coll.cons(x, try seq.lazy(mapStep, f, try seq.rest(s), .nil));
}

fn mapNStep(ls: *value.LazySeq) E!Value {
    const f = ls.a;
    const colls = ls.b.as(value.Vector);
    const n = colls.count;
    // Up to 16 colls on the native stack; more, as (apply map f rows) over
    // a table's rows, in heap buffers (the collector scans both, gc.zig).
    var small_firsts: [16]Value = undefined;
    var small_rests: [16]Value = undefined;
    const firsts: [*]Value = if (n <= 16) &small_firsts else @ptrCast(@alignCast(try heap.bytes(@as(usize, n) * 8)));
    const rests: [*]Value = if (n <= 16) &small_rests else @ptrCast(@alignCast(try heap.bytes(@as(usize, n) * 8)));
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        const s = try seq.seq(coll.vecNth(ls.b, i));
        if (s == .nil) return .nil;
        firsts[i] = try seq.first(s);
        rests[i] = try seq.rest(s);
        if (n > 16) {
            @import("gc.zig").writeBarrier(@intFromPtr(firsts));
            @import("gc.zig").writeBarrier(@intFromPtr(rests));
        }
    }
    const x = try eval.call(f, firsts[0..n]);
    return coll.cons(x, try seq.lazy(mapNStep, f, try coll.vectorFrom(rests[0..n]), .nil));
}

fn mapF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "map");
    if (args.len == 1) return xform("map-xf", args);
    if (args.len == 2) return seq.lazy(mapStep, args[0], args[1], .nil);
    return seq.lazy(mapNStep, args[0], try coll.vectorFrom(args[1..]), .nil);
}

// ---------------------------------------------------------------- filter

fn filterStep(ls: *value.LazySeq) E!Value {
    const pred = ls.a;
    const keep = ls.c == .true;
    var s = try seq.seq(ls.b);
    var guard: u64 = 0;
    while (s != .nil) : (guard += 1) {
        if (seq.isChunked(s)) {
            const ch = (try seq.chunkFirst(s)).as(value.Chunk);
            const vals = ch.vals();
            const out: [*]Value = @ptrCast(@alignCast(try heap.bytes(vals.len * 8 + 8)));
            var n: usize = 0;
            for (vals) |x| {
                if ((try eval.call(pred, &.{x})).truthy() == keep) {
                    out[n] = x;
                    @import("gc.zig").writeBarrier(@intFromPtr(out));
                    n += 1;
                }
            }
            if (n == 0) {
                // An empty chunk: keep going without nesting lazy seqs.
                s = try seq.seq(try seq.chunkRest(s));
                continue;
            }
            const more = try seq.lazy(filterStep, pred, try seq.chunkRest(s), ls.c);
            return seq.chunkedCons(try seq.chunkOwned(out[0..n]), more);
        }
        const x = try seq.first(s);
        if ((try eval.call(pred, &.{x})).truthy() == keep) {
            return coll.cons(x, try seq.lazy(filterStep, pred, try seq.rest(s), ls.c));
        }
        s = try seq.next(s);
    }
    return .nil;
}

fn filterF(args: []Value) E!Value {
    try arity(args, 1, 2, "filter");
    if (args.len == 1) return xform("filter-xf", args);
    return seq.lazy(filterStep, args[0], args[1], .true);
}

fn removeF(args: []Value) E!Value {
    try arity(args, 1, 2, "remove");
    if (args.len == 1) return xform("remove-xf", args);
    return seq.lazy(filterStep, args[0], args[1], .false);
}

// ---------------------------------------------------------------- take, drop

fn takeStep(ls: *value.LazySeq) E!Value {
    const n = ls.a.fix();
    if (n <= 0) return .nil;
    const s = try seq.seq(ls.b);
    if (s == .nil) return .nil;
    const x = try seq.first(s);
    if (n == 1) return coll.cons(x, .nil);
    return coll.cons(x, try seq.lazy(takeStep, Value.makeFix(n - 1), try seq.rest(s), .nil));
}

fn takeF(args: []Value) E!Value {
    try arity(args, 1, 2, "take");
    if (args.len == 1) return xform("take-xf", args);
    const n = try num.toLong(args[0]);
    return seq.lazy(takeStep, Value.makeFix(@max(0, @min(n, value.fix_max))), args[1], .nil);
}

fn takeWhileStep(ls: *value.LazySeq) E!Value {
    const s = try seq.seq(ls.b);
    if (s == .nil) return .nil;
    const x = try seq.first(s);
    if (!(try eval.call(ls.a, &.{x})).truthy()) return .nil;
    return coll.cons(x, try seq.lazy(takeWhileStep, ls.a, try seq.rest(s), .nil));
}

fn takeWhileF(args: []Value) E!Value {
    try arity(args, 1, 2, "take-while");
    if (args.len == 1) return xform("take-while-xf", args);
    return seq.lazy(takeWhileStep, args[0], args[1], .nil);
}

fn dropStep(ls: *value.LazySeq) E!Value {
    var n = ls.a.fix();
    var s = try seq.seq(ls.b);
    while (n > 0 and s != .nil) : (n -= 1) s = try seq.next(s);
    return s;
}

fn dropF(args: []Value) E!Value {
    try arity(args, 1, 2, "drop");
    if (args.len == 1) return xform("drop-xf", args);
    const n = try num.toLong(args[0]);
    return seq.lazy(dropStep, Value.makeFix(@max(0, @min(n, value.fix_max))), args[1], .nil);
}

fn dropWhileStep(ls: *value.LazySeq) E!Value {
    var s = try seq.seq(ls.b);
    while (s != .nil) {
        if (!(try eval.call(ls.a, &.{try seq.first(s)})).truthy()) return s;
        s = try seq.next(s);
    }
    return .nil;
}

fn dropWhileF(args: []Value) E!Value {
    try arity(args, 1, 2, "drop-while");
    if (args.len == 1) return xform("drop-while-xf", args);
    return seq.lazy(dropWhileStep, args[0], args[1], .nil);
}

// ---------------------------------------------------------------- concat, range, repeat, iterate

fn concatStep(ls: *value.LazySeq) E!Value {
    // a: current seq, b: vector of remaining colls, c: index into b
    var cur = try seq.seq(ls.a);
    var idx = ls.c.fix();
    const rest_colls = ls.b;
    const n: i64 = coll.vecCount(rest_colls);
    while (cur == .nil) {
        if (idx >= n) return .nil;
        cur = try seq.seq(coll.vecNth(rest_colls, @intCast(idx)));
        idx += 1;
    }
    if (seq.isChunked(cur)) {
        const ch = try seq.chunkFirst(cur);
        return seq.chunkedCons(ch, try seq.lazy(concatStep, try seq.chunkRest(cur), rest_colls, Value.makeFix(idx)));
    }
    return coll.cons(try seq.first(cur), try seq.lazy(concatStep, try seq.rest(cur), rest_colls, Value.makeFix(idx)));
}

fn concatF(args: []Value) E!Value {
    if (args.len == 0) return seq.lazy(concatStep, .nil, coll.empty_vector, Value.makeFix(0));
    return seq.lazy(concatStep, args[0], try coll.vectorFrom(args[1..]), Value.makeFix(0));
}

fn rangeF(args: []Value) E!Value {
    try arity(args, 0, 3, "range");
    if (args.len == 0) return seq.rangeOf(0, 1, -1);
    var start: Value = Value.makeFix(0);
    var end: Value = undefined;
    var step: Value = Value.makeFix(1);
    if (args.len == 1) end = args[0] else {
        start = args[0];
        end = args[1];
        if (args.len == 3) step = args[2];
    }
    if (num.isLong(start) and num.isLong(end) and num.isLong(step)) {
        const a = num.longOf(start);
        const b = num.longOf(end);
        const st = num.longOf(step);
        if (st == 0) {
            if (a == b) return coll.empty_list;
            return xform("range-repeat*", &.{start});
        }
        if ((st > 0 and a >= b) or (st < 0 and a <= b)) return coll.empty_list;
        const span: i128 = @as(i128, b) - a;
        const cnt: i128 = @divFloor(span + st - (if (st > 0) @as(i128, 1) else -1), st);
        return seq.rangeOf(a, st, @intCast(cnt));
    }
    return xform("range-generic*", &.{ start, end, step });
}

fn repeatStep(ls: *value.LazySeq) E!Value {
    const n = ls.b;
    if (n != .nil and n.fix() <= 0) return .nil;
    const more = try seq.lazy(repeatStep, ls.a, if (n == .nil) .nil else Value.makeFix(n.fix() - 1), .nil);
    return coll.cons(ls.a, more);
}

fn repeatF(args: []Value) E!Value {
    try arity(args, 1, 2, "repeat");
    if (args.len == 1) return seq.lazy(repeatStep, args[0], .nil, .nil);
    const n = try num.toLong(args[0]);
    return seq.lazy(repeatStep, args[1], Value.makeFix(@max(0, @min(n, value.fix_max))), .nil);
}

fn iterateStep(ls: *value.LazySeq) E!Value {
    // a: f, b: current value (already computed)
    const x = ls.b;
    const f = ls.a;
    const next_ls = try seq.lazy(iterateNext, f, x, .nil);
    return coll.cons(x, next_ls);
}

fn iterateNext(ls: *value.LazySeq) E!Value {
    const nx = try eval.call(ls.a, &.{ls.b});
    return iterateStep(@ptrCast(@alignCast((try seq.lazy(iterateStep, ls.a, nx, .nil)).obj())));
}

fn iterateF(args: []Value) E!Value {
    try arity(args, 2, 2, "iterate");
    return seq.lazy(iterateStep, args[0], args[1], .nil);
}

fn lazySeqStar(args: []Value) E!Value {
    try arity(args, 1, 1, "lazy-seq*");
    return seq.lazyFn(args[0]);
}

// ---------------------------------------------------------------- reduce

fn unreduced(v: Value) Value {
    if (v.is(.reduced) and v.obj().aux == 0) return v.as(value.Reduced).val;
    return v;
}

inline fn isReduced(v: Value) bool {
    return v.is(.reduced) and v.obj().aux == 0;
}

/// Fold f over coll from init, honouring reduced. Ranges, vectors and
/// chunked seqs are walked without building cells.
pub fn reduceFrom(f: Value, init_: Value, c: Value) E!Value {
    var acc = init_;
    if (c == .nil) return acc;
    if (c.is(.range)) {
        const r = c.as(value.Range);
        var x = r.start;
        var k: i64 = 0;
        while (r.count < 0 or k < r.count) : (k += 1) {
            acc = try eval.call(f, &.{ acc, try num.makeLong(x) });
            if (isReduced(acc)) return unreduced(acc);
            x +%= r.step;
        }
        return acc;
    }
    if (c.is(.vector)) {
        const v = c.as(value.Vector);
        var i: u32 = 0;
        while (i < v.count) : (i += 32) {
            const leaf = coll.vecLeaf(v, i);
            for (leaf) |x| {
                acc = try eval.call(f, &.{ acc, x });
                if (isReduced(acc)) return unreduced(acc);
            }
        }
        return acc;
    }
    if (coll.isMap(c)) {
        const kvs = try coll.mapKvs(c);
        var i: usize = 0;
        while (i < kvs.len) : (i += 2) {
            acc = try eval.call(f, &.{ acc, try coll.mapEntry(kvs[i], kvs[i + 1]) });
            if (isReduced(acc)) return unreduced(acc);
        }
        return acc;
    }
    var s = try seq.seq(c);
    while (s != .nil) {
        if (s.is(.chunked_cons)) {
            const ch = s.as(value.ChunkedCons).chunk.as(value.Chunk);
            for (ch.vals()) |x| {
                acc = try eval.call(f, &.{ acc, x });
                if (isReduced(acc)) return unreduced(acc);
            }
            s = try seq.seq(s.as(value.ChunkedCons).more);
            continue;
        }
        acc = try eval.call(f, &.{ acc, try seq.first(s) });
        if (isReduced(acc)) return unreduced(acc);
        s = try seq.next(s);
    }
    return acc;
}

noinline fn firstRest(c: Value) E!?[2]Value {
    const s = try seq.seq(c);
    if (s == .nil) return null;
    return .{ try seq.first(s), try seq.rest(s) };
}

fn reduceF(args: []Value) E!Value {
    try arity(args, 2, 3, "reduce");
    const f = args[0];
    // The coll's slot is a root while reduce runs: cleared, so a lazy seq's
    // realised head can be collected behind the walk, as Clojure's locals
    // clearing lets it.
    const c = args[args.len - 1];
    args[args.len - 1] = .nil;
    if (args.len == 3) return reduceFrom(f, args[1], c);
    // No seq value is live in this frame across a call, so none is left in
    // a callee-saved register that the walk below would save and keep.
    const p = (try firstRest(c)) orelse return eval.call(f, &.{});
    return reduceFrom(f, p[0], p[1]);
}

fn reduceKv(args: []Value) E!Value {
    try arity(args, 3, 3, "reduce-kv");
    const f = args[0];
    var acc = args[1];
    const c = args[2];
    if (c == .nil) return acc;
    if (c.is(.vector)) {
        const n = coll.vecCount(c);
        var i: u32 = 0;
        while (i < n) : (i += 1) {
            acc = try eval.call(f, &.{ acc, Value.makeFix(i), coll.vecNth(c, i) });
            if (isReduced(acc)) return unreduced(acc);
        }
        return acc;
    }
    var s = try seq.seq(c);
    while (s != .nil) {
        const e = try seq.first(s);
        acc = try eval.call(f, &.{ acc, coll.vecNth(e, 0), coll.vecNth(e, 1) });
        if (isReduced(acc)) return unreduced(acc);
        s = try seq.next(s);
    }
    return acc;
}

fn reducedF(args: []Value) E!Value {
    try arity(args, 1, 1, "reduced");
    const r = try heap.alloc(value.Reduced, 0);
    r.val = args[0];
    return Value.fromObj(r);
}

fn unreducedF(args: []Value) E!Value {
    try arity(args, 1, 1, "unreduced");
    return unreduced(args[0]);
}

fn ensureReduced(args: []Value) E!Value {
    try arity(args, 1, 1, "ensure-reduced");
    if (isReduced(args[0])) return args[0];
    return reducedF(args);
}

// ---------------------------------------------------------------- into, apply

fn intoF(args: []Value) E!Value {
    try arity(args, 0, 3, "into");
    if (args.len == 0) return coll.empty_vector;
    if (args.len == 1) return args[0];
    if (args.len == 3) return xform("into-xf*", args);
    var to = args[0];
    const from = args[1];
    if (to == .nil) to = coll.empty_list;
    if (to.is(.vector) and coll.vecCount(to) == 0 and !from.is(.vector)) {
        const items = try seq.toSlice(from);
        const v = try coll.vectorFrom(items);
        const m = try rt.meta(to);
        return if (m != .nil) rt.withMeta(v, m) else v;
    }
    if (to.is(.vector) or to.is(.list) or coll.isMap(to) or eq.isSet(to) or to.is(.record)) {
        var s = try seq.seq(from);
        if (s != .nil and coll.isMap(from) and coll.isMap(to)) {
            const kvs = try coll.mapKvs(from);
            var i: usize = 0;
            while (i < kvs.len) : (i += 2) to = try builtins.assoc1(to, kvs[i], kvs[i + 1]);
            return to;
        }
        while (s != .nil) {
            to = try builtins.conj1(to, try seq.first(s));
            s = try seq.next(s);
        }
        return to;
    }
    return reduceFrom(try builtins.nativeByName("conj"), to, from);
}

fn applyF(args: []Value) E!Value {
    try arity(args, 2, std.math.maxInt(usize), "apply");
    const f = args[0];
    return eval.apply(f, args[1 .. args.len - 1], args[args.len - 1]);
}

// ---------------------------------------------------------------- forcing, predicates

fn dorunF(args: []Value) E!Value {
    try arity(args, 1, 2, "dorun");
    var s = try seq.seq(args[args.len - 1]);
    if (args.len == 2) {
        var n = try num.toLong(args[0]);
        while (s != .nil and n > 0) : (n -= 1) s = try seq.next(s);
        return .nil;
    }
    while (s != .nil) s = try seq.next(s);
    return .nil;
}

fn doallF(args: []Value) E!Value {
    try arity(args, 1, 2, "doall");
    _ = try dorunF(args);
    return args[args.len - 1];
}

fn everyP(args: []Value) E!Value {
    try arity(args, 2, 2, "every?");
    var s = try seq.seq(args[1]);
    while (s != .nil) {
        if (!(try eval.call(args[0], &.{try seq.first(s)})).truthy()) return .false;
        s = try seq.next(s);
    }
    return .true;
}

/// some stops at its match (lazy.qnt: someStopsAtMatch, a rule another
/// Clojure runtime broke): it reads no element past the first truthy result.
fn someF(args: []Value) E!Value {
    try arity(args, 2, 2, "some");
    var s = try seq.seq(args[1]);
    while (s != .nil) {
        const r = try eval.call(args[0], &.{try seq.first(s)});
        if (r.truthy()) return r;
        s = try seq.next(s);
    }
    return .nil;
}

fn lastF(args: []Value) E!Value {
    try arity(args, 1, 1, "last");
    const c = args[0];
    if (c.is(.vector)) {
        const n = coll.vecCount(c);
        return if (n == 0) .nil else coll.vecNth(c, n - 1);
    }
    var s = try seq.seq(c);
    var last: Value = .nil;
    while (s != .nil) {
        last = try seq.first(s);
        s = try seq.next(s);
    }
    return last;
}

fn nthnextF(args: []Value) E!Value {
    try arity(args, 2, 2, "nthnext");
    var n = try num.toLong(args[1]);
    var s = try seq.seq(args[0]);
    while (n > 0 and s != .nil) : (n -= 1) s = try seq.next(s);
    return s;
}

fn nthrestF(args: []Value) E!Value {
    try arity(args, 2, 2, "nthrest");
    var n = try num.toLong(args[1]);
    var s = args[0];
    while (n > 0) : (n -= 1) {
        const q = try seq.seq(s);
        if (q == .nil) return s;
        s = try seq.rest(q);
    }
    return s;
}

// ---------------------------------------------------------------- sort

const SortCtx = struct { cmp: Value, keyfn: Value, failed: bool = false };
var sort_err: ?E = null;

fn sortLess(ctx: *SortCtx, a: Value, b: Value) bool {
    if (ctx.failed) return false;
    const c = eq.compareWith(ctx.cmp, a, b) catch |e| {
        ctx.failed = true;
        sort_err = e;
        return false;
    };
    return c < 0;
}

const KeyPair = struct { k: Value, v: Value };
fn sortLessKeyed(ctx: *SortCtx, a: KeyPair, b: KeyPair) bool {
    return sortLess(ctx, a.k, b.k);
}

/// A stable merge sort, as java.util.Arrays.sort on objects.
fn sortSlice(items: []Value, cmp: Value) E!void {
    var ctx = SortCtx{ .cmp = cmp, .keyfn = .nil };
    std.sort.insertion(Value, items[0..0], &ctx, sortLess);
    if (items.len > 1) std.sort.block(Value, items, &ctx, sortLess);
    if (ctx.failed) return sort_err.?;
}

fn sortF(args: []Value) E!Value {
    try arity(args, 1, 2, "sort");
    const cmp = if (args.len == 2) args[0] else .nil;
    const c = args[args.len - 1];
    const items = try seq.toSlice(c);
    if (items.len == 0) return coll.empty_list;
    const copy: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8)));
    @memcpy(copy[0..items.len], items);
    try sortSlice(copy[0..items.len], cmp);
    return seq.arrSeq(copy[0..items.len], .nil);
}

fn sortByF(args: []Value) E!Value {
    try arity(args, 2, 3, "sort-by");
    const keyfn = args[0];
    const cmp = if (args.len == 3) args[1] else .nil;
    const items = try seq.toSlice(args[args.len - 1]);
    if (items.len == 0) return coll.empty_list;
    const pairs: [*]KeyPair = @ptrCast(@alignCast(try heap.bytes(items.len * 16)));
    for (items, 0..) |x, i| {
        pairs[i] = .{ .k = try eval.call(keyfn, &.{x}), .v = x };
        @import("gc.zig").writeBarrier(@intFromPtr(pairs));
    }
    var ctx = SortCtx{ .cmp = cmp, .keyfn = keyfn };
    std.sort.block(KeyPair, pairs[0..items.len], &ctx, sortLessKeyed);
    if (ctx.failed) return sort_err.?;
    const out: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8)));
    for (0..items.len) |i| out[i] = pairs[i].v;
    return seq.arrSeq(out[0..items.len], .nil);
}

fn shuffleF(args: []Value) E!Value {
    try arity(args, 1, 1, "shuffle");
    const items = try seq.toSlice(args[0]);
    const copy: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8 + 8)));
    @memcpy(copy[0..items.len], items);
    builtins.shuffleSlice(copy[0..items.len]);
    return coll.vectorFrom(copy[0..items.len]);
}

// ---------------------------------------------------------------- chunks

fn chunkBuffer(args: []Value) E!Value {
    try arity(args, 1, 1, "chunk-buffer");
    const cap: u32 = @intCast(try num.toLong(args[0]));
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(@as(usize, @max(cap, 1)) * 8)));
    const t = try heap.alloc(value.Transient, 0);
    t.* = .{ .h = .{ .tag = .transient }, .kind = 3, .live = true, .coll = .nil, .buf = p, .len = 0, .cap = @max(cap, 1) };
    return Value.fromObj(t);
}

fn chunkAppend(args: []Value) E!Value {
    try arity(args, 2, 2, "chunk-append");
    if (!args[0].is(.transient) or args[0].as(value.Transient).kind != 3)
        return err.throwf(.ClassCastException, "cannot be cast to clojure.lang.ChunkBuffer", .{});
    const t = args[0].as(value.Transient);
    if (t.len >= t.cap) return err.throwf(.IndexOutOfBoundsException, "", .{});
    t.buf.?[t.len] = args[1];
    @import("gc.zig").writeBarrier(@intFromPtr(t.buf.?));
    t.len += 1;
    return .nil;
}

fn chunkF(args: []Value) E!Value {
    try arity(args, 1, 1, "chunk");
    if (!args[0].is(.transient) or args[0].as(value.Transient).kind != 3)
        return err.throwf(.ClassCastException, "cannot be cast to clojure.lang.ChunkBuffer", .{});
    const t = args[0].as(value.Transient);
    return seq.chunkOwned(t.buf.?[0..t.len]);
}

fn chunkCons(args: []Value) E!Value {
    try arity(args, 2, 2, "chunk-cons");
    if (args[0].as(value.Chunk).count() == 0) return args[1];
    const c = try heap.alloc(value.ChunkedCons, 0);
    c.* = .{ .h = .{ .tag = .chunked_cons }, .chunk = args[0], .more = args[1], .meta = .nil };
    return Value.fromObj(c);
}

fn chunkFirstF(args: []Value) E!Value {
    try arity(args, 1, 1, "chunk-first");
    return seq.chunkFirst(args[0]);
}

fn chunkRestF(args: []Value) E!Value {
    try arity(args, 1, 1, "chunk-rest");
    return seq.chunkRest(args[0]);
}

fn chunkNextF(args: []Value) E!Value {
    try arity(args, 1, 1, "chunk-next");
    return seq.seq(try seq.chunkRest(args[0]));
}

fn realizedP(args: []Value) E!Value {
    try arity(args, 1, 1, "realized?");
    const x = args[0];
    if (x.is(.lazy_seq)) return Value.bool_(x.as(value.LazySeq).realized);
    if (x.is(.delay)) return Value.bool_(x.as(value.Delay).done);
    return .true;
}

pub const entries = [_]Entry{
    .{ .name = "map", .f = mapF },
    .{ .name = "filter", .f = filterF },
    .{ .name = "remove", .f = removeF },
    .{ .name = "take", .f = takeF },
    .{ .name = "take-while", .f = takeWhileF },
    .{ .name = "drop", .f = dropF },
    .{ .name = "drop-while", .f = dropWhileF },
    .{ .name = "concat", .f = concatF },
    .{ .name = "range", .f = rangeF },
    .{ .name = "repeat", .f = repeatF },
    .{ .name = "iterate", .f = iterateF },
    .{ .name = "lazy-seq*", .f = lazySeqStar, .internal = true },
    .{ .name = "reduce", .f = reduceF },
    .{ .name = "reduce-kv", .f = reduceKv },
    .{ .name = "reduced", .f = reducedF },
    .{ .name = "unreduced", .f = unreducedF },
    .{ .name = "ensure-reduced", .f = ensureReduced },
    .{ .name = "into", .f = intoF },
    .{ .name = "apply", .f = applyF },
    .{ .name = "dorun", .f = dorunF },
    .{ .name = "doall", .f = doallF },
    .{ .name = "every?", .f = everyP },
    .{ .name = "some", .f = someF },
    .{ .name = "last", .f = lastF },
    .{ .name = "nthnext", .f = nthnextF },
    .{ .name = "nthrest", .f = nthrestF },
    .{ .name = "sort", .f = sortF },
    .{ .name = "sort-by", .f = sortByF },
    .{ .name = "shuffle", .f = shuffleF },
    .{ .name = "chunk-buffer", .f = chunkBuffer },
    .{ .name = "chunk-append", .f = chunkAppend },
    .{ .name = "chunk", .f = chunkF },
    .{ .name = "chunk-cons", .f = chunkCons },
    .{ .name = "chunk-first", .f = chunkFirstF },
    .{ .name = "chunk-rest", .f = chunkRestF },
    .{ .name = "chunk-next", .f = chunkNextF },
    .{ .name = "realized?", .f = realizedP },
};
