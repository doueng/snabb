//! Reference types (refs.qnt: atoms as compare-and-set with validators and
//! watches, delays and promises run once, futures see the bindings of
//! their creation), vars and namespaces (vars.qnt), eval and require, and
//! the java.lang statics the core needs.
const std = @import("std");
const sys = @import("sys");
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
const analyze = @import("analyze.zig");
const reader = @import("reader.zig");
const printer = @import("printer.zig");
const classes = @import("classes.zig");
const builtins = @import("builtins.zig");
const lib_str = @import("lib_str.zig");
const Value = value.Value;
const E = err.Error;
const arity = builtins.arity;
const className = builtins.className;
const Entry = builtins.Entry;

// ---------------------------------------------------------------- atoms

fn atomF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "atom");
    const a = try heap.alloc(value.Atom, 0);
    a.* = .{ .h = .{ .tag = .atom }, .val = args[0], .meta = .nil, .validator = .nil, .watches = .nil };
    var i: usize = 1;
    while (i + 1 < args.len) : (i += 2) {
        const k = args[i];
        if (k == try ns.kw("meta")) a.meta = args[i + 1];
        if (k == try ns.kw("validator")) a.validator = args[i + 1];
    }
    if (a.validator != .nil) try validate(a.validator, a.val);
    return Value.fromObj(a);
}

fn atomArg(v: Value, name: []const u8) E!*value.Atom {
    if (!v.is(.atom)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IAtom ({s})", .{ try className(v), name });
    return v.as(value.Atom);
}

fn validate(f: Value, x: Value) E!void {
    if (f == .nil) return;
    const ok = eval.call(f, &.{x}) catch |e| return e;
    if (!ok.truthy()) return err.throwf(.IllegalStateException, "Invalid reference state", .{});
}

/// Set the atom and notify each watch once (refs.qnt: watchesOnce).
fn setAtom(a: *value.Atom, old: Value, new: Value) E!void {
    try validate(a.validator, new);
    a.val = new;
    @import("gc.zig").writeBarrier(@intFromPtr(a));
    if (a.watches != .nil) {
        const kvs = try coll.mapKvs(a.watches);
        var i: usize = 0;
        while (i < kvs.len) : (i += 2) _ = try eval.call(kvs[i + 1], &.{ kvs[i], Value.fromObj(a), old, new });
    }
}

/// swap!, reset! and friends on a reify, deftype or defrecord that
/// implements clojure.lang.IAtom: its method, with the args past two
/// folded into a seq as IAtom's widest swap takes them. Null when the
/// target has no such method.
fn iatomCall(args: []Value, method: []const u8) E!?Value {
    if (!args[0].is(.record)) return null;
    const f = (try rt.objMethod(args[0], method)) orelse return null;
    if (args.len <= 4) return try rt.callObjMethod(f, args[0], args[1..]);
    const rest = try coll.listFrom(args[4..]);
    return try rt.callObjMethod(f, args[0], &.{ args[1], args[2], args[3], rest });
}

/// swap!'s old and new values. f runs again when another fiber set the
/// atom while it ran (it may switch: a wait, or a slice's end), as
/// Clojure's compare-and-set loop runs it again.
fn swapCore(args: []Value, name: []const u8) E!struct { old: Value, new: Value } {
    const a = try atomArg(args[0], name);
    var call_args: [32]Value = undefined;
    if (args.len + 1 > call_args.len) return err.throwf(.IllegalArgumentException, "too many args to swap!", .{});
    @memcpy(call_args[1 .. args.len - 1], args[2..]);
    var tries: u64 = 0;
    while (tries < std.math.maxInt(u64)) : (tries += 1) {
        const old = a.val;
        call_args[0] = old;
        const new = try eval.call(args[1], call_args[0 .. args.len - 1]);
        if (a.val != old) continue;
        try setAtom(a, old, new);
        return .{ .old = old, .new = new };
    }
    unreachable;
}

fn swapF(args: []Value) E!Value {
    try arity(args, 2, std.math.maxInt(usize), "swap!");
    if (try iatomCall(args, "swap")) |r| return r;
    return (try swapCore(args, "swap!")).new;
}

fn swapVals(args: []Value) E!Value {
    try arity(args, 2, std.math.maxInt(usize), "swap-vals!");
    if (try iatomCall(args, "swapVals")) |r| return r;
    const r = try swapCore(args, "swap-vals!");
    return coll.vectorFrom(&.{ r.old, r.new });
}

fn resetF(args: []Value) E!Value {
    try arity(args, 2, 2, "reset!");
    if (try iatomCall(args, "reset")) |r| return r;
    const a = try atomArg(args[0], "reset!");
    try setAtom(a, a.val, args[1]);
    return args[1];
}

fn resetVals(args: []Value) E!Value {
    try arity(args, 2, 2, "reset-vals!");
    if (try iatomCall(args, "resetVals")) |r| return r;
    const a = try atomArg(args[0], "reset-vals!");
    const old = a.val;
    try setAtom(a, old, args[1]);
    return coll.vectorFrom(&.{ old, args[1] });
}

fn casF(args: []Value) E!Value {
    try arity(args, 3, 3, "compare-and-set!");
    if (try iatomCall(args, "compareAndSet")) |r| return r;
    const a = try atomArg(args[0], "compare-and-set!");
    if (a.val != args[1]) {
        // Identity, as the JVM compares; small numbers are interned there.
        if (!(num.isNumber(a.val) and num.isNumber(args[1]) and try eq.equiv(a.val, args[1]) and a.val.isFix())) return .false;
    }
    try setAtom(a, a.val, args[2]);
    return .true;
}

fn addWatch(args: []Value) E!Value {
    try arity(args, 3, 3, "add-watch");
    const a = try atomArg(args[0], "add-watch");
    a.watches = try coll.mapAssoc(if (a.watches == .nil) coll.empty_map else a.watches, args[1], args[2]);
    @import("gc.zig").writeBarrier(@intFromPtr(a));
    return args[0];
}

/// (ref-watches* a): the atom's watches, a map.
fn refWatches(args: []Value) E!Value {
    try arity(args, 1, 1, "ref-watches*");
    const a = try atomArg(args[0], "getWatches");
    return if (a.watches == .nil) coll.empty_map else a.watches;
}

fn removeWatch(args: []Value) E!Value {
    try arity(args, 2, 2, "remove-watch");
    const a = try atomArg(args[0], "remove-watch");
    if (a.watches != .nil) {
        a.watches = try coll.mapDissoc(a.watches, args[1]);
        @import("gc.zig").writeBarrier(@intFromPtr(a));
    }
    return args[0];
}

fn setValidator(args: []Value) E!Value {
    try arity(args, 2, 2, "set-validator!");
    const a = try atomArg(args[0], "set-validator!");
    if (args[1] != .nil) try validate(args[1], a.val);
    a.validator = args[1];
    @import("gc.zig").writeBarrier(@intFromPtr(a));
    return .nil;
}

fn getValidator(args: []Value) E!Value {
    try arity(args, 1, 1, "get-validator");
    return (try atomArg(args[0], "get-validator")).validator;
}

fn volatileF(args: []Value) E!Value {
    try arity(args, 1, 1, "volatile!");
    const v = try heap.alloc(value.Volatile, 0);
    v.val = args[0];
    return Value.fromObj(v);
}

fn vresetF(args: []Value) E!Value {
    try arity(args, 2, 2, "vreset!");
    if (!args[0].is(.volatile_)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Volatile", .{try className(args[0])});
    const vol = args[0].as(value.Volatile);
    vol.val = args[1];
    @import("gc.zig").writeBarrier(@intFromPtr(vol));
    return args[1];
}

fn volatileP(args: []Value) E!Value {
    try arity(args, 1, 1, "volatile?");
    return Value.bool_(args[0].is(.volatile_));
}

// ---------------------------------------------------------------- delays, futures, promises

fn newDelay(kind: u8, f: Value) E!*value.Delay {
    const d = try heap.alloc(value.Delay, 0);
    d.* = .{ .h = .{ .tag = .delay }, .fn_ = f, .val = .nil, .err = .nil, .kind = kind, .done = false };
    return d;
}

fn delayStar(args: []Value) E!Value {
    try arity(args, 1, 1, "delay*");
    return Value.fromObj(try newDelay(0, args[0]));
}

/// Run a delay's body once; a body that throws throws again on each force.
/// While another fiber runs it (its fn taken, not done), this one waits.
pub fn forceDelay(d: *value.Delay) E!Value {
    const fiber = @import("lib_fiber.zig");
    var rounds: u64 = 0;
    while (!d.done and d.fn_ == .nil and rounds < std.math.maxInt(u64)) : (rounds += 1) {
        _ = try fiber.park(@intFromPtr(d), -1, 0, -1);
    }
    if (d.done) {
        if (d.err != .nil) return err.throwValue(d.err);
        return d.val;
    }
    const f = d.fn_;
    d.fn_ = .nil;
    defer _ = fiber.unpark(@intFromPtr(d));
    const r = eval.call(f, &.{}) catch |e| {
        // A future cancelled meanwhile keeps its cancel.
        if (d.done) return e;
        d.err = err.thrown;
        @import("gc.zig").writeBarrier(@intFromPtr(d));
        d.done = true;
        return e;
    };
    if (d.done) return r;
    d.val = r;
    @import("gc.zig").writeBarrier(@intFromPtr(d));
    d.done = true;
    return r;
}

/// A future runs in a daemon fiber of its own, with the bindings of its
/// creation (refs.qnt: futureSeesCreationBindings).
fn futureCall(args: []Value) E!Value {
    try arity(args, 1, 1, "future-call");
    const d = try newDelay(1, args[0]);
    // aux 1: its own fiber runs it, so a deref waits for that.
    d.h.aux = 1;
    _ = try @import("lib_fiber.zig").spawn(.delay, Value.fromObj(d), true, true);
    return Value.fromObj(d);
}

/// aux 3: a future cancelled before it ended; its err the
/// CancellationException a deref throws.
const cancelled_aux = 3;

/// (future-cancel* f) -> true when future f had not ended: it is done,
/// cancelled, and the fiber running it interrupted, as bb's
/// future-cancel interrupts its thread.
fn futureCancel(args: []Value) E!Value {
    try arity(args, 1, 1, "future-cancel*");
    if (!args[0].is(.delay)) return .false;
    const d = args[0].as(value.Delay);
    if (d.kind != 1 or d.done) return .false;
    const fiber = @import("lib_fiber.zig");
    const runner = fiber.fiberOfDelay(d);
    d.err = try err.make(.CancellationException, .nil, .nil, .nil);
    @import("gc.zig").writeBarrier(@intFromPtr(d));
    d.done = true;
    d.h.aux = cancelled_aux;
    _ = fiber.unpark(@intFromPtr(d));
    if (runner) |i| fiber.interrupt(i);
    return .true;
}

/// (future-cancelled?* f) -> whether future-cancel* cancelled f.
fn futureCancelled(args: []Value) E!Value {
    try arity(args, 1, 1, "future-cancelled?*");
    return Value.bool_(args[0].is(.delay) and args[0].as(value.Delay).kind == 1 and args[0].as(value.Delay).h.aux == cancelled_aux);
}

/// (pending-future* f): a future whose body runs when it is first
/// dereferenced, for work a pool thread would do while the script goes on,
/// such as collecting a child's output (clj/process.clj).
fn pendingFuture(args: []Value) E!Value {
    try arity(args, 1, 1, "pending-future*");
    return Value.fromObj(try newDelay(1, args[0]));
}

fn promiseF(args: []Value) E!Value {
    try arity(args, 0, 0, "promise");
    return Value.fromObj(try newDelay(2, .nil));
}

/// A promise keeps its first value (refs.qnt: promiseFirstWins).
fn deliverF(args: []Value) E!Value {
    try arity(args, 2, 2, "deliver");
    if (!args[0].is(.delay)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPending", .{try className(args[0])});
    const d = args[0].as(value.Delay);
    if (d.done) return .nil;
    d.val = args[1];
    @import("gc.zig").writeBarrier(@intFromPtr(d));
    d.done = true;
    _ = @import("lib_fiber.zig").unpark(@intFromPtr(d));
    return args[0];
}

fn forceF(args: []Value) E!Value {
    try arity(args, 1, 1, "force");
    if (args[0].is(.delay) and args[0].as(value.Delay).kind == 0) return forceDelay(args[0].as(value.Delay));
    return args[0];
}

pub fn derefValue(x: Value, timeout_ms: ?Value, timeout: ?Value) E!Value {
    if (!x.isObj()) return cantDeref(x);
    switch (x.obj().tag) {
        .atom => return x.as(value.Atom).val,
        .var_ => return eval.deref(x.as(value.Var)),
        .volatile_ => return x.as(value.Volatile).val,
        .reduced => return x.as(value.Reduced).val,
        .record => if (try rt.objMethod(x, "deref")) |f| return rt.callObjMethod(f, x, &.{}) else return cantDeref(x),
        .delay => {
            const d = x.as(value.Delay);
            // An undelivered promise, or a future another fiber runs: park
            // until it is done or the timeout passes. Thread.interrupt ends
            // the wait with InterruptedException, as the JVM's latch and
            // FutureTask.get do (a shell's Ctrl+C on a Clojure line). A
            // promise checks first even when delivered: clojure.core's
            // deref awaits its latch every time.
            if (d.kind == 2) try @import("lib_fiber.zig").throwIfInterrupted();
            if (!d.done and (d.kind == 2 or (d.kind == 1 and (d.h.aux == 1 or d.fn_ == .nil)))) {
                const limit: i64 = if (timeout_ms) |m| try num.toLong(m) else -1;
                const deadline: i64 = sys.milliTimestamp() + limit;
                var rounds: u64 = 0;
                while (!d.done and rounds < std.math.maxInt(u64)) : (rounds += 1) {
                    const left: i64 = if (limit < 0) -1 else deadline - sys.milliTimestamp();
                    if (limit >= 0 and left <= 0) break;
                    _ = try @import("lib_fiber.zig").parkInterruptibly(@intFromPtr(d), left, "");
                }
                if (!d.done) return timeout orelse .nil;
                if (d.kind == 2) return d.val;
            }
            if (d.kind == 1 and d.done and d.h.aux == cancelled_aux) return err.throwValue(d.err);
            if (d.kind == 1 and d.done and d.err != .nil) {
                return err.throwValue(try err.make(.ExecutionException, try @import("interop.zig").exceptionToString(d.err), .nil, d.err));
            }
            return forceDelay(d);
        },
        else => return cantDeref(x),
    }
}

fn cantDeref(x: Value) E {
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IDeref", .{try className(x)});
}

fn derefF(args: []Value) E!Value {
    try arity(args, 1, 3, "deref");
    // A record implementing IBlockingDeref (babashka.process's Process): its
    // deref of three arguments.
    if (args.len == 3 and args[0].is(.record)) {
        if (try rt.objMethod(args[0], "deref")) |f| return rt.callObjMethod(f, args[0], &.{ args[1], args[2] });
    }
    return derefValue(args[0], if (args.len == 3) args[1] else null, if (args.len == 3) args[2] else null);
}

fn delayP(args: []Value) E!Value {
    try arity(args, 1, 1, "delay?");
    return Value.bool_(args[0].is(.delay) and args[0].as(value.Delay).kind == 0);
}

fn futureP(args: []Value) E!Value {
    try arity(args, 1, 1, "future?");
    return Value.bool_(args[0].is(.delay) and args[0].as(value.Delay).kind == 1);
}

fn futureDone(args: []Value) E!Value {
    try arity(args, 1, 1, "future-done?");
    if (args[0].is(.delay)) return Value.bool_(args[0].as(value.Delay).done);
    return .true;
}

// ---------------------------------------------------------------- vars

fn varArg(v: Value) E!*value.Var {
    if (!v.is(.var_)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Var", .{try className(v)});
    return v.as(value.Var);
}

fn varGet(args: []Value) E!Value {
    try arity(args, 1, 1, "var-get");
    return eval.deref(try varArg(args[0]));
}

fn varSet(args: []Value) E!Value {
    try arity(args, 2, 2, "var-set");
    return eval.setVar(try varArg(args[0]), args[1]);
}

fn alterVarRoot(args: []Value) E!Value {
    try arity(args, 2, std.math.maxInt(usize), "alter-var-root");
    const v = try varArg(args[0]);
    const nargs = args.len - 1;
    var stack_args: [32]Value = undefined;
    const call_args: []Value = if (nargs <= stack_args.len) stack_args[0..nargs] else blk: {
        const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(nargs * 8)));
        break :blk p[0..nargs];
    };
    call_args[0] = if (v.root == .unbound) .nil else v.root;
    @memcpy(call_args[1..], args[2..]);
    const r = try eval.call(args[1], call_args);
    eval.varChanged(v);
    v.root = r;
    @import("gc.zig").writeBarrier(@intFromPtr(v));
    return v.root;
}

fn boundP(args: []Value) E!Value {
    for (args) |a| {
        const v = try varArg(a);
        if (v.root == .unbound and v.bound_count == 0) return .false;
    }
    return .true;
}

fn threadBoundP(args: []Value) E!Value {
    for (args) |a| {
        const v = try varArg(a);
        if (v.bound_count == 0) return .false;
    }
    return .true;
}

fn findVar(args: []Value) E!Value {
    try arity(args, 1, 1, "find-var");
    const s = args[0];
    if (!s.is(.symbol) or s.as(value.Symbol).ns == .nil) return err.throwf(.IllegalArgumentException, "Not a qualified symbol: {s}", .{if (s.is(.symbol)) ns.symName(s) else "?"});
    const target = try rt.findNsLoaded(try ns.intern(null, ns.symNs(s).?)) orelse return err.throwf(.IllegalArgumentException, "No such namespace: {s}", .{ns.symNs(s).?});
    const m = ns.data(target).mappings.get(try ns.intern(null, ns.symName(s))) orelse return .nil;
    return if (m.is(.var_)) m else .nil;
}

fn resolveIn(n: *value.Namespace, s: Value) E!Value {
    if (!s.is(.symbol)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Symbol", .{try className(s)});
    const saved = rt.currentNs();
    try eval.pushBindings(try coll.mapFromKvs(&.{ Value.fromObj(rt.ns_var), Value.fromObj(n) }, false));
    defer eval.popBindings();
    _ = saved;
    const r = analyze.resolveGlobal(s, false) catch return .nil;
    if (r == .unbound) return .nil;
    return r;
}

fn resolveF(args: []Value) E!Value {
    try arity(args, 1, 2, "resolve");
    // (resolve env sym): a local in env shadows any var.
    if (args.len == 2 and args[0] != .nil and (try coll.mapFind(args[0], args[1])) != null) return .nil;
    return resolveIn(rt.currentNs(), args[args.len - 1]);
}

fn nsResolve(args: []Value) E!Value {
    try arity(args, 2, 3, "ns-resolve");
    if (args.len == 3 and args[1] != .nil and (try coll.mapFind(args[1], args[2])) != null) return .nil;
    return resolveIn(try theNs(args[0]), args[args.len - 1]);
}

fn internF(args: []Value) E!Value {
    try arity(args, 2, 3, "intern");
    const n = try theNs(args[0]);
    const s = args[1].as(value.Symbol);
    const v = try ns.internVar(n, try ns.intern(null, ns.symName(args[1])));
    if (s.meta != .nil) {
        v.meta = s.meta;
        @import("gc.zig").writeBarrier(@intFromPtr(v));
    }
    if (args.len == 3) {
        eval.varChanged(v);
        v.root = args[2];
        @import("gc.zig").writeBarrier(@intFromPtr(v));
    }
    return Value.fromObj(v);
}

/// (def-class* 'Name class): Name resolves to the class in this namespace.
fn defClass(args: []Value) E!Value {
    try arity(args, 2, 2, "def-class*");
    try ns.data(rt.currentNs()).mappings.put(args[0].as(value.Symbol), args[1]);
    return args[1];
}

/// (sandbox-ns* 'name): a namespace that resolves only its own mappings,
/// with no implicit clojure.core, for snabb's sci.core contexts.
fn sandboxNs(args: []Value) E!Value {
    try arity(args, 1, 1, "sandbox-ns*");
    if (!args[0].is(.symbol)) return err.throwf(.IllegalArgumentException, "sandbox-ns* needs a symbol", .{});
    const n = try ns.findOrCreateNs(args[0].as(value.Symbol));
    ns.data(n).refer_core = false;
    ns.data(n).sandbox = true;
    return Value.fromObj(n);
}

fn setMacro(args: []Value) E!Value {
    try arity(args, 1, 1, "set-macro*");
    const v = try varArg(args[0]);
    v.macro = true;
    if (v.root.is(.fn_)) {
        const p: *eval.FnProto = @ptrCast(@alignCast(v.root.as(value.Fn).proto));
        p.macro = true;
    }
    return args[0];
}

fn setDynamic(args: []Value) E!Value {
    try arity(args, 1, 1, "set-dynamic*");
    const v = try varArg(args[0]);
    eval.varChanged(v);
    v.dynamic = true;
    return args[0];
}

fn pushBindings(args: []Value) E!Value {
    try arity(args, 1, 1, "push-thread-bindings");
    try eval.pushBindings(args[0]);
    return .nil;
}

fn popBindings(args: []Value) E!Value {
    try arity(args, 0, 0, "pop-thread-bindings");
    eval.popBindings();
    return .nil;
}

fn getThreadBindings(args: []Value) E!Value {
    try arity(args, 0, 0, "get-thread-bindings");
    return eval.currentBindings();
}

// ---------------------------------------------------------------- metadata

fn metaF(args: []Value) E!Value {
    try arity(args, 1, 1, "meta");
    return rt.meta(args[0]);
}

fn withMetaF(args: []Value) E!Value {
    try arity(args, 2, 2, "with-meta");
    if (args[1] != .nil and !coll.isMap(args[1])) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentMap", .{try className(args[1])});
    return rt.withMeta(args[0], args[1]);
}

fn resetMeta(args: []Value) E!Value {
    try arity(args, 2, 2, "reset-meta!");
    const x = args[0];
    if (!x.isObj()) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IReference", .{try className(x)});
    switch (x.obj().tag) {
        .var_ => {
            x.as(value.Var).meta = args[1];
            x.as(value.Var).meta_done = true;
            @import("gc.zig").writeBarrier(@intFromPtr(x.obj()));
        },
        .atom => {
            x.as(value.Atom).meta = args[1];
            @import("gc.zig").writeBarrier(@intFromPtr(x.obj()));
        },
        .namespace => {
            x.as(value.Namespace).meta = args[1];
            @import("gc.zig").writeBarrier(@intFromPtr(x.obj()));
        },
        // A deftype implementing clojure.lang.IReference (SCI's vars).
        .record => if (try rt.objMethod(x, "resetMeta")) |f| {
            return rt.callObjMethod(f, x, &.{args[1]});
        } else return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IReference", .{try className(x)}),
        else => return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IReference", .{try className(x)}),
    }
    return args[1];
}

// ---------------------------------------------------------------- namespaces

pub fn theNs(v: Value) E!*value.Namespace {
    if (v.is(.namespace)) {
        try rt.ensureLoaded(v.as(value.Namespace));
        return v.as(value.Namespace);
    }
    if (v.is(.symbol)) return try rt.findNsLoaded(v.as(value.Symbol)) orelse err.throwf(.Exception, "No namespace: {s} found", .{ns.symName(v)});
    if (v == .nil) return err.throwf(.Exception, "No namespace:  found", .{});
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Symbol", .{try className(v)});
}

fn theNsF(args: []Value) E!Value {
    try arity(args, 1, 1, "the-ns");
    return Value.fromObj(try theNs(args[0]));
}

fn findNsF(args: []Value) E!Value {
    try arity(args, 1, 1, "find-ns");
    if (!args[0].is(.symbol)) return .nil;
    const n = try rt.findNsLoaded(args[0].as(value.Symbol)) orelse return .nil;
    return Value.fromObj(n);
}

fn createNs(args: []Value) E!Value {
    try arity(args, 1, 1, "create-ns");
    return Value.fromObj(try ns.findOrCreateNs(args[0].as(value.Symbol)));
}

fn nsName(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-name");
    return Value.fromObj((try theNs(args[0])).name);
}

fn allNs(args: []Value) E!Value {
    _ = args;
    var out = coll.empty_list;
    for (ns.allNs()) |d| {
        if (d.removed) continue;
        out = try coll.cons(Value.fromObj(d.ns), out);
    }
    return out;
}

fn inNs(args: []Value) E!Value {
    try arity(args, 1, 1, "in-ns");
    if (!args[0].is(.symbol)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Symbol", .{try className(args[0])});
    const n = try ns.findOrCreateNs(args[0].as(value.Symbol));
    _ = try eval.setVar(rt.ns_var, Value.fromObj(n));
    return Value.fromObj(n);
}

/// clojure.core's public var named s, if any.
fn coreVar(s: *value.Symbol) ?Value {
    const v = ns.data(ns.core).mappings.get(s) orelse return null;
    return if (v.is(.var_) and !v.as(value.Var).private) v else null;
}

/// Mappings of ns as a map; which: 0 publics, 1 interns, 2 all, 3 refers.
fn nsTable(n: *value.Namespace, which: u8) E!Value {
    var m = coll.empty_map;
    const d = ns.data(n);
    // Vars in creation order, as SCI's maps assoc them; a namespace past
    // the buffer keeps its table order.
    const Mapping = struct { serial: u32, k: ?*value.Symbol, v: Value };
    var buf: [2048]Mapping = undefined;
    var ks: [2048]?*value.Symbol = undefined;
    var vs: [2048]Value = undefined;
    var count: usize = 0;
    for (d.mappings.keys, d.mappings.vals) |k, v| {
        if (k == null) continue;
        if (count < buf.len) buf[count] = .{ .serial = if (v.is(.var_)) v.as(value.Var).serial else std.math.maxInt(u32), .k = k, .v = v };
        count += 1;
    }
    const sorted = count <= buf.len;
    if (sorted) {
        std.mem.sort(Mapping, buf[0..count], {}, struct {
            fn lt(_: void, a: Mapping, b: Mapping) bool {
                return a.serial < b.serial;
            }
        }.lt);
        for (buf[0..count], 0..) |e, i| {
            ks[i] = e.k;
            vs[i] = e.v;
        }
    }
    const keys: []const ?*value.Symbol = if (sorted) ks[0..count] else d.mappings.keys;
    const vals: []const Value = if (sorted) vs[0..count] else d.mappings.vals;
    for (keys, vals) |k, v| {
        const s = k orelse continue;
        if (!v.is(.var_)) {
            if (which == 2) m = try coll.mapAssoc(m, Value.fromObj(s), v);
            continue;
        }
        const own = v.as(value.Var).ns == n;
        const ok = switch (which) {
            0 => own and !v.as(value.Var).private,
            1 => own,
            2 => true,
            else => !own,
        };
        if (ok) m = try coll.mapAssoc(m, Value.fromObj(s), v);
    }
    if ((which == 2 or which == 3) and d.refer_core) {
        const c = ns.data(ns.core);
        for (c.mappings.keys, c.mappings.vals) |k, v| {
            const s = k orelse continue;
            if (!v.is(.var_) or v.as(value.Var).private) continue;
            // Names :exclude or ns-unmap hid are not listed (bb 1.13.230).
            if (d.mappings.get(s) != null or d.excludes.get(s) != null) continue;
            m = try coll.mapAssoc(m, Value.fromObj(s), v);
        }
    }
    if (which == 2) m = try addImports(n, m);
    return m;
}

/// bb's default imports (java.lang and a few more), by short name.
const default_imports = [_][]const u8{
    "AbstractMethodError", "Appendable", "ArithmeticException", "AssertionError", "BigDecimal", "BigInteger", "Boolean", "Byte", "Callable", "CharSequence", "Character", "Class", "ClassCastException", "ClassNotFoundException", "Comparable", "Double", "Error", "Exception", "ExceptionInInitializerError", "File", "Float", "IllegalArgumentException", "IllegalStateException", "IndexOutOfBoundsException", "Integer", "InterruptedException", "Iterable", "LinkageError", "Long", "Math", "NoSuchMethodException", "NullPointerException", "Number", "NumberFormatException", "Object", "Process", "ProcessBuilder", "Runnable", "Runtime", "RuntimeException", "SecurityException", "Short", "StackOverflowError", "StackTraceElement", "String", "StringBuilder", "System", "Thread", "ThreadLocal", "Throwable", "UnsupportedOperationException", "VirtualMachineError",
};

/// m with n's class imports: the defaults snabb knows, unless ns-unmap
/// hid them, and classes import mapped into n.
fn addImports(n: *value.Namespace, m0: Value) E!Value {
    var m = m0;
    const d = ns.data(n);
    for (default_imports) |name| {
        const s = try ns.intern(null, name);
        if (d.excludes.get(s) != null or d.mappings.get(s) != null) continue;
        const c = classes.byName(name) orelse continue;
        m = try coll.mapAssoc(m, Value.fromObj(s), Value.fromObj(c));
    }
    return m;
}

/// (import* "pkg.Class"): map the short name to the class in the
/// current namespace (undoing an ns-unmap). A class snabb lacks is let
/// through, as scripts import more than they use.
fn importStar(args: []Value) E!Value {
    try arity(args, 1, 1, "import*");
    const full = str.bytesOf(args[0]);
    const c: Value = if (rt.recordClass(full)) |r| r else if (classes.byName(full)) |k| Value.fromObj(k) else return .nil;
    const short = if (std.mem.lastIndexOfScalar(u8, full, '.')) |dot| full[dot + 1 ..] else full;
    const s = try ns.intern(null, short);
    const d = ns.data(rt.currentNs());
    try d.excludes.remove(s);
    try d.mappings.put(s, c);
    return c;
}

fn nsImports(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-imports");
    const n = try theNs(args[0]);
    var m = coll.empty_map;
    const d = ns.data(n);
    for (d.mappings.keys, d.mappings.vals) |k, v| {
        const s = k orelse continue;
        if (v.is(.class)) m = try coll.mapAssoc(m, Value.fromObj(s), v);
    }
    return addImports(n, m);
}

fn nsPublics(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-publics");
    return nsTable(try theNs(args[0]), 0);
}
fn nsInterns(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-interns");
    return nsTable(try theNs(args[0]), 1);
}
fn nsMap(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-map");
    return nsTable(try theNs(args[0]), 2);
}
fn nsRefers(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-refers");
    return nsTable(try theNs(args[0]), 3);
}
fn nsAliases(args: []Value) E!Value {
    try arity(args, 1, 1, "ns-aliases");
    const d = ns.data(try theNs(args[0]));
    var m = coll.empty_map;
    for (d.aliases.keys, d.aliases.vals) |k, v| {
        const s = k orelse continue;
        m = try coll.mapAssoc(m, Value.fromObj(s), v);
    }
    return m;
}
fn nsUnmap(args: []Value) E!Value {
    try arity(args, 2, 2, "ns-unmap");
    const n = try theNs(args[0]);
    const s = args[1].as(value.Symbol);
    const d = ns.data(n);
    // Like SCI (bb 1.13.230): the namespace's own mapping goes and so
    // does clojure.core's implicit refer of the name; a default class
    // import is hidden.
    const had = d.mappings.get(s.base) != null;
    try d.mappings.remove(s.base);
    if (n != ns.core) {
        if (coreVar(s.base) != null) {
            try d.excludes.put(s.base, .true);
        } else if (!had and ns.data(ns.core).mappings.get(s.base) == null and classes.byName(ns.symName(args[1])) != null) {
            try d.excludes.put(s.base, .true);
        }
    }
    return .nil;
}
fn nsUnalias(args: []Value) E!Value {
    try arity(args, 2, 2, "ns-unalias");
    try ns.data(try theNs(args[0])).aliases.remove(args[1].as(value.Symbol).base);
    return .nil;
}
fn removeNs(args: []Value) E!Value {
    try arity(args, 1, 1, "remove-ns");
    const n = ns.findNs(args[0].as(value.Symbol)) orelse return .nil;
    _ = ns.removeNs(args[0].as(value.Symbol));
    return Value.fromObj(n);
}
fn aliasF(args: []Value) E!Value {
    try arity(args, 2, 2, "alias");
    const target = try theNs(args[1]);
    try ns.data(rt.currentNs()).aliases.put(args[0].as(value.Symbol), Value.fromObj(target));
    return .nil;
}

/// (refer* ns-sym filters-map): :only, :exclude and :rename.
fn referStar(args: []Value) E!Value {
    try arity(args, 2, 2, "refer*");
    const from = try theNs(args[0]);
    const opts = args[1];
    const cur = ns.data(rt.currentNs());
    const only = try rt.get(opts, try ns.kw("only"), .nil);
    const exclude = try rt.get(opts, try ns.kw("exclude"), .nil);
    const rename = try rt.get(opts, try ns.kw("rename"), .nil);
    if (from == ns.core and only == .nil) {
        // (:refer-clojure :exclude [...]) keeps the implicit refer, its
        // filters replacing earlier ones: what an earlier :exclude or
        // ns-unmap hid comes back unless excluded again.
        var kept: ns.SymTable = .{};
        for (cur.excludes.keys, cur.excludes.vals) |k, v| {
            const s = k orelse continue;
            if (coreVar(s) == null) try kept.put(s, v);
        }
        cur.excludes = kept;
        if (exclude != .nil) for (try seq.toSlice(exclude)) |s| try cur.excludes.put(s.as(value.Symbol).base, .true);
        if (rename != .nil) {
            const kvs = try coll.mapKvs(rename);
            var i: usize = 0;
            while (i < kvs.len) : (i += 2) {
                const v = ns.lookup(ns.core, kvs[i].as(value.Symbol)) orelse continue;
                try cur.excludes.put(kvs[i].as(value.Symbol).base, .true);
                try cur.mappings.put(kvs[i + 1].as(value.Symbol), v);
            }
        }
        return .nil;
    }
    // SCI ignores :only for clojure.core: its implicit refer stays, and
    // the names :only lists come back if ns-unmap hid them.
    if (from == ns.core and only != .nil) {
        for (try seq.toSlice(only)) |s| try cur.excludes.remove(s.as(value.Symbol).base);
        return .nil;
    }
    const pubs = try nsTable(from, 0);
    const kvs = try coll.mapKvs(pubs);
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) {
        const s = kvs[i];
        if (only != .nil and !try inColl(only, s)) continue;
        if (exclude != .nil and try inColl(exclude, s)) continue;
        var target = s;
        if (rename != .nil) target = try rt.get(rename, s, s);
        try cur.mappings.put(target.as(value.Symbol), kvs[i + 1]);
    }
    if (only != .nil) {
        for (try seq.toSlice(only)) |s| {
            if ((try coll.mapFind(pubs, s)) == null) {
                if (ns.data(from).mappings.get(s.as(value.Symbol))) |pv| {
                    if (pv.is(.var_) and pv.as(value.Var).private) return err.throwf(.IllegalAccessError, "{s} is not public", .{ns.symName(s)});
                }
                return err.throwf(.IllegalAccessError, "{s} does not exist", .{ns.symName(s)});
            }
        }
    }
    return .nil;
}

fn inColl(c: Value, x: Value) E!bool {
    var s = try seq.seq(c);
    while (s != .nil) {
        if (try eq.equiv(try seq.first(s), x)) return true;
        s = try seq.next(s);
    }
    return false;
}

fn requireStar(args: []Value) E!Value {
    try arity(args, 1, 2, "require*");
    try rt.requireNs(args[0].as(value.Symbol), args.len == 2 and args[1].truthy());
    return .nil;
}

fn loadFileF(args: []Value) E!Value {
    try arity(args, 1, 1, "load-file");
    return rt.loadFile(str.bytesOf(args[0]));
}

fn loadStringF(args: []Value) E!Value {
    try arity(args, 1, 1, "load-string");
    return rt.loadString(str.bytesOf(args[0]), .nil);
}

fn readStringF(args: []Value) E!Value {
    try arity(args, 1, 2, "read-string");
    const s = args[args.len - 1];
    const o = try @import("lib_io.zig").readOpts(if (args.len == 2) args[0] else .nil);
    var r = reader.Reader{ .src = str.bytesOf(s), .extra_features = o.features };
    if (try r.read()) |f| return f;
    if (o.eof != .unbound) return o.eof;
    return err.exInfo("EOF while reading", .{}, .nil);
}

fn evalF(args: []Value) E!Value {
    try arity(args, 1, 1, "eval");
    return analyze.evalForm(args[0]);
}

fn macroexpand1F(args: []Value) E!Value {
    try arity(args, 1, 2, "macroexpand-1");
    if (args.len == 2) return analyze.macroexpand1Env(args[1], args[0], true);
    return analyze.macroexpand1Env(args[0], .nil, true);
}

fn macroexpandF(args: []Value) E!Value {
    try arity(args, 1, 2, "macroexpand");
    const env = if (args.len == 2) args[0] else .nil;
    var f = args[args.len - 1];
    var steps: u32 = 0;
    while (steps < 10_000) : (steps += 1) {
        const e = try analyze.macroexpand1Env(f, env, true);
        if (e == f) return f;
        f = e;
    }
    return f;
}

fn specialSymbolP(args: []Value) E!Value {
    try arity(args, 1, 1, "special-symbol?");
    if (!args[0].is(.symbol)) return .false;
    return Value.bool_(args[0].as(value.Symbol).ns == .nil and analyze.isSpecial(args[0].as(value.Symbol)));
}

// ---------------------------------------------------------------- statics

fn slurpF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "slurp");
    if (@import("lib_io.zig").isReader(args[0])) return builtins.callNative("reader-rest*", &.{args[0]});
    if ((try rt.objMethod(args[0], "readAllBytes")) != null)
        return builtins.callNative("reader-rest*", &.{try @import("lib_io.zig").wrap(.InputStreamReader, args[0])});
    const path = try @import("interop.zig").pathArg(args[0]);
    const src = rt.readFile(path) orelse return openError(path);
    // As Java's UTF-8 decoder: a malformed sequence becomes U+FFFD.
    if (@import("simd.zig").utf8Valid(src)) return str.fromBytes(src);
    return @import("lib_str.zig").decode(src, .utf8);
}

/// FileNotFoundException as java.io's FileInputStream and FileOutputStream
/// word it: why PATH could not be opened.
fn openError(path: []const u8) E {
    var buf: [std.posix.PATH_MAX + 1]u8 = undefined;
    if (path.len <= std.posix.PATH_MAX) {
        @memcpy(buf[0..path.len], path);
        buf[path.len] = 0;
        if (sys.fstatatZ(std.posix.AT.FDCWD, buf[0..path.len :0], 0)) |st| {
            if (st.mode & std.posix.S.IFMT == std.posix.S.IFDIR) return err.throwf(.FileNotFoundException, "{s} (Is a directory)", .{path});
            return err.throwf(.FileNotFoundException, "{s} (Permission denied)", .{path});
        } else |_| {}
    }
    return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{path});
}

fn spitF(args: []Value) E!Value {
    try arity(args, 2, std.math.maxInt(usize), "spit");
    if (args[0].is(.string_builder)) {
        try @import("lib_str.zig").writeTo(args[0], (try builtins.callNative("str", &.{args[1]})).as(value.Str).bytes());
        _ = try @import("lib_str.zig").stringMethod(args[0], "close", &.{});
        return .nil;
    }
    const path = try @import("interop.zig").pathArg(args[0]);
    var append = false;
    var i: usize = 2;
    while (i + 1 < args.len) : (i += 2) {
        if (args[i] == try ns.kw("append")) append = args[i + 1].truthy();
    }
    var b = str.Builder{};
    try printer.strOf(&b, args[1]);
    const f = std.Io.Dir.cwd().createFile(sys.io(), path, .{ .truncate = !append }) catch return openError(path);
    defer f.close(sys.io());
    const end: u64 = if (append) f.length(sys.io()) catch 0 else 0;
    f.writePositionalAll(sys.io(), b.slice(), end) catch return err.throwf(.IOException, "write failed: {s}", .{path});
    return .nil;
}

fn sysGetenv(args: []Value) E!Value {
    if (args.len == 0) {
        @import("ns_image.zig").effect();
        var m = coll.empty_map;
        for (sys.environ()) |entry| {
            const e = std.mem.span(entry);
            const i = std.mem.indexOfScalar(u8, e, '=') orelse continue;
            m = try coll.mapAssoc(m, try str.fromBytes(e[0..i]), try str.fromBytes(e[i + 1 ..]));
        }
        return m;
    }
    const name = str.bytesOf(args[0]);
    @import("ns_image.zig").inputEnv(name);
    const v = sys.getenv(name) orelse return .nil;
    return str.fromBytes(v);
}
fn sysMillis(args: []Value) E!Value {
    _ = args;
    return num.makeLong(sys.milliTimestamp());
}
fn sysNanos(args: []Value) E!Value {
    _ = args;
    return num.makeLong(@truncate(sys.nanoTimestamp()));
}
fn sysExit(args: []Value) E!Value {
    rt.runShutdownHooks();
    lib_str.flushStdout();
    @import("ns_image.zig").request();
    const code: u8 = if (args.len > 0) @truncate(@as(u64, @bitCast(try num.toLong(args[0])))) else 0;
    sys.exit(code);
}
/// Field i of this process's uid's line in /etc/passwd (0 the name, 5
/// the home directory), or null.
fn passwdField(i: usize) ?[]const u8 {
    const uid = std.os.linux.getuid();
    const text = rt.readFile("/etc/passwd") orelse return null;
    var lines = std.mem.splitScalar(u8, text, '\n');
    var n: u32 = 0;
    while (lines.next()) |line| : (n += 1) {
        if (n > 1 << 20) break;
        var f = std.mem.splitScalar(u8, line, ':');
        var fields: [7][]const u8 = undefined;
        var k: usize = 0;
        while (k < 7) : (k += 1) fields[k] = f.next() orelse break;
        if (k < 6) continue;
        const id = std.fmt.parseInt(u32, fields[2], 10) catch continue;
        if (id == uid) return fields[i];
    }
    return null;
}

/// user.home as Java has it: the home directory of this process's uid in
/// /etc/passwd, not HOME, else HOME. Tests that point HOME at a temp root
/// still see the user's own configs through user.home, as on bb.
fn userHome() E!Value {
    if (passwdField(5)) |h| if (h.len > 0) return str.fromBytes(h);
    return if (sys.getenv("HOME")) |h| str.fromBytes(h) else .nil;
}

/// user.name as Java has it: the name of this process's uid in
/// /etc/passwd, else USER.
fn userName() E!Value {
    const uid = std.os.linux.getuid();
    if (rt.readFile("/etc/passwd")) |text| {
        var lines = std.mem.splitScalar(u8, text, '\n');
        var n: u32 = 0;
        while (lines.next()) |line| : (n += 1) {
            if (n > 1 << 20) break;
            var f = std.mem.splitScalar(u8, line, ':');
            const name = f.next() orelse continue;
            _ = f.next();
            const id = std.fmt.parseInt(u32, f.next() orelse continue, 10) catch continue;
            if (id == uid) return str.fromBytes(name);
        }
    }
    return if (sys.getenv("USER")) |u| str.fromBytes(u) else .nil;
}

/// babashka.file and babashka.config, set by main.zig as absolute paths.
pub var script_file: ?[]const u8 = null;
pub var config_file: ?[]const u8 = null;

fn sysProperty(args: []Value) E!Value {
    try arity(args, 1, 2, "System/getProperty");
    const k = str.bytesOf(args[0]);
    if (std.mem.eql(u8, k, "line.separator")) return str.fromBytes("\n");
    if (std.mem.eql(u8, k, "file.separator")) return str.fromBytes("/");
    if (std.mem.eql(u8, k, "path.separator")) return str.fromBytes(":");
    if (std.mem.eql(u8, k, "os.name")) return str.fromBytes("Linux");
    const nsi = @import("ns_image.zig");
    if (std.mem.eql(u8, k, "user.home")) nsi.inputEnv("HOME");
    if (std.mem.eql(u8, k, "user.dir")) nsi.inputCwd();
    if (std.mem.eql(u8, k, "user.name")) nsi.inputEnv("USER");
    if (std.mem.eql(u8, k, "babashka.file")) nsi.effect();
    if (std.mem.eql(u8, k, "user.home")) return userHome();
    if (std.mem.eql(u8, k, "user.dir")) {
        const d = @import("lib_fs.zig").userDir() orelse return .nil;
        return str.fromBytes(d);
    }
    if (std.mem.eql(u8, k, "java.io.tmpdir")) return str.fromBytes("/tmp");
    if (std.mem.eql(u8, k, "user.name")) return userName();
    if (std.mem.eql(u8, k, "babashka.version")) return str.fromBytes("1.13.232");
    if (std.mem.eql(u8, k, "babashka.file")) if (script_file) |f| return str.fromBytes(f);
    if (std.mem.eql(u8, k, "babashka.config")) if (config_file) |f| return str.fromBytes(f);
    return if (args.len == 2) args[1] else .nil;
}
/// (isatty* fd): whether descriptor fd is a terminal.
fn isattyF(args: []Value) E!Value {
    try arity(args, 1, 1, "isatty*");
    const fd = try num.toLong(args[0]);
    if (fd < 0 or fd > std.math.maxInt(i32)) return .false;
    const tty = sys.isatty(@intCast(fd));
    @import("ns_image.zig").inputTty(@intCast(fd), tty);
    return Value.bool_(tty);
}

fn sysSleep(args: []Value) E!Value {
    try arity(args, 1, 2, "Thread/sleep");
    // A java.time.Duration (clj/time.clj) sleeps its millis.
    const ms = if (args[0].is(.record)) (if (try rt.objMethod(args[0], "toMillis")) |f| try num.toLong(try rt.callObjMethod(f, args[0], &.{})) else try num.toLong(args[0])) else try num.toLong(args[0]);
    // A server the script runs answers while it sleeps (lib_proc.zig);
    // Thread.interrupt ends the sleep, as Java's.
    if (ms > 0) _ = try @import("lib_fiber.zig").parkInterruptibly(0, ms, "");
    return .nil;
}
/// System/arraycopy between arrays of one kind; overlapping ranges copy
/// as if through a temporary, as in Java.
fn arraycopy(args: []Value) E!Value {
    try arity(args, 5, 5, "System/arraycopy");
    if (!args[0].is(.array) or !args[2].is(.array)) return err.throwf(.NullPointerException, "arraycopy: array is null or not an array", .{});
    const src = args[0].as(value.Array);
    const dst = args[2].as(value.Array);
    if (src.kind != dst.kind) return err.throwf(.ArrayStoreException, "arraycopy: type mismatch", .{});
    const sp = try num.toLong(args[1]);
    const dp = try num.toLong(args[3]);
    const n = try num.toLong(args[4]);
    if (sp < 0 or dp < 0 or n < 0 or sp > src.len or n > src.len - sp or dp > dst.len or n > dst.len - dp)
        return err.throwf(.ArrayIndexOutOfBoundsException, "arraycopy: index out of bounds for length {d}", .{src.len});
    const esz = value.Array.elemSize(src.kind);
    const s = src.rawBytes()[@as(usize, @intCast(sp)) * esz .. @as(usize, @intCast(sp + n)) * esz];
    const d = dst.rawBytes()[@as(usize, @intCast(dp)) * esz .. @as(usize, @intCast(dp + n)) * esz];
    if (s.len > 0) {
        if (@intFromPtr(d.ptr) <= @intFromPtr(s.ptr)) std.mem.copyForwards(u8, d, s) else std.mem.copyBackwards(u8, d, s);
        if (dst.kind == 0 or dst.kind == 9) @import("gc.zig").writeBarrier(@intFromPtr(dst));
    }
    return .nil;
}
fn identityHash(args: []Value) E!Value {
    try arity(args, 1, 1, "System/identityHashCode");
    const x = args[0].bits() >> 3;
    return num.makeLong(@as(i32, @bitCast(@as(u32, @truncate(x ^ (x >> 32))))));
}

fn d1(args: []Value, name: []const u8) E!f64 {
    try arity(args, 1, 1, name);
    if (!num.isNumber(args[0])) return num.notNumber(args[0]);
    return num.toDouble(args[0]);
}
fn mathSqrt(args: []Value) E!Value {
    return num.makeDouble(@sqrt(try d1(args, "Math/sqrt")));
}
/// Float/floatToIntBits and friends, for ByteBuffer (clj/nio.clj).
fn floatToIntBits(args: []Value) E!Value {
    const f: f32 = @floatCast(try d1(args, "Float/floatToIntBits"));
    const bits: i32 = if (std.math.isNan(f)) 0x7fc00000 else @bitCast(f);
    return num.makeLong(bits);
}
fn intBitsToFloat(args: []Value) E!Value {
    try arity(args, 1, 1, "Float/intBitsToFloat");
    const n: u32 = @truncate(@as(u64, @bitCast(try num.toLong(args[0]))));
    const f: f32 = @bitCast(n);
    return num.makeDouble(f);
}
fn doubleToLongBits(args: []Value) E!Value {
    const d = try d1(args, "Double/doubleToLongBits");
    const bits: i64 = if (std.math.isNan(d)) 0x7ff8000000000000 else @bitCast(d);
    return num.makeLong(bits);
}
fn doubleToRawLongBits(args: []Value) E!Value {
    return num.makeLong(@as(i64, @bitCast(try d1(args, "Double/doubleToRawLongBits"))));
}
fn longBitsToDouble(args: []Value) E!Value {
    try arity(args, 1, 1, "Double/longBitsToDouble");
    return num.makeDouble(@as(f64, @bitCast(try num.toLong(args[0]))));
}
fn mathCbrt(args: []Value) E!Value {
    return num.makeDouble(std.math.cbrt(try d1(args, "Math/cbrt")));
}
fn mathFloor(args: []Value) E!Value {
    return num.makeDouble(@floor(try d1(args, "Math/floor")));
}
fn mathCeil(args: []Value) E!Value {
    return num.makeDouble(@ceil(try d1(args, "Math/ceil")));
}
fn mathRound(args: []Value) E!Value {
    const d = try d1(args, "Math/round");
    return num.makeLong(@intFromFloat(@floor(d + 0.5)));
}
fn mathRint(args: []Value) E!Value {
    return num.makeDouble(@round(try d1(args, "Math/rint")));
}
fn mathLog(args: []Value) E!Value {
    return num.makeDouble(@log(try d1(args, "Math/log")));
}
fn mathLog10(args: []Value) E!Value {
    return num.makeDouble(@log10(try d1(args, "Math/log10")));
}
fn mathExp(args: []Value) E!Value {
    return num.makeDouble(@exp(try d1(args, "Math/exp")));
}
fn mathSin(args: []Value) E!Value {
    return num.makeDouble(@sin(try d1(args, "Math/sin")));
}
fn mathCos(args: []Value) E!Value {
    return num.makeDouble(@cos(try d1(args, "Math/cos")));
}
fn mathTan(args: []Value) E!Value {
    return num.makeDouble(@tan(try d1(args, "Math/tan")));
}
fn mathAtan(args: []Value) E!Value {
    return num.makeDouble(std.math.atan(try d1(args, "Math/atan")));
}
fn mathPow(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/pow");
    return num.makeDouble(std.math.pow(f64, try num.toDouble(args[0]), try num.toDouble(args[1])));
}
fn mathAtan2(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/atan2");
    return num.makeDouble(std.math.atan2(try num.toDouble(args[0]), try num.toDouble(args[1])));
}
fn mathMax(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/max");
    return if (try num.lessThan(args[0], args[1])) args[1] else args[0];
}
fn mathMin(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/min");
    return if (try num.lessThan(args[1], args[0])) args[1] else args[0];
}
fn mathRandom(args: []Value) E!Value {
    _ = args;
    return builtins.callNative("rand", &.{});
}
fn mathSignum(args: []Value) E!Value {
    const d = try d1(args, "Math/signum");
    return num.makeDouble(if (d > 0) 1.0 else if (d < 0) -1.0 else d);
}
fn mathFloorDiv(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/floorDiv");
    const b = try num.toLong(args[1]);
    if (b == 0) return err.throwf(.ArithmeticException, "/ by zero", .{});
    return num.makeLong(@divFloor(try num.toLong(args[0]), b));
}
fn mathFloorMod(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/floorMod");
    const b = try num.toLong(args[1]);
    if (b == 0) return err.throwf(.ArithmeticException, "/ by zero", .{});
    return num.makeLong(@mod(try num.toLong(args[0]), b));
}

fn parseLongStar(args: []Value) E!Value {
    try arity(args, 1, 2, "Long/parseLong");
    const s = str.bytesOf(args[0]);
    const radix: u8 = if (args.len == 2) @intCast(try num.toLong(args[1])) else 10;
    const t = if (s.len > 0 and s[0] == '+') s[1..] else s;
    const v = std.fmt.parseInt(i64, t, radix) catch return err.throwf(.NumberFormatException, "For input string: \"{s}\"", .{s});
    return num.makeLong(v);
}
fn parseDoubleStar(args: []Value) E!Value {
    try arity(args, 1, 1, "Double/parseDouble");
    const s = std.mem.trim(u8, str.bytesOf(args[0]), " \t\n\r");
    const v = std.fmt.parseFloat(f64, s) catch return err.throwf(.NumberFormatException, "For input string: \"{s}\"", .{s});
    return num.makeDouble(v);
}
fn parseLong(args: []Value) E!Value {
    try arity(args, 1, 1, "parse-long");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "Expected string, got {s}", .{try className(args[0])});
    const s = str.bytesOf(args[0]);
    const t = if (s.len > 0 and s[0] == '+') s[1..] else s;
    if (t.len == 0 or (t[0] == '-' and t.len == 1)) return .nil;
    for (t, 0..) |c, i| if (!(std.ascii.isDigit(c) or (i == 0 and c == '-'))) return .nil;
    const v = std.fmt.parseInt(i64, t, 10) catch return .nil;
    return num.makeLong(v);
}
fn parseDouble(args: []Value) E!Value {
    try arity(args, 1, 1, "parse-double");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "Expected string, got {s}", .{try className(args[0])});
    const s = str.bytesOf(args[0]);
    if (std.mem.eql(u8, s, "NaN")) return num.makeDouble(std.math.nan(f64));
    if (std.mem.eql(u8, s, "Infinity")) return num.makeDouble(std.math.inf(f64));
    if (std.mem.eql(u8, s, "-Infinity")) return num.makeDouble(-std.math.inf(f64));
    for (s) |c| if (!(std.ascii.isDigit(c) or c == '.' or c == '-' or c == '+' or c == 'e' or c == 'E')) return .nil;
    const v = std.fmt.parseFloat(f64, s) catch return .nil;
    return num.makeDouble(v);
}
fn parseBoolean(args: []Value) E!Value {
    try arity(args, 1, 1, "parse-boolean");
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "Expected string, got {s}", .{try className(args[0])});
    const s = str.bytesOf(args[0]);
    if (std.mem.eql(u8, s, "true")) return .true;
    if (std.mem.eql(u8, s, "false")) return .false;
    return .nil;
}
fn parseBooleanStar(args: []Value) E!Value {
    try arity(args, 1, 1, "Boolean/parseBoolean");
    if (args[0] == .nil) return .false;
    return Value.bool_(std.ascii.eqlIgnoreCase(str.bytesOf(args[0]), "true"));
}
fn nanP(args: []Value) E!Value {
    const d = try d1(args, "NaN?");
    return Value.bool_(std.math.isNan(d));
}
fn infiniteP(args: []Value) E!Value {
    const d = try d1(args, "infinite?");
    return Value.bool_(std.math.isInf(d));
}

// Integer's and Long's statics that scripts call (the usage
// scan): Integer/toHexString, Integer/toUnsignedLong, Long/toUnsignedString,
// and Long/toHexString beside them.

fn intToHexString(args: []Value) E!Value {
    try arity(args, 1, 1, "Integer/toHexString");
    const n: i32 = @truncate(try num.toLong(args[0]));
    var buf: [16]u8 = undefined;
    return str.fromBytes(std.fmt.bufPrint(&buf, "{x}", .{@as(u32, @bitCast(n))}) catch unreachable);
}
fn longToHexString(args: []Value) E!Value {
    try arity(args, 1, 1, "Long/toHexString");
    var buf: [24]u8 = undefined;
    return str.fromBytes(std.fmt.bufPrint(&buf, "{x}", .{@as(u64, @bitCast(try num.toLong(args[0])))}) catch unreachable);
}
/// Long/toString and Integer/toString: in a radix of 2 to 36, else 10, with
/// a leading minus as Java writes it.
fn radixString(args: []Value, name: []const u8, comptime T: type) E!Value {
    try arity(args, 1, 2, name);
    const n: T = @truncate(try num.toLong(args[0]));
    var radix: u8 = 10;
    if (args.len == 2) {
        const r = try num.toLong(args[1]);
        if (r >= 2 and r <= 36) radix = @intCast(r);
    }
    var buf: [72]u8 = undefined;
    const len = std.fmt.printInt(&buf, n, radix, .lower, .{});
    return str.fromBytes(buf[0..len]);
}
fn longToString(args: []Value) E!Value {
    return radixString(args, "Long/toString", i64);
}
fn intToString(args: []Value) E!Value {
    return radixString(args, "Integer/toString", i32);
}
fn charValueOf(args: []Value) E!Value {
    try arity(args, 1, 1, "Character/valueOf");
    if (!args[0].isChar()) return err.throwf(.IllegalArgumentException, "No matching method valueOf found taking 1 args for class java.lang.Character", .{});
    return args[0];
}
fn intToUnsignedLong(args: []Value) E!Value {
    try arity(args, 1, 1, "Integer/toUnsignedLong");
    const n: i32 = @truncate(try num.toLong(args[0]));
    return num.makeLong(@as(u32, @bitCast(n)));
}
fn longToUnsignedString(args: []Value) E!Value {
    try arity(args, 1, 1, "Long/toUnsignedString");
    var buf: [24]u8 = undefined;
    return str.fromBytes(std.fmt.bufPrint(&buf, "{d}", .{@as(u64, @bitCast(try num.toLong(args[0])))}) catch unreachable);
}

// Numbers/reduceBigInt: an integer as a long when it fits, else a BigInt.
fn rtReduceBigInt(args: []Value) E!Value {
    try arity(args, 1, 1, "Numbers/reduceBigInt");
    const i = num.integerOf(args[0]) orelse return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.BigInt", .{try builtins.showValue(args[0])});
    return if (std.math.cast(i64, i)) |l| num.makeLong(l) else num.makeBig(i);
}
// BigInt/fromBigInteger and BigInt/valueOf: snabb's BigInteger is a BigInt.
fn bigintOf(args: []Value) E!Value {
    try arity(args, 1, 1, "BigInt/fromBigInteger");
    const i = num.integerOf(args[0]) orelse return err.throwf(.ClassCastException, "{s} cannot be cast to java.math.BigInteger", .{try builtins.showValue(args[0])});
    return num.makeBig(i);
}

// Long's bit statics, which clojure.test.check.random and generators call.
fn longArg(args: []Value, name: []const u8) E!u64 {
    try arity(args, 1, 1, name);
    return @bitCast(try num.toLong(args[0]));
}
fn longBitCount(args: []Value) E!Value {
    return num.makeLong(@popCount(try longArg(args, "Long/bitCount")));
}
fn longReverse(args: []Value) E!Value {
    return num.makeLong(@bitCast(@bitReverse(try longArg(args, "Long/reverse"))));
}
fn longReverseBytes(args: []Value) E!Value {
    return num.makeLong(@bitCast(@byteSwap(try longArg(args, "Long/reverseBytes"))));
}
fn longLeadingZeros(args: []Value) E!Value {
    return num.makeLong(@clz(try longArg(args, "Long/numberOfLeadingZeros")));
}
fn longTrailingZeros(args: []Value) E!Value {
    return num.makeLong(@ctz(try longArg(args, "Long/numberOfTrailingZeros")));
}
fn longHighestOneBit(args: []Value) E!Value {
    const x = try longArg(args, "Long/highestOneBit");
    return num.makeLong(if (x == 0) 0 else @bitCast(@as(u64, 1) << @intCast(63 - @clz(x))));
}
fn longLowestOneBit(args: []Value) E!Value {
    const x = try longArg(args, "Long/lowestOneBit");
    return num.makeLong(@bitCast(x & (~x +% 1)));
}
fn longRotate(args: []Value, left: bool) E!Value {
    try arity(args, 2, 2, if (left) "Long/rotateLeft" else "Long/rotateRight");
    const x: u64 = @bitCast(try num.toLong(args[0]));
    const n: u6 = @truncate(@as(u64, @bitCast(try num.toLong(args[1]))));
    return num.makeLong(@bitCast(if (left) std.math.rotl(u64, x, n) else std.math.rotr(u64, x, n)));
}
fn longRotateLeft(args: []Value) E!Value {
    return longRotate(args, true);
}
fn longRotateRight(args: []Value) E!Value {
    return longRotate(args, false);
}

/// Math/scalb: d times 2 to the n, as Java rounds it.
fn mathScalb(args: []Value) E!Value {
    try arity(args, 2, 2, "Math/scalb");
    const d = try num.toDouble(args[0]);
    const n = std.math.clamp(try num.toLong(args[1]), -2200, 2200);
    return num.makeDouble(std.math.ldexp(d, @intCast(n)));
}
/// Math/getExponent: the unbiased exponent, 1024 for NaN and infinities,
/// -1023 for zero and subnormals.
fn mathGetExponent(args: []Value) E!Value {
    try arity(args, 1, 1, "Math/getExponent");
    const bits: u64 = @bitCast(try num.toDouble(args[0]));
    const e: i64 = @intCast((bits >> 52) & 0x7ff);
    return num.makeLong(e - 1023);
}

fn charArg(args: []Value, name: []const u8) E!u21 {
    try arity(args, 1, 1, name);
    if (args[0].isChar()) return args[0].char();
    return @intCast(try num.toLong(args[0]));
}
fn charDigit(args: []Value) E!Value {
    const c = try charArg(args, "Character/isDigit");
    return Value.bool_(c < 128 and std.ascii.isDigit(@intCast(c)));
}
fn charLetter(args: []Value) E!Value {
    const c = try charArg(args, "Character/isLetter");
    return Value.bool_((c < 128 and std.ascii.isAlphabetic(@intCast(c))) or c > 0xBF);
}
fn charLetterOrDigit(args: []Value) E!Value {
    const c = try charArg(args, "Character/isLetterOrDigit");
    return Value.bool_((c < 128 and std.ascii.isAlphanumeric(@intCast(c))) or c > 0xBF);
}
fn charWhitespace(args: []Value) E!Value {
    const c = try charArg(args, "Character/isWhitespace");
    return Value.bool_(c == ' ' or c == '\t' or c == '\n' or c == '\r' or c == 0x0b or c == 0x0c or (c >= 0x1c and c <= 0x1f));
}
/// Character/toChars: the code point's UTF-16 chars, a surrogate pair for
/// a supplementary one, as in Java.
fn charToChars(args: []Value) E!Value {
    try arity(args, 1, 1, "Character/toChars");
    const n = try num.toLong(args[0]);
    if (n < 0 or n > 0x10FFFF) return err.throwf(.IllegalArgumentException, "Not a valid Unicode code point: 0x{X}", .{n});
    const two = n >= 0x10000;
    const a = try @import("lib_arr.zig").alloc(.char, if (two) 2 else 1);
    const cs = a.chars();
    if (two) {
        const c = n - 0x10000;
        cs[0] = @intCast(0xD800 + (c >> 10));
        cs[1] = @intCast(0xDC00 + (c & 0x3FF));
    } else cs[0] = @intCast(n);
    return Value.fromObj(a);
}

/// Character/charCount: 2 for a supplementary code point, else 1.
fn charCharCount(args: []Value) E!Value {
    try arity(args, 1, 1, "Character/charCount");
    return Value.makeFix(if (try num.toLong(args[0]) >= 0x10000) 2 else 1);
}
/// Character/isValidCodePoint, isBmpCodePoint, isSupplementaryCodePoint:
/// where an int falls in Unicode's code space, as in Java.
fn codePointArg(args: []Value, name: []const u8) E!i64 {
    try arity(args, 1, 1, name);
    return num.toLong(args[0]);
}
fn charValidCodePoint(args: []Value) E!Value {
    const n = try codePointArg(args, "Character/isValidCodePoint");
    return Value.bool_(n >= 0 and n <= 0x10FFFF);
}
fn charBmpCodePoint(args: []Value) E!Value {
    const n = try codePointArg(args, "Character/isBmpCodePoint");
    return Value.bool_(n >= 0 and n <= 0xFFFF);
}
fn charSupplementaryCodePoint(args: []Value) E!Value {
    const n = try codePointArg(args, "Character/isSupplementaryCodePoint");
    return Value.bool_(n >= 0x10000 and n <= 0x10FFFF);
}
fn charUpper(args: []Value) E!Value {
    const c = try charArg(args, "Character/isUpperCase");
    return Value.bool_(c < 128 and std.ascii.isUpper(@intCast(c)));
}
fn charLower(args: []Value) E!Value {
    const c = try charArg(args, "Character/isLowerCase");
    return Value.bool_(c < 128 and std.ascii.isLower(@intCast(c)));
}
fn charToUpper(args: []Value) E!Value {
    const c = try charArg(args, "Character/toUpperCase");
    const u: u21 = if (c < 128) std.ascii.toUpper(@intCast(c)) else c;
    // A code point (an int) maps to an int, as Java's overload does.
    return if (args[0].isChar()) Value.makeChar(u) else Value.makeFix(u);
}
fn charToLower(args: []Value) E!Value {
    const c = try charArg(args, "Character/toLowerCase");
    const l: u21 = if (c < 128) std.ascii.toLower(@intCast(c)) else c;
    return if (args[0].isChar()) Value.makeChar(l) else Value.makeFix(l);
}
fn charDigitValue(args: []Value) E!Value {
    try arity(args, 2, 2, "Character/digit");
    const c = args[0].char();
    const radix: u8 = @intCast(try num.toLong(args[1]));
    if (c > 127) return Value.makeFix(-1);
    const d = std.fmt.charToDigit(@intCast(c), radix) catch return Value.makeFix(-1);
    return Value.makeFix(d);
}
fn charGetNumericValue(args: []Value) E!Value {
    const c = try charArg(args, "Character/getNumericValue");
    if (c > 127) return Value.makeFix(-1);
    const d = std.fmt.charToDigit(@intCast(c), 36) catch return Value.makeFix(-1);
    return Value.makeFix(d);
}

pub const entries = [_]Entry{
    .{ .name = "atom", .f = atomF },
    .{ .name = "swap!", .f = swapF },
    .{ .name = "swap-vals!", .f = swapVals },
    .{ .name = "reset!", .f = resetF },
    .{ .name = "reset-vals!", .f = resetVals },
    .{ .name = "compare-and-set!", .f = casF },
    .{ .name = "add-watch", .f = addWatch },
    .{ .name = "remove-watch", .f = removeWatch },
    .{ .name = "set-validator!", .f = setValidator },
    .{ .name = "get-validator", .f = getValidator },
    .{ .name = "volatile!", .f = volatileF },
    .{ .name = "vreset!", .f = vresetF },
    .{ .name = "volatile?", .f = volatileP },
    .{ .name = "delay*", .f = delayStar, .internal = true },
    .{ .name = "future-call", .f = futureCall },
    .{ .name = "future-cancel*", .f = futureCancel, .internal = true },
    .{ .name = "future-cancelled?*", .f = futureCancelled, .internal = true },
    .{ .name = "pending-future*", .f = pendingFuture, .internal = true },
    .{ .name = "promise", .f = promiseF },
    .{ .name = "deliver", .f = deliverF },
    .{ .name = "force", .f = forceF },
    .{ .name = "deref", .f = derefF },
    .{ .name = "delay?", .f = delayP },
    .{ .name = "future?", .f = futureP },
    .{ .name = "future-done?", .f = futureDone },
    .{ .name = "var-get", .f = varGet },
    .{ .name = "var-set", .f = varSet },
    .{ .name = "alter-var-root", .f = alterVarRoot },
    .{ .name = "bound?", .f = boundP },
    .{ .name = "thread-bound?", .f = threadBoundP },
    .{ .name = "find-var", .f = findVar },
    .{ .name = "resolve", .f = resolveF },
    .{ .name = "ns-resolve", .f = nsResolve },
    .{ .name = "intern", .f = internF },
    .{ .name = "set-macro*", .f = setMacro, .internal = true },
    .{ .name = "def-class*", .f = defClass, .internal = true },
    .{ .name = "sandbox-ns*", .f = sandboxNs, .internal = true },
    .{ .name = "set-dynamic*", .f = setDynamic, .internal = true },
    .{ .name = "push-thread-bindings", .f = pushBindings },
    .{ .name = "pop-thread-bindings", .f = popBindings },
    .{ .name = "get-thread-bindings", .f = getThreadBindings },
    .{ .name = "meta", .f = metaF },
    .{ .name = "with-meta", .f = withMetaF },
    .{ .name = "reset-meta!", .f = resetMeta },
    .{ .name = "the-ns", .f = theNsF },
    .{ .name = "find-ns", .f = findNsF },
    .{ .name = "create-ns", .f = createNs },
    .{ .name = "ns-name", .f = nsName },
    .{ .name = "all-ns", .f = allNs },
    .{ .name = "in-ns", .f = inNs },
    .{ .name = "ns-publics", .f = nsPublics },
    .{ .name = "ns-interns", .f = nsInterns },
    .{ .name = "ns-map", .f = nsMap },
    .{ .name = "ns-refers", .f = nsRefers },
    .{ .name = "ns-imports", .f = nsImports },
    .{ .name = "import*", .f = importStar },
    .{ .name = "ns-aliases", .f = nsAliases },
    .{ .name = "ns-unmap", .f = nsUnmap },
    .{ .name = "ns-unalias", .f = nsUnalias },
    .{ .name = "remove-ns", .f = removeNs },
    .{ .name = "alias", .f = aliasF },
    .{ .name = "refer*", .f = referStar, .internal = true },
    .{ .name = "require*", .f = requireStar, .internal = true },
    .{ .name = "load-file", .f = loadFileF },
    .{ .name = "load-string", .f = loadStringF },
    .{ .name = "read-string", .f = readStringF },
    .{ .name = "eval", .f = evalF },
    .{ .name = "macroexpand-1", .f = macroexpand1F },
    .{ .name = "macroexpand", .f = macroexpandF },
    .{ .name = "special-symbol?", .f = specialSymbolP },
    .{ .name = "slurp", .f = slurpF },
    .{ .name = "spit", .f = spitF },
    .{ .name = "system-getenv", .f = sysGetenv, .internal = true },
    .{ .name = "system-currentTimeMillis", .f = sysMillis, .internal = true },
    .{ .name = "system-nanoTime", .f = sysNanos, .internal = true },
    .{ .name = "system-exit", .f = sysExit, .internal = true },
    .{ .name = "system-getProperty", .f = sysProperty, .internal = true },
    .{ .name = "system-sleep", .f = sysSleep, .internal = true },
    .{ .name = "isatty*", .f = isattyF, .internal = true },
    .{ .name = "system-identityHashCode", .f = identityHash, .internal = true },
    .{ .name = "system-arraycopy", .f = arraycopy, .internal = true },
    .{ .name = "math-sqrt", .f = mathSqrt, .internal = true },
    .{ .name = "math-cbrt", .f = mathCbrt, .internal = true },
    .{ .name = "float-floatToIntBits", .f = floatToIntBits, .internal = true },
    .{ .name = "float-floatToRawIntBits", .f = floatToIntBits, .internal = true },
    .{ .name = "float-intBitsToFloat", .f = intBitsToFloat, .internal = true },
    .{ .name = "double-doubleToLongBits", .f = doubleToLongBits, .internal = true },
    .{ .name = "double-doubleToRawLongBits", .f = doubleToRawLongBits, .internal = true },
    .{ .name = "double-longBitsToDouble", .f = longBitsToDouble, .internal = true },
    .{ .name = "math-floor", .f = mathFloor, .internal = true },
    .{ .name = "math-ceil", .f = mathCeil, .internal = true },
    .{ .name = "math-round", .f = mathRound, .internal = true },
    .{ .name = "math-rint", .f = mathRint, .internal = true },
    .{ .name = "math-log", .f = mathLog, .internal = true },
    .{ .name = "math-log10", .f = mathLog10, .internal = true },
    .{ .name = "math-exp", .f = mathExp, .internal = true },
    .{ .name = "math-sin", .f = mathSin, .internal = true },
    .{ .name = "math-cos", .f = mathCos, .internal = true },
    .{ .name = "math-tan", .f = mathTan, .internal = true },
    .{ .name = "math-atan", .f = mathAtan, .internal = true },
    .{ .name = "math-pow", .f = mathPow, .internal = true },
    .{ .name = "math-atan2", .f = mathAtan2, .internal = true },
    .{ .name = "math-max", .f = mathMax, .internal = true },
    .{ .name = "math-min", .f = mathMin, .internal = true },
    .{ .name = "math-random", .f = mathRandom, .internal = true },
    .{ .name = "math-signum", .f = mathSignum, .internal = true },
    .{ .name = "math-floorDiv", .f = mathFloorDiv, .internal = true },
    .{ .name = "math-floorMod", .f = mathFloorMod, .internal = true },
    .{ .name = "parse-long*", .f = parseLongStar, .internal = true },
    .{ .name = "parse-double*", .f = parseDoubleStar, .internal = true },
    .{ .name = "parse-boolean*", .f = parseBooleanStar, .internal = true },
    .{ .name = "parse-long", .f = parseLong },
    .{ .name = "parse-double", .f = parseDouble },
    .{ .name = "parse-boolean", .f = parseBoolean },
    .{ .name = "NaN?", .f = nanP },
    .{ .name = "infinite?", .f = infiniteP },
    .{ .name = "char-isDigit", .f = charDigit, .internal = true },
    .{ .name = "int-toHexString", .f = intToHexString, .internal = true },
    .{ .name = "int-toString", .f = intToString, .internal = true },
    .{ .name = "long-toString", .f = longToString, .internal = true },
    .{ .name = "char-valueOf", .f = charValueOf, .internal = true },
    .{ .name = "int-toUnsignedLong", .f = intToUnsignedLong, .internal = true },
    .{ .name = "long-toHexString", .f = longToHexString, .internal = true },
    .{ .name = "long-bitCount", .f = longBitCount, .internal = true },
    .{ .name = "rt-reduceBigInt", .f = rtReduceBigInt, .internal = true },
    .{ .name = "bigint-of*", .f = bigintOf, .internal = true },
    .{ .name = "long-reverse", .f = longReverse, .internal = true },
    .{ .name = "long-reverseBytes", .f = longReverseBytes, .internal = true },
    .{ .name = "long-numberOfLeadingZeros", .f = longLeadingZeros, .internal = true },
    .{ .name = "long-numberOfTrailingZeros", .f = longTrailingZeros, .internal = true },
    .{ .name = "long-highestOneBit", .f = longHighestOneBit, .internal = true },
    .{ .name = "long-lowestOneBit", .f = longLowestOneBit, .internal = true },
    .{ .name = "long-rotateLeft", .f = longRotateLeft, .internal = true },
    .{ .name = "long-rotateRight", .f = longRotateRight, .internal = true },
    .{ .name = "math-scalb", .f = mathScalb, .internal = true },
    .{ .name = "math-getExponent", .f = mathGetExponent, .internal = true },
    .{ .name = "long-toUnsignedString", .f = longToUnsignedString, .internal = true },
    .{ .name = "ref-watches*", .f = refWatches, .internal = true },
    .{ .name = "char-toChars", .f = charToChars, .internal = true },
    .{ .name = "char-charCount", .f = charCharCount, .internal = true },
    .{ .name = "char-isValidCodePoint", .f = charValidCodePoint, .internal = true },
    .{ .name = "char-isBmpCodePoint", .f = charBmpCodePoint, .internal = true },
    .{ .name = "char-isSupplementaryCodePoint", .f = charSupplementaryCodePoint, .internal = true },
    .{ .name = "char-isLetter", .f = charLetter, .internal = true },
    .{ .name = "char-isLetterOrDigit", .f = charLetterOrDigit, .internal = true },
    .{ .name = "char-isWhitespace", .f = charWhitespace, .internal = true },
    .{ .name = "char-isUpperCase", .f = charUpper, .internal = true },
    .{ .name = "char-isLowerCase", .f = charLower, .internal = true },
    .{ .name = "char-toUpperCase", .f = charToUpper, .internal = true },
    .{ .name = "char-toLowerCase", .f = charToLower, .internal = true },
    .{ .name = "char-digit", .f = charDigitValue, .internal = true },
    .{ .name = "char-getNumericValue", .f = charGetNumericValue, .internal = true },
};
