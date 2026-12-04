//! The evaluator: analysed nodes run against a frame of slots on the
//! runtime's fixed value stack (eval.qnt: a CEK machine; here the
//! continuation is the native stack, bounded by limits.call_depth_max).
//! Calls evaluate their arguments straight into the callee's frame, so a
//! call to a fn of fixed arity copies nothing. Closures are flat: each fn
//! value holds the captured values it needs (eval.qnt: closures capture
//! environments that never change).
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const eq = @import("eq.zig");
const ns = @import("ns.zig");
const rt = @import("rt.zig");
const str = @import("str.zig");
const classes = @import("classes.zig");
const limits = @import("limits.zig");
const interop = @import("interop.zig");
const vm = @import("vm.zig");
const gc = @import("gc.zig");
const Value = value.Value;
const E = err.Error;

pub const Capture = union(enum) { local: u32, closed: u32 };

pub const Arity = struct {
    nparams: u32,
    variadic: bool,
    frame_size: u32,
    self_slot: ?u32,
    body: *Node,
    bc: ?*vm.Code = null,
    calls: u32 = 0,
    bc_failed: bool = false,
};

pub const FnProto = struct {
    fixed: []Arity,
    variadic: ?*Arity,
    name: Value,
    ns: *value.Namespace,
    file: Value = .nil,
    line: i32 = 0,
    col: i32 = 0,
    /// Set when def binds this fn to a var: arity errors then name the var.
    def_var: bool = false,
    /// A macro's fn: its first two parameters are &form and &env, which
    /// arity errors leave out.
    macro: bool = false,
};

/// SCI's class for an anonymous fn of one arity: fixed arities have ids
/// 1518 + n(n+7)/2 and variadic ones 1224 + n(n+9)/2 (bb 1.13's build).
pub fn sciArityId(nparams: u32, variadic: bool) u32 {
    if (variadic) return 1224 + nparams * (nparams + 9) / 2;
    return 1518 + nparams * (nparams + 7) / 2;
}

pub fn isMultiArity(p: *FnProto) bool {
    return p.fixed.len + @intFromBool(p.variadic != null) > 1;
}

/// The one arity of a single-arity fn.
pub fn soleArity(p: *FnProto) *Arity {
    std.debug.assert(!isMultiArity(p));
    if (p.variadic) |v| return v;
    return &p.fixed[0];
}

pub const Catch = struct { class: Value, slot: u32, body: *Node };

pub const KwIC = struct {
    shape: ?*value.Shape = null,
    idx: u16 = 0,
};

pub var host_ic_gen: u32 = 1;

pub const HostIC = struct {
    class: ?*value.Class = null,
    gen: u32 = 0,
    fn_val: Value = .nil,
    field_idx: i16 = -1,
};

pub const CaseEntry = struct {
    hash: u32,
    key: Value,
    body: *Node,
};

pub const CaseTable = struct {
    entries: []CaseEntry,
    mask: u32,
};

pub const Node = union(enum) {
    constant: Value,
    local: u32,
    closed: u32,
    var_ref: *value.Var,
    the_var: *value.Var,
    if_: struct { c: *Node, t: *Node, f: *Node },
    do_: []*Node,
    let_: struct { slots: []u32, inits: []*Node, body: *Node },
    loop_: struct { slots: []u32, inits: []*Node, body: *Node },
    recur: struct { slots: []u32, args: []*Node },
    fn_: struct { proto: *FnProto, captures: []Capture, meta: ?*Node },
    invoke: struct { f: *Node, args: []*Node },
    def: struct { v: *value.Var, init: ?*Node, meta: ?*Node },
    throw: *Node,
    try_: struct { body: *Node, catches: []Catch, finally: ?*Node },
    set_var: struct { v: *value.Var, val: *Node },
    vec_lit: []*Node,
    map_lit: []*Node,
    shape_map_lit: struct { shape: *value.Shape, vals: []*Node },
    set_lit: []*Node,
    with_meta: struct { expr: *Node, meta: *Node },
    case_: struct { expr: *Node, keys: []Value, bodies: []*Node, default: ?*Node, table: ?*CaseTable = null },
    host_call: struct { method: []const u8, kw: Value, target: *Node, args: []*Node, ic: *HostIC },
    kw_get: struct { kw: Value, coll: *Node, nf: ?*Node, ic: *KwIC },
    new_: struct { class: Value, args: []*Node },
    letfn: struct { slots: []u32, fns: []*Node, body: *Node },
    /// A call of a clojure.core primitive (+, <, inc, nil? ...) with its
    /// fixnum or identity case inline. orig is the native the var held at
    /// analysis; a rebound or redefined var takes the generic call.
    /// fast, when every operand is a local or a constant, computes the
    /// inline case for that op and those operand kinds (fast1For, fast2For).
    prim1: struct { op: PrimOp, v: *value.Var, orig: Value, a: *Node, fast: ?Fast1 = null },
    prim2: struct { op: PrimOp, v: *value.Var, orig: Value, a: *Node, b: *Node, fast: ?Fast2 = null },
    /// (loop [...] (if test (recur ...) other)), or with the branches the
    /// other way: the test and the recur run in one Zig loop.
    loop_if: *LoopIf,
};

pub const LoopIf = struct {
    slots: []u32,
    inits: []*Node,
    test_: *Node,
    recur_on_true: bool,
    rslots: []u32,
    rargs: []*Node,
    other: *Node,
};

/// Counts calls and loop turns; every 4096 the running fiber may yield its
/// time slice (lib_fiber.preempt), so a busy fiber does not starve one whose
/// child or socket is done, as bb's threads, which run in parallel, do not.
/// Never in the namespaces of the runtime's own concurrency and servers
/// (their host classes check, then act, assuming no switch between): a
/// slice that ends there waits for the next tick elsewhere.
var ticks: u32 = 0;
var slice_due = false;

const atomic_nss = [_][]const u8{ "fastbb.jdk", "fastbb.host", "fastbb.watch", "fastbb.net", "fastbb.nio", "fastbb.process", "org.httpkit.server", "org.httpkit.client", "babashka.nrepl.server" };

fn preemptible(cl: ?*value.Fn) bool {
    const f = cl orelse return true;
    const p: *FnProto = @ptrCast(@alignCast(f.proto));
    const n = ns.nsName(p.ns);
    for (atomic_nss) |a| if (std.mem.eql(u8, n, a)) return false;
    return true;
}

inline fn tick(cl: ?*value.Fn) E!void {
    ticks +%= 1;
    if (ticks & 0xfff == 0) slice_due = true;
    if (!slice_due) return;
    if (!preemptible(cl)) return;
    slice_due = false;
    try @import("lib_fiber.zig").preempt();
}

pub fn tickPub(cl: ?*value.Fn) E!void {
    return tick(cl);
}

pub fn tickForcePub(cl: ?*value.Fn) E!void {
    slice_due = true;
    if (!preemptible(cl)) return;
    slice_due = false;
    try @import("lib_fiber.zig").preempt();
}

pub fn derefVarPub(v: *value.Var) E!Value {
    const x = try deref(v);
    if (x == .unbound) return unboundValue(v);
    return x;
}

pub fn primSlowPub(v: *value.Var, args: []const Value) E!Value {
    return primSlow(v, args);
}

pub fn callAtPub(f: Value, base: u32, n: u32) E!Value {
    return callAt(f, base, n);
}

pub fn overflowPub() E {
    return overflow();
}

pub fn primOpOfVar(v: *value.Var) PrimOp {
    const name = ns.symName(Value.fromObj(v.sym));
    for (prims) |p| if (std.mem.eql(u8, p.name, name)) return p.op;
    return .eq;
}

noinline fn evLoopIf(x: *const LoopIf, fr: [*]Value, cl: ?*value.Fn) E!Value {
    for (x.slots, x.inits) |s, i| fr[s] = try ev(i, fr, cl);
    var tmp: [limits.recur_args_max]Value = undefined;
    std.debug.assert(x.rargs.len <= tmp.len);
    var iterations: u64 = 0;
    while (true) : (iterations += 1) {
        const c = (try opndL(x.test_, fr, cl)).truthy();
        if (c == x.recur_on_true) {
            for (x.rargs, 0..) |a, i| tmp[i] = try opndL(a, fr, cl);
            for (x.rslots, 0..) |s, i| fr[s] = tmp[i];
            try tick(cl);
            continue;
        }
        const r = try ev(x.other, fr, cl);
        if (r != .recur) return r;
    }
}

pub const PrimOp = enum(u8) { add, sub, mul, lt, gt, le, ge, num_eq, eq, identical, bit_and, bit_or, bit_xor, inc, dec, zero_p, pos_p, neg_p, nil_p, not_, some_p };

pub const Prim = struct { name: []const u8, op: PrimOp, nargs: u8 };

/// The primitives the analyser inlines, by clojure.core name and arity.
pub const prims = [_]Prim{
    .{ .name = "+", .op = .add, .nargs = 2 },           .{ .name = "-", .op = .sub, .nargs = 2 },
    .{ .name = "*", .op = .mul, .nargs = 2 },           .{ .name = "<", .op = .lt, .nargs = 2 },
    .{ .name = ">", .op = .gt, .nargs = 2 },            .{ .name = "<=", .op = .le, .nargs = 2 },
    .{ .name = ">=", .op = .ge, .nargs = 2 },           .{ .name = "==", .op = .num_eq, .nargs = 2 },
    .{ .name = "=", .op = .eq, .nargs = 2 },            .{ .name = "identical?", .op = .identical, .nargs = 2 },
    .{ .name = "bit-and", .op = .bit_and, .nargs = 2 }, .{ .name = "bit-or", .op = .bit_or, .nargs = 2 },
    .{ .name = "bit-xor", .op = .bit_xor, .nargs = 2 }, .{ .name = "inc", .op = .inc, .nargs = 1 },
    .{ .name = "dec", .op = .dec, .nargs = 1 },         .{ .name = "zero?", .op = .zero_p, .nargs = 1 },
    .{ .name = "pos?", .op = .pos_p, .nargs = 1 },      .{ .name = "neg?", .op = .neg_p, .nargs = 1 },
    .{ .name = "nil?", .op = .nil_p, .nargs = 1 },      .{ .name = "not", .op = .not_, .nargs = 1 },
    .{ .name = "some?", .op = .some_p, .nargs = 1 },
};

// ---------------------------------------------------------------- stacks

pub var stack: [*]Value = undefined;
/// The running value stack's capacity: the main one's value_stack_slots,
/// a fiber's memcap.sizes.fiber_value_slots.
pub var stack_slots: u32 = limits.value_stack_slots;
pub var stack_top: u32 = 0;
pub var depth: u32 = 0;
/// Active FnProto at each Clojure call depth, for zero-cost stack traces.
pub var call_frames: [limits.call_depth_max + 4]?*FnProto = @splat(null);
/// The lowest native stack address a call may start at: the running
/// stack's low end plus limits.stack_guard_bytes. A deeper call is a
/// StackOverflowError, so a stack sized down under a memory cap (memcap.zig)
/// costs depth, not a fault. lib_fiber sets it as it switches stacks.
pub var native_floor: usize = 0;

pub const Binding = struct { v: *value.Var, val: Value, frame: u32 };
var bindings: [limits.binding_stack_max]Binding = undefined;
pub var bindings_len: u32 = 0;
var binding_frame: u32 = 0;

/// What each fiber (lib_fiber.zig) has of its own here: its value stack,
/// call depth and dynamic bindings. The running fiber's bindings live in
/// the one static array, which the hot paths index directly; a switch
/// copies the live ones out to the fiber's own buffer and back.
pub const State = struct { stack: [*]Value, slots: u32, top: u32, depth: u32, bindings: [*]Binding, blen: u32, bframe: u32 };

pub fn saveState(buf: [*]Binding) State {
    @memcpy(buf[0..bindings_len], bindings[0..bindings_len]);
    return .{ .stack = stack, .slots = stack_slots, .top = stack_top, .depth = depth, .bindings = buf, .blen = bindings_len, .bframe = binding_frame };
}

pub fn loadState(s: State) void {
    std.debug.assert(s.top <= s.slots);
    stack = s.stack;
    stack_slots = s.slots;
    stack_top = s.top;
    depth = s.depth;
    @memcpy(bindings[0..s.blen], s.bindings[0..s.blen]);
    bindings_len = s.blen;
    binding_frame = s.bframe;
}

/// A new fiber's state over its own stacks, with the current bindings
/// when convey (a future's, as Clojure's binding conveyance), each var
/// counted as bound once more.
pub fn freshState(vstack: [*]Value, slots: u32, bs: [*]Binding, convey: bool) State {
    std.debug.assert(slots > limits.gc_stack_margin_slots);
    var n: u32 = 0;
    if (convey) {
        // Innermost binding of each var only, in one frame.
        var i = bindings_len;
        while (i > 0) {
            i -= 1;
            var seen = false;
            for (bs[0..n]) |b| if (b.v == bindings[i].v) {
                seen = true;
                break;
            };
            if (seen) continue;
            bs[n] = .{ .v = bindings[i].v, .val = bindings[i].val, .frame = 1 };
            bs[n].v.bound_count += 1;
            n += 1;
        }
    }
    return .{ .stack = vstack, .slots = slots, .top = 0, .depth = 0, .bindings = bs, .blen = n, .bframe = if (n > 0) 1 else 0 };
}

/// Drops every binding of the current fiber, as it ends.
pub fn dropBindings() void {
    while (bindings_len > 0) {
        bindings_len -= 1;
        bindings[bindings_len].v.bound_count -= 1;
    }
    binding_frame = 0;
}

pub fn init() !void {
    // Outside the heap, so the core image does not carry it.
    const len = @as(usize, limits.value_stack_slots) * 8;
    const p = try std.posix.mmap(null, len, .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .NORESERVE = true }, -1, 0);
    heap.noHugePages(p.ptr, len);
    stack = @ptrCast(@alignCast(p.ptr));
}

pub fn makeLong(i: i64) E!Value {
    return num.makeLong(i);
}

// ---------------------------------------------------------------- vars

pub inline fn deref(v: *value.Var) E!Value {
    if (v.bound_count > 0) {
        var i = bindings_len;
        while (i > 0) {
            i -= 1;
            if (bindings[i].v == v) return bindings[i].val;
        }
    }
    if (v.root == .unbound) return unboundVar(v);
    return v.root;
}

fn unboundVar(v: *value.Var) E!Value {
    // bb returns the unbound var's placeholder object; a call fails later.
    // Here deref of an unbound var is the error Clojure gives on call.
    _ = v;
    return .unbound;
}

/// push-thread-bindings: a map of var to value, one frame.
pub fn pushBindings(m: Value) E!void {
    binding_frame += 1;
    if (m == .nil) return;
    const kvs = try coll.mapKvs(m);
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) {
        if (!kvs[i].is(.var_)) return err.throwf(.ClassCastException, "binding target is not a var", .{});
        const v = kvs[i].as(value.Var);
        if (!v.dynamic) {
            var b = str.Builder{};
            try @import("printer.zig").prStr(&b, kvs[i], true);
            return err.throwf(.IllegalStateException, "Can't dynamically bind non-dynamic var {s}", .{b.slice()});
        }
        if (bindings_len == limits.binding_stack_max) return err.throwf(.StackOverflowError, "too many dynamic bindings (limits.binding_stack_max)", .{});
        bindings[bindings_len] = .{ .v = v, .val = kvs[i + 1], .frame = binding_frame };
        bindings_len += 1;
        v.bound_count += 1;
    }
}

pub fn popBindings() void {
    std.debug.assert(binding_frame > 0);
    while (bindings_len > 0 and bindings[bindings_len - 1].frame == binding_frame) {
        bindings_len -= 1;
        bindings[bindings_len].v.bound_count -= 1;
    }
    binding_frame -= 1;
}

/// set! of a dynamic var: the innermost binding, else an error.
pub fn setVar(v: *value.Var, x: Value) E!Value {
    var i = bindings_len;
    while (i > 0) {
        i -= 1;
        if (bindings[i].v == v) {
            bindings[i].val = x;
            return x;
        }
    }
    var b = str.Builder{};
    try @import("printer.zig").prStr(&b, Value.fromObj(v), true);
    return err.throwf(.IllegalStateException, "Can't change/establish root binding of {s} with set", .{b.slice()});
}

/// The bindings in effect, as a map (get-thread-bindings, bound-fn).
pub fn currentBindings() E!Value {
    var m = coll.empty_map;
    var i: u32 = 0;
    while (i < bindings_len) : (i += 1) m = try coll.mapAssoc(m, Value.fromObj(bindings[i].v), bindings[i].val);
    return m;
}

const Saved = struct { top: u32, depth: u32, blen: u32, bframe: u32 };

fn save() Saved {
    return .{ .top = stack_top, .depth = depth, .blen = bindings_len, .bframe = binding_frame };
}

/// Unwind to a saved point (unwind.qnt: catchRestoresBindings).
fn restore(s: Saved) void {
    stack_top = s.top;
    depth = s.depth;
    while (bindings_len > s.blen) {
        bindings_len -= 1;
        bindings[bindings_len].v.bound_count -= 1;
    }
    binding_frame = s.bframe;
    std.debug.assert(bindings_len == s.blen);
}

// ---------------------------------------------------------------- eval

/// A node's value with locals and constants read in place: most operands
/// are one or the other, and this saves the recursive call.
inline fn opnd(n: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    return switch (n.*) {
        .local => |i| fr[i],
        .constant => |v| v,
        // Primitives nest ((+ acc (bit-and i 255))): small frames of their
        // own instead of ev's.
        .prim1 => |*x| evPrim1(x, fr, cl),
        .prim2 => |*x| evPrim2(x, fr, cl),
        // Calls nest too ((assoc m (keyword (str ...)))): straight to the
        // call's own small frame.
        .invoke => |x| invokeNode(x.f, x.args, fr, cl),
        .kw_get => |x| evKwGet(x.kw, x.coll, x.nf, x.ic, fr, cl),
        else => ev(n, fr, cl),
    };
}

/// A local's or a constant's value, or null for anything else.
inline fn leafVal(n: *Node, fr: [*]Value) ?Value {
    return switch (n.*) {
        .local => |i| fr[i],
        .constant => |v| v,
        else => null,
    };
}

/// opnd that also computes a primitive of leaves in place ((inc i),
/// (< i n), (bit-and i 255)): the hot operands of loops. Used by the small
/// evaluators below, not by ev, whose frame it would grow.
/// True while every var of an inlined primitive (prims) holds the native it
/// held at boot and cannot be bound: then a prim node's inline case needs no
/// check of its var. varChanged clears it for good, and the images keep it.
pub var prims_intact: bool = true;

/// Called before a var's root is replaced or it is made dynamic.
pub fn varChanged(v: *value.Var) void {
    if (!prims_intact or v.ns != ns.core) return;
    const name = ns.symName(Value.fromObj(v.sym));
    for (prims) |p| if (std.mem.eql(u8, p.name, name)) {
        prims_intact = false;
        return;
    };
}

/// A prim node's var still holds the native the node was analysed with.
inline fn primOk(v: *value.Var, orig: Value) bool {
    return prims_intact or (v.root == orig and v.bound_count == 0);
}

inline fn opndL(n: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    switch (n.*) {
        .local => |i| return fr[i],
        .constant => |v| return v,
        .prim1 => |*x| {
            if (leafVal(x.a, fr)) |a| {
                if (primOk(x.v, x.orig)) {
                    if (prim1Fast(x.op, a)) |r| return r;
                }
            }
            return evPrim1(x, fr, cl);
        },
        .prim2 => |*x| {
            if (leafVal(x.a, fr)) |a| if (leafVal(x.b, fr)) |b| {
                if (primOk(x.v, x.orig)) {
                    if (prim2Fast(x.op, a, b)) |r| return r;
                }
            };
            return evPrim2(x, fr, cl);
        },
        else => return ev(n, fr, cl),
    }
}

/// opndL with a primitive of leaves through its node's fast handler: in
/// evPrim1 and evPrim2, where the inline case of every op would crowd the
/// frame.
inline fn opndF(n: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    switch (n.*) {
        .local => |i| return fr[i],
        .constant => |v| return v,
        .prim1 => |*x| {
            if (x.fast) |f| if (primOk(x.v, x.orig)) {
                if (f(x.a, fr)) |r| return r;
            };
            return evPrim1(x, fr, cl);
        },
        .prim2 => |*x| {
            if (x.fast) |f| if (primOk(x.v, x.orig)) {
                if (f(x.a, x.b, fr)) |r| return r;
            };
            return evPrim2(x, fr, cl);
        },
        else => return ev(n, fr, cl),
    }
}

const Prim1Node = @FieldType(Node, "prim1");
const Prim2Node = @FieldType(Node, "prim2");

noinline fn evPrim1(x: *const Prim1Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const a = try opndF(x.a, fr, cl);
    if (primOk(x.v, x.orig)) {
        if (prim1Fast(x.op, a)) |r| return r;
    }
    return primSlow(x.v, &.{a});
}

noinline fn evPrim2(x: *const Prim2Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const a = try opndF(x.a, fr, cl);
    const b = try opndF(x.b, fr, cl);
    if (primOk(x.v, x.orig)) {
        if (prim2Fast(x.op, a, b)) |r| return r;
    }
    return primSlow(x.v, &.{ a, b });
}

pub fn ev(n: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    switch (n.*) {
        .constant => |v| return v,
        .local => |i| return fr[i],
        .closed => |i| return cl.?.closed()[i],
        .var_ref => |v| {
            const x = try deref(v);
            if (x == .unbound) return unboundValue(v);
            return x;
        },
        .the_var => |v| return Value.fromObj(v),
        .if_ => |x| {
            if ((try opnd(x.c, fr, cl)).truthy()) return ev(x.t, fr, cl);
            return ev(x.f, fr, cl);
        },
        .do_ => |body| {
            std.debug.assert(body.len > 0);
            for (body[0 .. body.len - 1]) |b| _ = try ev(b, fr, cl);
            return ev(body[body.len - 1], fr, cl);
        },
        .let_ => |x| {
            for (x.slots, x.inits) |s, i| fr[s] = try opnd(i, fr, cl);
            return ev(x.body, fr, cl);
        },
        .loop_ => |x| {
            for (x.slots, x.inits) |s, i| fr[s] = try ev(i, fr, cl);
            var iterations: u64 = 0;
            while (true) : (iterations += 1) {
                try tick(cl);
                const r = try ev(x.body, fr, cl);
                if (r != .recur) return r;
            }
        },
        .recur => |x| return evRecur(x.slots, x.args, fr, cl),
        .fn_ => |x| return makeClosure(x.proto, x.captures, x.meta, fr, cl),
        .invoke => |x| return invokeNode(x.f, x.args, fr, cl),
        .def => |x| return evDef(x.v, x.init, x.meta, fr, cl),
        .throw => |x| return evThrow(try ev(x, fr, cl)),
        .try_ => |x| return evTry(x.body, x.catches, x.finally, fr, cl),
        .set_var => |x| return setVar(x.v, try ev(x.val, fr, cl)),
        .vec_lit => |items| return evVector(items, fr, cl),
        .map_lit => |items| return evMap(items, fr, cl),
        .shape_map_lit => |x| return evShapeMap(x.shape, x.vals, fr, cl),
        .set_lit => |items| return evSet(items, fr, cl),
        .with_meta => |x| return evWithMeta(x.expr, x.meta, fr, cl),
        .case_ => |x| return evCase(x.expr, x.keys, x.bodies, x.default, x.table, fr, cl),
        .host_call => |x| return evHostCall(x.method, x.kw, x.target, x.args, x.ic, fr, cl),
        .kw_get => |x| return evKwGet(x.kw, x.coll, x.nf, x.ic, fr, cl),
        .new_ => |x| return evNew(x.class, x.args, fr, cl),
        .prim1 => |*x| return evPrim1(x, fr, cl),
        .prim2 => |*x| return evPrim2(x, fr, cl),
        .letfn => |x| return evLetfn(x.slots, x.fns, x.body, fr, cl),
        .loop_if => |x| return evLoopIf(x, fr, cl),
    }
}

/// The inline case of a one-argument primitive, or null for the generic call.
inline fn prim1Fast(op: PrimOp, a: Value) ?Value {
    switch (op) {
        .nil_p => return Value.bool_(a == .nil),
        .some_p => return Value.bool_(a != .nil),
        .not_ => return Value.bool_(!a.truthy()),
        else => {},
    }
    if (!a.isFix()) return null;
    const x = a.fix();
    return switch (op) {
        .inc => if (x < value.fix_max) Value.makeFix(x + 1) else null,
        .dec => if (x > value.fix_min) Value.makeFix(x - 1) else null,
        .zero_p => Value.bool_(x == 0),
        .pos_p => Value.bool_(x > 0),
        .neg_p => Value.bool_(x < 0),
        else => null,
    };
}

/// The inline case of a two-argument primitive, or null for the generic call.
inline fn prim2Fast(op: PrimOp, a: Value, b: Value) ?Value {
    if (op == .identical) return Value.bool_(a == b);
    if (op == .eq and a == b and !a.isObj()) return .true;
    if (!a.isFix() or !b.isFix()) return cmpFloat(op, a, b);
    const x = a.fix();
    const y = b.fix();
    return switch (op) {
        .add => if (Value.fitsFix(x + y)) Value.makeFix(x + y) else null,
        .sub => if (Value.fitsFix(x - y)) Value.makeFix(x - y) else null,
        .mul => blk: {
            const m = @mulWithOverflow(x, y);
            break :blk if (m[1] == 0 and Value.fitsFix(m[0])) Value.makeFix(m[0]) else null;
        },
        .lt => Value.bool_(x < y),
        .gt => Value.bool_(x > y),
        .le => Value.bool_(x <= y),
        .ge => Value.bool_(x >= y),
        .num_eq, .eq => Value.bool_(x == y),
        .bit_and => Value.makeFix(x & y),
        .bit_or => Value.makeFix(x | y),
        .bit_xor => Value.makeFix(x ^ y),
        else => null,
    };
}

pub const Fast1 = *const fn (a: *const Node, fr: [*]Value) ?Value;
pub const Fast2 = *const fn (a: *const Node, b: *const Node, fr: [*]Value) ?Value;

const Leaf = enum { local, constant };

fn leafKind(n: *const Node) ?Leaf {
    return switch (n.*) {
        .local => .local,
        .constant => .constant,
        else => null,
    };
}

inline fn leafOf(comptime k: Leaf, n: *const Node, fr: [*]Value) Value {
    @setRuntimeSafety(false);
    return switch (k) {
        .local => fr[n.local],
        .constant => n.constant,
    };
}

const nops = @typeInfo(PrimOp).@"enum".field_names.len;

const fast1_table = blk: {
    @setEvalBranchQuota(100000);
    var t: [nops][2]Fast1 = undefined;
    for (0..nops) |o| for ([_]Leaf{ .local, .constant }, 0..) |ka, i| {
        t[o][i] = struct {
            fn f(a: *const Node, fr: [*]Value) ?Value {
                return prim1Fast(@fromBackingInt(@intCast(o)), leafOf(ka, a, fr));
            }
        }.f;
    };
    break :blk t;
};

const fast2_table = blk: {
    @setEvalBranchQuota(100000);
    var t: [nops][2][2]Fast2 = undefined;
    for (0..nops) |o| for ([_]Leaf{ .local, .constant }, 0..) |ka, i| for ([_]Leaf{ .local, .constant }, 0..) |kb, j| {
        t[o][i][j] = struct {
            fn f(a: *const Node, b: *const Node, fr: [*]Value) ?Value {
                return prim2Fast(@fromBackingInt(@intCast(o)), leafOf(ka, a, fr), leafOf(kb, b, fr));
            }
        }.f;
    };
    break :blk t;
};

/// The analyser's pick of a prim node's fast handler, or null when an
/// operand is not a leaf.
pub fn fast1For(op: PrimOp, a: *const Node) ?Fast1 {
    const ka = leafKind(a) orelse return null;
    return fast1_table[@backingInt(op)][@backingInt(ka)];
}

pub fn fast2For(op: PrimOp, a: *const Node, b: *const Node) ?Fast2 {
    const ka = leafKind(a) orelse return null;
    const kb = leafKind(b) orelse return null;
    return fast2_table[@backingInt(op)][@backingInt(ka)][@backingInt(kb)];
}

/// A comparison with a double on either side ((< x 1e15)): as doubles, the
/// long converted, as Clojure's Numbers compares them; NaN compares false.
inline fn cmpFloat(op: PrimOp, a: Value, b: Value) ?Value {
    switch (op) {
        .lt, .gt, .le, .ge => {},
        else => return null,
    }
    const x: f64 = if (a.isFix()) @floatFromInt(a.fix()) else if (a.is(.double)) a.as(value.Double).v else return null;
    const y: f64 = if (b.isFix()) @floatFromInt(b.fix()) else if (b.is(.double)) b.as(value.Double).v else return null;
    return switch (op) {
        .lt => Value.bool_(x < y),
        .gt => Value.bool_(x > y),
        .le => Value.bool_(x <= y),
        .ge => Value.bool_(x >= y),
        else => unreachable,
    };
}

noinline fn primSlow(v: *value.Var, args: []const Value) E!Value {
    const f = try deref(v);
    if (f == .unbound) return call(try unboundValue(v), args);
    return call(f, args);
}

noinline fn evThrow(v: Value) E!Value {
    if (!v.is(.exception)) {
        if (v == .nil) return err.throwf(.NullPointerException, "", .{});
        var b = str.Builder{};
        try @import("printer.zig").className(&b, v);
        return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Throwable", .{b.slice()});
    }
    return err.throwValue(v);
}

noinline fn evMap(items: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const edit = coll.newEdit();
    var m = if (items.len > 16) coll.empty_hash_map else coll.empty_map;
    var i: usize = 0;
    while (i < items.len) : (i += 2) {
        const k = try ev(items[i], fr, cl);
        const v = try ev(items[i + 1], fr, cl);
        if (try coll.mapFind(m, k) != null) return dupKey(k);
        m = try coll.mapAssocEdit(m, k, v, edit);
    }
    coll.sealEdit(m);
    return m;
}

noinline fn evShapeMap(shape: *value.Shape, vals: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    var tmp: [coll.array_map_entries_max]Value = undefined;
    for (vals, 0..) |v, i| tmp[i] = try opnd(v, fr, cl);
    return coll.shapeMap(shape, tmp[0..vals.len], .nil);
}

noinline fn evKwGet(kw: Value, coll_node: *Node, nf_node: ?*Node, ic: *KwIC, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const c = try opnd(coll_node, fr, cl);
    if (c.is(.shape_map)) {
        const sm = c.as(value.ShapeMap);
        if (sm.shape == ic.shape) return sm.vals()[ic.idx];
        if (try coll.shapeIndex(sm.shape, kw)) |idx| {
            ic.shape = sm.shape;
            ic.idx = @intCast(idx);
            return sm.vals()[idx];
        }
        return if (nf_node) |nf| opnd(nf, fr, cl) else .nil;
    }
    const nf: Value = if (nf_node) |n| try opnd(n, fr, cl) else .nil;
    return rt.get(c, kw, nf);
}

noinline fn evSet(items: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const edit = coll.newEdit();
    var s = coll.empty_set;
    for (items) |a| {
        const k = try ev(a, fr, cl);
        if (try coll.mapFind(s.as(value.HashSet).map, k) != null) return dupKey(k);
        s = try coll.setConjEdit(s, k, edit);
    }
    coll.sealEdit(s);
    return s;
}

noinline fn evWithMeta(expr: *Node, meta: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    return rt.withMeta(try ev(expr, fr, cl), try ev(meta, fr, cl));
}

noinline fn evCase(expr: *Node, keys: []Value, bodies: []*Node, default: ?*Node, table: ?*CaseTable, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const v = try ev(expr, fr, cl);
    if (table) |t| {
        const h = try eq.hasheq(v);
        var slot = h & t.mask;
        while (true) : (slot = (slot + 1) & t.mask) {
            const e = t.entries[slot];
            if (e.key == .unbound) break;
            if (e.hash == h and (e.key == v or try eq.equiv(e.key, v))) return ev(e.body, fr, cl);
        }
    } else {
        for (keys, bodies) |k, b| {
            if (k == v or try eq.equiv(k, v)) return ev(b, fr, cl);
        }
    }
    if (default) |d| return ev(d, fr, cl);
    var b = str.Builder{};
    try @import("printer.zig").prStr(&b, v, true);
    return err.throwf(.IllegalArgumentException, "No matching clause: {s}", .{b.slice()});
}

noinline fn evLetfn(slots: []u32, fns: []*Node, body: *Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    for (slots) |s| fr[s] = .nil;
    for (slots, fns) |s, f| fr[s] = try ev(f, fr, cl);
    // Refill captures now every name is bound, so the fns see each other.
    for (slots, fns) |s, f| {
        const fnv = fr[s].as(value.Fn);
        @import("gc.zig").writeBarrier(@intFromPtr(fnv));
        for (f.fn_.captures, 0..) |c, i| fnv.closed()[i] = switch (c) {
            .local => |k| fr[k],
            .closed => |k| cl.?.closed()[k],
        };
    }
    return ev(body, fr, cl);
}

// The cases of ev that need scratch arrays live in their own functions, so
// ev's frame stays small: ReleaseSafe fills undefined memory on every entry.

noinline fn evRecur(slots: []u32, args: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    if (args.len == 1) {
        fr[slots[0]] = try opnd(args[0], fr, cl);
        return .recur;
    }
    if (args.len == 2) {
        const a = try opnd(args[0], fr, cl);
        fr[slots[1]] = try opnd(args[1], fr, cl);
        fr[slots[0]] = a;
        return .recur;
    }
    var tmp: [limits.recur_args_max]Value = undefined;
    std.debug.assert(args.len <= tmp.len);
    for (args, 0..) |a, i| tmp[i] = try ev(a, fr, cl);
    for (slots, 0..) |s, i| fr[s] = tmp[i];
    return .recur;
}

noinline fn evVector(items: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    var tmp: [32]Value = undefined;
    if (items.len <= tmp.len) {
        for (items, 0..) |a, i| tmp[i] = try ev(a, fr, cl);
        return coll.vectorFrom(tmp[0..items.len]);
    }
    var v = coll.empty_vector;
    for (items) |a| v = try coll.vecConj(v, try ev(a, fr, cl));
    return v;
}

noinline fn evHostCall(method: []const u8, kw: Value, target_node: *Node, args: []*Node, ic: *HostIC, fr: [*]Value, cl: ?*value.Fn) E!Value {
    if (args.len > limits.host_args_inline) return evHostCallLong(method, target_node, args, fr, cl);
    const target = try opnd(target_node, fr, cl);
    var tmp: [limits.host_args_inline]Value = undefined;
    for (args, 0..) |a, i| tmp[i] = try opnd(a, fr, cl);
    if (target.is(.record)) {
        const r = target.as(value.Record);
        if (r.class == ic.class and ic.gen == host_ic_gen) {
            if (ic.field_idx >= 0 and args.len == 0) return r.fields()[@intCast(ic.field_idx)];
            if (ic.fn_val != .nil) return rt.callObjMethod(ic.fn_val, target, tmp[0..args.len]);
        } else if (r.class.kind != 2) {
            if (try rt.objMethodKw(target, kw)) |f| {
                ic.class = r.class;
                ic.gen = host_ic_gen;
                ic.fn_val = f;
                ic.field_idx = -1;
                return rt.callObjMethod(f, target, tmp[0..args.len]);
            }
            if (args.len == 0 and r.class.fields.is(.vector)) {
                const fname = if (method.len > 1 and method[0] == '-') method[1..] else method;
                const n = coll.vecCount(r.class.fields);
                var i: u32 = 0;
                while (i < n and i < r.len) : (i += 1) {
                    if (std.mem.eql(u8, ns.symName(coll.vecNth(r.class.fields, i)), fname)) {
                        ic.class = r.class;
                        ic.gen = host_ic_gen;
                        ic.fn_val = .nil;
                        ic.field_idx = @intCast(i);
                        return r.fields()[i];
                    }
                }
            }
        }
    }
    return interop.callMethod(target, method, tmp[0..args.len]);
}

noinline fn evHostCallLong(method: []const u8, target_node: *Node, args: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const target = try ev(target_node, fr, cl);
    var tmp: [limits.host_args_max]Value = undefined;
    std.debug.assert(args.len <= tmp.len);
    for (args, 0..) |a, i| tmp[i] = try ev(a, fr, cl);
    return interop.callMethod(target, method, tmp[0..args.len]);
}

noinline fn evNew(class: Value, args: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    if (args.len > limits.host_args_inline) return evNewLong(class, args, fr, cl);
    var tmp: [limits.host_args_inline]Value = undefined;
    for (args, 0..) |a, i| tmp[i] = try ev(a, fr, cl);
    return interop.construct(class, tmp[0..args.len]);
}

noinline fn evNewLong(class: Value, args: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    var tmp: [limits.host_args_max]Value = undefined;
    std.debug.assert(args.len <= tmp.len);
    for (args, 0..) |a, i| tmp[i] = try ev(a, fr, cl);
    return interop.construct(class, tmp[0..args.len]);
}

noinline fn dupKey(k: Value) E!Value {
    var b = str.Builder{};
    try @import("printer.zig").prStr(&b, k, true);
    return err.throwf(.IllegalArgumentException, "Duplicate key: {s}", .{b.slice()});
}

/// The value of an unbound var, which prints as Unbound and fails on call.
fn unboundValue(v: *value.Var) E!Value {
    return rt.unboundMarker(v);
}

noinline fn makeClosure(proto: *FnProto, caps: []Capture, meta: ?*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const f = try heap.alloc(value.Fn, caps.len * 8);
    f.proto = proto;
    f.meta = .nil;
    f.len = @intCast(caps.len);
    const out = f.closed();
    for (caps, 0..) |c, i| out[i] = switch (c) {
        .local => |k| fr[k],
        .closed => |k| cl.?.closed()[k],
    };
    if (meta) |m| {
        f.meta = try ev(m, fr, cl);
        @import("gc.zig").writeBarrier(@intFromPtr(f));
    }
    return Value.fromObj(f);
}

/// def: the symbol's metadata, evaluated, with :name and :ns, becomes the
/// var's; then the root.
noinline fn evDef(v: *value.Var, init_: ?*Node, meta_node: ?*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    varChanged(v);
    var meta = if (meta_node) |m| try ev(m, fr, cl) else coll.empty_map;
    if (meta == .nil) meta = coll.empty_map;
    // As in Clojure, a def replaces the flags with its metadata's, so
    // (declare f) after (defn- f ...) makes f public again.
    v.dynamic = if (try coll.mapFind(meta, try ns.kw("dynamic"))) |p| p.*.truthy() else false;
    v.private = if (try coll.mapFind(meta, try ns.kw("private"))) |p| p.*.truthy() else false;
    // In a sci.core sandbox, metadata (even computed) cannot make a macro.
    v.macro = if (ns.data(v.ns).sandbox) false else if (try coll.mapFind(meta, try ns.kw("macro"))) |p| p.*.truthy() else false;
    // bb's order: the symbol's metadata, :line and :column, :ns, :name,
    // then :file (an array map keeps insertion order).
    const file_kw = try ns.kw("file");
    const file = if (try coll.mapFind(meta, file_kw)) |p| p.* else Value.unbound;
    if (file != .unbound) meta = try coll.mapDissoc(meta, file_kw);
    meta = try coll.mapAssoc(meta, try ns.kw("ns"), Value.fromObj(v.ns));
    meta = try coll.mapAssoc(meta, try ns.kw("name"), Value.fromObj(v.sym));
    if (file != .unbound) meta = try coll.mapAssoc(meta, file_kw, file);
    v.meta = meta;
    @import("gc.zig").writeBarrier(@intFromPtr(v));
    if (init_) |i| {
        const x = try ev(i, fr, cl);
        v.root = x;
        @import("gc.zig").writeBarrier(@intFromPtr(v));
        if (x.is(.fn_)) {
            const p: *FnProto = @ptrCast(@alignCast(x.as(value.Fn).proto));
            if (p.name == .nil) p.name = v.sym.name;
            p.def_var = true;
        }
    }
    return Value.fromObj(v);
}

fn classMatches(c: Value, ex: Value) bool {
    if (c == .nil) return true; // catch :default and Throwable
    const cls = c.as(value.Class);
    const exc = if (ex.is(.exception)) ex.as(value.Exception).class else return cls == classes.get(.Throwable) or cls == classes.get(.Object);
    return classes.isa(exc, cls);
}

noinline fn evTry(body: *Node, catches: []Catch, finally: ?*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    const saved = save();
    var result: E!Value = undefined;
    if (ev(body, fr, cl)) |v| {
        result = v;
    } else |e| {
        result = e;
        const ex = err.thrown;
        restore(saved);
        for (catches) |c| {
            if (classMatches(c.class, ex)) {
                fr[c.slot] = ex;
                result = ev(c.body, fr, cl);
                break;
            }
        }
    }
    if (finally) |f| {
        const pending = err.thrown;
        const fsaved = save();
        _ = ev(f, fr, cl) catch |e| {
            restore(fsaved);
            return e;
        };
        err.thrown = pending;
    }
    return result;
}

// ---------------------------------------------------------------- calls

fn overflow() E {
    return err.throwf(.StackOverflowError, "", .{});
}

/// An argument's value into its value stack slot: the result passes
/// through this frame, which is gone when the call runs, not through
/// invokeNode's, which stays for as long as the call does and would keep a
/// lazy seq's head reachable by the collector's stack scan.
noinline fn argInto(a: *Node, fr: [*]Value, cl: ?*value.Fn, dst: *Value) E!void {
    dst.* = try opnd(a, fr, cl);
}

noinline fn invokeNode(fnode: *Node, args: []*Node, fr: [*]Value, cl: ?*value.Fn) E!Value {
    // Most heads are a var with a root and no binding: read it in place.
    const f = switch (fnode.*) {
        .var_ref => |v| if (v.bound_count == 0 and v.root != .unbound) v.root else try ev(fnode, fr, cl),
        .local => |i| fr[i],
        else => try ev(fnode, fr, cl),
    };
    const base = stack_top;
    defer stack_top = base;
    if (base + args.len + 1 >= stack_slots) return overflow();
    for (args, 0..) |a, i| {
        stack_top = base + @as(u32, @intCast(i));
        try argInto(a, fr, cl, &stack[base + i]);
    }
    stack_top = base + @as(u32, @intCast(args.len));
    return callAt(f, base, @intCast(args.len));
}

/// Call f with the n arguments at stack[base..]; stack_top is base + n.
fn callAt(f: Value, base: u32, n: u32) E!Value {
    if (f.is(.fn_)) return invokeFn(f.as(value.Fn), base, n);
    if (f.is(.native)) {
        const nf = f.as(value.Native);
        return nf.f()(stack[base .. base + n]);
    }
    return rt.invokeOther(f, stack[base .. base + n]);
}

pub fn arityError(f: *value.Fn, n: u32) E {
    const p: *FnProto = @ptrCast(@alignCast(f.proto));
    const name: []const u8 = if (p.name != .nil) p.name.as(value.Str).bytes() else "";
    if (isMultiArity(p)) return err.throwf(.Exception, "Cannot call {s} with {d} arguments", .{ name, if (p.macro and n >= 2) n - 2 else n });
    if (p.def_var) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: {s}/{s}", .{ n, ns.nsName(p.ns), name });
    const a = soleArity(p);
    return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: sci.impl.fns/fun/arity-{d}--{d}", .{ n, a.nparams, sciArityId(a.nparams, a.variadic) });
}

fn invokeFn(f: *value.Fn, base: u32, n: u32) E!Value {
    const p: *FnProto = @ptrCast(@alignCast(f.proto));
    var ar: *Arity = undefined;
    found: {
        for (p.fixed) |*a| if (a.nparams == n) {
            ar = a;
            break :found;
        };
        if (p.variadic) |v| if (n >= v.nparams) {
            ar = v;
            break :found;
        };
        return arityError(f, n);
    }
    if (ar.variadic) {
        // Pack the rest into a seq in the rest slot.
        const rest_items = stack[base + ar.nparams .. base + n];
        stack[base + ar.nparams] = try seq.arrSeqCopy(rest_items);
    }
    return runArity(f, ar, base);
}

fn runArity(f: *value.Fn, ar: *Arity, base: u32) E!Value {
    if (ar.bc == null and !ar.bc_failed and (gc.enabled() or heap.arena)) {
        ar.calls +%= 1;
        if ((ar.calls == 1 and vm.hasLoop(ar.body)) or ar.calls == 16) {
            if (vm.worthCompiling(ar.body, ar.self_slot)) {
                if (vm.compileArity(ar)) |c| {
                    ar.bc = c;
                } else {
                    ar.bc_failed = true;
                }
            } else {
                ar.bc_failed = true;
            }
        }
    }
    if (ar.bc) |code| {
        if (base + code.frame_size >= stack_slots) return overflow();
        depth += 1;
        defer depth -= 1;
        if (depth > limits.call_depth_max) return overflow();
        call_frames[depth - 1] = @ptrCast(@alignCast(f.proto));
        if (depth % 32 == 0 and @frameAddress() < native_floor) return overflow();
        stack_top = base + code.frame_size;
        const fr = stack + base;
        if (ar.self_slot) |s| fr[s] = Value.fromObj(f);
        try tick(f);
        return vm.exec(code, fr, f);
    }
    if (base + ar.frame_size >= stack_slots) return overflow();
    depth += 1;
    defer depth -= 1;
    if (depth > limits.call_depth_max) return overflow();
    call_frames[depth - 1] = @ptrCast(@alignCast(f.proto));
    // Every 32nd level: 32 calls take well under the 1 MB guard below the
    // floor, and the test rides on depth, already in a register.
    if (depth % 32 == 0 and @frameAddress() < native_floor) return overflow();
    stack_top = base + ar.frame_size;
    const fr = stack + base;
    if (ar.self_slot) |s| fr[s] = Value.fromObj(f);
    var iterations: u64 = 0;
    while (true) : (iterations += 1) {
        try tick(f);
        const r = try ev(ar.body, fr, f);
        if (r != .recur) return r;
    }
}

/// Call any invokable with args (from Zig: natives, the seq library).
pub fn call(f: Value, args: []const Value) E!Value {
    const base = stack_top;
    defer stack_top = base;
    if (base + args.len + 1 >= stack_slots) return overflow();
    @memcpy(stack[base .. base + args.len], args);
    stack_top = base + @as(u32, @intCast(args.len));
    return callAt(f, base, @intCast(args.len));
}

/// apply: fixed args then a seq of the rest. A variadic fn gets the seq
/// itself as its rest, so (apply f (range)) stays lazy.
/// apply's wide case, kept out of line so it does not grow apply's frame.
noinline fn applyNativeWide(f: Value, fixed: []const Value, items: []Value) E!Value {
    const total = fixed.len + items.len;
    if (fixed.len == 0) return f.as(value.Native).f()(items);
    const all: [*]Value = @ptrCast(@alignCast(try heap.bytes(total * 8)));
    @memcpy(all[0..fixed.len], fixed);
    @memcpy(all[fixed.len..total], items);
    return f.as(value.Native).f()(all[0..total]);
}

pub fn apply(f: Value, fixed: []const Value, more: Value) E!Value {
    if (f.is(.fn_)) {
        const fnv = f.as(value.Fn);
        const p: *FnProto = @ptrCast(@alignCast(fnv.proto));
        if (p.variadic) |v| {
            // Take only as many as the fixed arities could use.
            var max_fixed: u32 = 0;
            for (p.fixed) |a| max_fixed = @max(max_fixed, a.nparams);
            const need = @max(v.nparams, max_fixed + 1);
            const base = stack_top;
            defer stack_top = base;
            if (base + need + fixed.len + 2 >= stack_slots) return overflow();
            @memcpy(stack[base .. base + fixed.len], fixed);
            var n: u32 = @intCast(fixed.len);
            // The slots below stack_top are the collector's roots, so each
            // is counted before the next step can allocate.
            stack_top = base + n;
            var s = try seq.seq(more);
            while (n < need and s != .nil) : (n += 1) {
                const x = try seq.first(s);
                stack[base + n] = x;
                stack_top = base + n + 1;
                s = try seq.next(s);
            }
            stack_top = base + n;
            if (s == .nil or n < v.nparams) return callAt(f, base, n);
            // More than any fixed arity: the variadic arity, rest unrealised.
            const ar = v;
            const rest_start = ar.nparams;
            const extra = try seq.arrSeqCopy(stack[base + rest_start .. base + n]);
            stack[base + rest_start] = if (extra == .nil) s else try rt.concatLazy(extra, s);
            return runArity(fnv, ar, base);
        }
    }
    const items = try seq.toSlice(more);
    const total = fixed.len + items.len;
    // Past the value stack's share for one call, a native (str, +, max)
    // takes its arguments where they are, as Clojure's apply does. Every
    // one stays reachable through more, an argument of this apply.
    if (total > limits.call_args_max and f.is(.native)) return applyNativeWide(f, fixed, items);
    const base = stack_top;
    defer stack_top = base;
    if (total > limits.call_args_max or base + total + 1 >= stack_slots) return overflow();
    @memcpy(stack[base .. base + fixed.len], fixed);
    @memcpy(stack[base + fixed.len .. base + total], items);
    stack_top = base + @as(u32, @intCast(total));
    return callAt(f, base, @intCast(total));
}

/// Evaluate a node at top level, in a fresh frame.
pub fn evalTop(n: *Node, frame_size: u32) E!Value {
    const base = stack_top;
    defer stack_top = base;
    if ((gc.enabled() or heap.arena) and vm.hasLoop(n)) {
        if (vm.compileTop(n, frame_size)) |code| {
            if (base + code.frame_size + 1 >= stack_slots) return overflow();
            stack_top = base + code.frame_size;
            return vm.exec(code, stack + base, null);
        }
    }
    if (base + frame_size + 1 >= stack_slots) return overflow();
    stack_top = base + frame_size;
    const r = try ev(n, stack + base, null);
    std.debug.assert(r != .recur);
    return r;
}

/// The value stack's live slots and a margin past them, for the collector.
pub fn liveSlots() []const Value {
    const n = @min(@as(usize, stack_top) + limits.gc_stack_margin_slots, stack_slots);
    return stack[0..n];
}

pub fn callDepth() u32 {
    return depth;
}

/// Snapshot the top active Clojure call frames (innermost first) as a vector of
/// {:ns :name :file :line :col} maps, for Exception.trace and stack traces.
pub fn captureTrace() E!Value {
    const d = @min(depth, limits.call_depth_max);
    if (d == 0) return coll.empty_vector;
    const max_frames: usize = @min(d, 32);
    var out: [32]Value = undefined;
    var n: usize = 0;
    const kw_ns = try ns.kw("ns");
    const kw_name = try ns.kw("name");
    const kw_file = try ns.kw("file");
    const kw_line = try ns.kw("line");
    const kw_col = try ns.kw("col");
    const shape = try coll.makeShape(&.{ kw_ns, kw_name, kw_file, kw_line, kw_col });
    var i: usize = d;
    while (i > 0 and n < max_frames) {
        i -= 1;
        const p = call_frames[i] orelse continue;
        const nsv = try str.fromBytes(ns.nsName(p.ns));
        const nmv = if (p.name != .nil) p.name else try str.fromBytes("fn");
        const fv = if (p.file != .nil) p.file else try str.fromBytes("NO_SOURCE_PATH");
        out[n] = try coll.shapeMap(shape, &.{ nsv, nmv, fv, Value.makeFix(p.line), Value.makeFix(p.col) }, .nil);
        n += 1;
    }
    return coll.vectorFrom(out[0..n]);
}
