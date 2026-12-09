//! Register bytecode compiler and tail-call threaded VM.
//!
//! Compiles analysed eval.Node trees into fixed-width 64-bit register
//! instructions targeting the same frame slots on eval.stack. Handlers use
//! @call(.always_tail, ...) with a plain Value return (Value.thrown on error),
//! so LLVM emits direct indirect jumps (br xN) with zero C-stack growth.
//! Hot or looping Code objects are further compiled to native ARM64 by jit.zig.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const trace = @import("trace");
const err = @import("err.zig");
const coll = @import("coll.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const jit = @import("jit.zig");
const Value = value.Value;
const E = err.Error;
const Node = eval.Node;

pub const Op = enum(u8) {
    ret,
    mov,
    load_const,
    load_closed,
    load_var,
    load_the_var,
    clear_reg,

    add_rr,
    sub_rr,
    mul_rr,
    add_ri,
    sub_ri,
    bit_and_rr,
    bit_or_rr,
    bit_xor_rr,
    bit_and_ri,
    inc_r,
    dec_r,

    zero_p,
    pos_p,
    neg_p,
    nil_p,
    some_p,
    not_r,

    lt_rr,
    le_rr,
    gt_rr,
    ge_rr,
    eq_rr,
    num_eq_rr,
    identical_rr,

    jmp,
    tick_jmp,
    jmp_false,
    jmp_true,
    jmp_lt_rr,
    jmp_le_rr,
    jmp_gt_rr,
    jmp_ge_rr,
    jmp_lt_rk,
    jmp_le_rk,
    jmp_gt_rk,
    jmp_ge_rk,

    kw_get_ic,
    shape_map,
    call_var,
    call_var1,
    call_self1,
    call_reg,
    eval_node,
};

pub const Inst = packed struct(u64) {
    op: Op,
    a: u8 = 0,
    b: u8 = 0,
    c: u8 = 0,
    d: i32 = 0,
};

pub const Code = struct {
    insns: []const Inst,
    consts: []const Value,
    vars: []const *value.Var,
    nodes: []const *Node,
    shapes: []const *value.Shape,
    frame_size: u32,
    base_regs: u32,
    nparams: u32,
    variadic: bool,
    self_slot: ?u32,
    has_loop: bool,
    has_self_var_call: bool,
    calls: u32 = 0,
    jit_fn: ?jit.JitFn = null,
    jit_gen: u32 = 0,
    jit_failed: bool = false,
};

// ---------------------------------------------------------------- compiler

const max_insns = 4096;
const max_consts = 512;
const max_vars = 256;
const max_nodes = 256;
const max_shapes = 128;
const max_regs = 250;

const LoopTarget = struct {
    pc: u32,
};

const Compiler = struct {
    insns: [max_insns]Inst = undefined,
    insns_len: u32 = 0,
    consts: [max_consts]Value = undefined,
    consts_len: u32 = 0,
    vars: [max_vars]*value.Var = undefined,
    vars_len: u32 = 0,
    nodes: [max_nodes]*Node = undefined,
    nodes_len: u32 = 0,
    shapes: [max_shapes]*value.Shape = undefined,
    shapes_len: u32 = 0,

    base_regs: u32,
    max_reg_used: u32,
    self_slot: ?u32 = null,
    loops: [16]LoopTarget = undefined,
    loops_len: u32 = 0,
    has_loop: bool = false,
    has_self_var_call: bool = false,
    failed: bool = false,

    fn emit(self: *Compiler, inst: Inst) u32 {
        if (self.insns_len >= max_insns) {
            self.failed = true;
            return 0;
        }
        const idx = self.insns_len;
        self.insns[idx] = inst;
        self.insns_len += 1;
        return idx;
    }

    fn patch(self: *Compiler, at: u32, target: u32) void {
        if (self.failed) return;
        self.insns[at].d = @as(i32, @intCast(target)) - @as(i32, @intCast(at));
    }

    fn addConst(self: *Compiler, v: Value) u32 {
        for (self.consts[0..self.consts_len], 0..) |c, i| {
            if (c == v) return @intCast(i);
        }
        if (self.consts_len >= max_consts) {
            self.failed = true;
            return 0;
        }
        const idx = self.consts_len;
        self.consts[idx] = v;
        self.consts_len += 1;
        return idx;
    }

    fn addVar(self: *Compiler, v: *value.Var) u32 {
        for (self.vars[0..self.vars_len], 0..) |x, i| {
            if (x == v) return @intCast(i);
        }
        if (self.vars_len >= max_vars) {
            self.failed = true;
            return 0;
        }
        const idx = self.vars_len;
        self.vars[idx] = v;
        self.vars_len += 1;
        return idx;
    }

    fn addNode(self: *Compiler, n: *Node) u32 {
        if (self.nodes_len >= max_nodes) {
            self.failed = true;
            return 0;
        }
        const idx = self.nodes_len;
        self.nodes[idx] = n;
        self.nodes_len += 1;
        return idx;
    }

    fn addShape(self: *Compiler, s: *value.Shape) u32 {
        for (self.shapes[0..self.shapes_len], 0..) |x, i| {
            if (x == s) return @intCast(i);
        }
        if (self.shapes_len >= max_shapes) {
            self.failed = true;
            return 0;
        }
        const idx = self.shapes_len;
        self.shapes[idx] = s;
        self.shapes_len += 1;
        return idx;
    }

    fn allocTemp(self: *Compiler, top: *u32) u8 {
        const r = top.*;
        if (r >= max_regs) {
            self.failed = true;
            return 0;
        }
        top.* = r + 1;
        if (top.* > self.max_reg_used) self.max_reg_used = top.*;
        return @intCast(r);
    }

    fn reserveTemps(self: *Compiler, top: *u32, n: u32) u8 {
        const r = top.*;
        if (r + n >= max_regs) {
            self.failed = true;
            return 0;
        }
        top.* = r + n;
        if (top.* > self.max_reg_used) self.max_reg_used = top.*;
        return @intCast(r);
    }

    /// Evaluate n into a register: if it's already a local slot, return it
    /// without emitting a copy; otherwise evaluate into a fresh temporary.
    fn compileToReg(self: *Compiler, n: *Node, top: *u32) u8 {
        if (n.* == .local) {
            const s = n.local;
            if (s < max_regs) return @intCast(s);
            self.failed = true;
            return 0;
        }
        const t = self.allocTemp(top);
        self.compileExpr(n, t, top.*, false);
        return t;
    }

    fn compileExpr(self: *Compiler, n: *Node, dst: u8, temp_top: u32, tail: bool) void {
        if (self.failed) return;
        var top = temp_top;
        switch (n.*) {
            .constant => |v| {
                const ci = self.addConst(v);
                _ = self.emit(.{ .op = .load_const, .a = dst, .d = @intCast(ci) });
            },
            .local => |s| {
                if (s >= max_regs) {
                    self.failed = true;
                    return;
                }
                if (s != dst) _ = self.emit(.{ .op = .mov, .a = dst, .b = @intCast(s) });
            },
            .closed => |i| {
                if (i >= 256) {
                    self.failed = true;
                    return;
                }
                _ = self.emit(.{ .op = .load_closed, .a = dst, .b = @intCast(i) });
            },
            .var_ref => |v| {
                const vi = self.addVar(v);
                _ = self.emit(.{ .op = .load_var, .a = dst, .d = @intCast(vi) });
            },
            .the_var => |v| {
                const vi = self.addVar(v);
                _ = self.emit(.{ .op = .load_the_var, .a = dst, .d = @intCast(vi) });
            },
            .do_ => |body| {
                for (body[0 .. body.len - 1]) |b| {
                    var t = top;
                    const discard = self.allocTemp(&t);
                    self.compileExpr(b, discard, t, false);
                }
                self.compileExpr(body[body.len - 1], dst, top, tail);
            },
            .let_ => |x| {
                for (x.slots, x.inits) |s, init_n| {
                    if (s >= max_regs) {
                        self.failed = true;
                        return;
                    }
                    self.compileExpr(init_n, @intCast(s), top, false);
                }
                self.compileExpr(x.body, dst, top, tail);
            },
            .if_ => |x| self.compileIf(x.c, x.t, x.f, dst, top, tail),
            .loop_ => |x| {
                self.has_loop = true;
                for (x.slots, x.inits) |s, init_n| {
                    if (s >= max_regs) {
                        self.failed = true;
                        return;
                    }
                    self.compileExpr(init_n, @intCast(s), top, false);
                }
                if (self.loops_len >= self.loops.len) {
                    self.failed = true;
                    return;
                }
                const target = self.insns_len;
                self.loops[self.loops_len] = .{ .pc = target };
                self.loops_len += 1;
                self.compileExpr(x.body, dst, top, true);
                self.loops_len -= 1;
            },
            .loop_if => |x| {
                self.has_loop = true;
                for (x.slots, x.inits) |s, init_n| {
                    if (s >= max_regs) {
                        self.failed = true;
                        return;
                    }
                    self.compileExpr(init_n, @intCast(s), top, false);
                }
                if (self.loops_len >= self.loops.len) {
                    self.failed = true;
                    return;
                }
                const target = self.insns_len;
                self.loops[self.loops_len] = .{ .pc = target };
                self.loops_len += 1;

                // Jump to `other` when test != recur_on_true; else run recur inline.
                const j_other = self.emitBranch(x.test_, x.recur_on_true, top);
                self.compileRecur(x.rslots, x.rargs, top);
                self.patch(j_other, self.insns_len);
                self.compileExpr(x.other, dst, top, true);
                self.loops_len -= 1;
            },
            .recur => |x| {
                if (!tail) {
                    self.failed = true;
                    return;
                }
                self.compileRecur(x.slots, x.args, top);
            },
            .prim1 => |*x| {
                const rb = self.compileToReg(x.a, &top);
                const vi = self.addVar(x.v);
                const op: Op = switch (x.op) {
                    .inc => .inc_r,
                    .dec => .dec_r,
                    .zero_p => .zero_p,
                    .pos_p => .pos_p,
                    .neg_p => .neg_p,
                    .nil_p => .nil_p,
                    .some_p => .some_p,
                    .not_ => .not_r,
                    else => {
                        self.failed = true;
                        return;
                    },
                };
                _ = self.emit(.{ .op = op, .a = dst, .b = rb, .d = @intCast(vi) });
            },
            .prim2 => |*x| {
                const vi = self.addVar(x.v);
                // Immediate RHS fast forms: (+ x 1), (- x 2), (bit-and x 255)
                if (x.b.* == .constant and x.b.constant.isFix()) {
                    const imm = x.b.constant.fix();
                    if (imm >= std.math.minInt(i32) and imm <= std.math.maxInt(i32) and vi < 256) {
                        switch (x.op) {
                            .add => {
                                const rb = self.compileToReg(x.a, &top);
                                _ = self.emit(.{ .op = .add_ri, .a = dst, .b = rb, .c = @intCast(vi), .d = @intCast(imm) });
                                return;
                            },
                            .sub => {
                                const rb = self.compileToReg(x.a, &top);
                                _ = self.emit(.{ .op = .sub_ri, .a = dst, .b = rb, .c = @intCast(vi), .d = @intCast(imm) });
                                return;
                            },
                            .bit_and => {
                                const rb = self.compileToReg(x.a, &top);
                                _ = self.emit(.{ .op = .bit_and_ri, .a = dst, .b = rb, .c = @intCast(vi), .d = @intCast(imm) });
                                return;
                            },
                            else => {},
                        }
                    }
                }
                const rb = self.compileToReg(x.a, &top);
                const rc = self.compileToReg(x.b, &top);
                const op: Op = switch (x.op) {
                    .add => .add_rr,
                    .sub => .sub_rr,
                    .mul => .mul_rr,
                    .lt => .lt_rr,
                    .le => .le_rr,
                    .gt => .gt_rr,
                    .ge => .ge_rr,
                    .eq => .eq_rr,
                    .num_eq => .num_eq_rr,
                    .identical => .identical_rr,
                    .bit_and => .bit_and_rr,
                    .bit_or => .bit_or_rr,
                    .bit_xor => .bit_xor_rr,
                    else => {
                        self.failed = true;
                        return;
                    },
                };
                _ = self.emit(.{ .op = op, .a = dst, .b = rb, .c = rc, .d = @intCast(vi) });
            },
            .kw_get => |x| {
                const rc = self.compileToReg(x.coll, &top);
                const rnf: u8 = if (x.nf) |nf| self.compileToReg(nf, &top) else 255;
                const ni = self.addNode(n);
                _ = self.emit(.{ .op = .kw_get_ic, .a = dst, .b = rc, .c = rnf, .d = @intCast(ni) });
            },
            .shape_map_lit => |x| {
                const base = self.reserveTemps(&top, @intCast(x.vals.len));
                for (x.vals, 0..) |v, i| self.compileExpr(v, base + @as(u8, @intCast(i)), top, false);
                const si = self.addShape(x.shape);
                _ = self.emit(.{ .op = .shape_map, .a = dst, .b = base, .c = @intCast(x.vals.len), .d = @intCast(si) });
            },
            .invoke => |x| {
                if (x.args.len > 32) {
                    const ni = self.addNode(n);
                    _ = self.emit(.{ .op = .eval_node, .a = dst, .d = @intCast(ni) });
                    return;
                }
                if (x.args.len == 1 and self.self_slot != null and x.f.* == .local and x.f.local == self.self_slot.?) {
                    const rarg = self.compileToReg(x.args[0], &top);
                    _ = self.emit(.{ .op = .call_self1, .a = dst, .b = rarg });
                    return;
                }
                if (x.f.* == .var_ref) {
                    const vi = self.addVar(x.f.var_ref);
                    if (x.args.len == 1) {
                        const rarg = self.compileToReg(x.args[0], &top);
                        self.has_self_var_call = true;
                        _ = self.emit(.{ .op = .call_var1, .a = dst, .b = rarg, .d = @intCast(vi) });
                        return;
                    }
                    const base = self.reserveTemps(&top, @intCast(x.args.len));
                    for (x.args, 0..) |a, i| self.compileExpr(a, base + @as(u8, @intCast(i)), top, false);
                    _ = self.emit(.{ .op = .call_var, .a = dst, .b = base, .c = @intCast(x.args.len), .d = @intCast(vi) });
                    return;
                }
                const base = self.reserveTemps(&top, @intCast(x.args.len + 1));
                self.compileExpr(x.f, base, top, false);
                for (x.args, 0..) |a, i| self.compileExpr(a, base + 1 + @as(u8, @intCast(i)), top, false);
                _ = self.emit(.{ .op = .call_reg, .a = dst, .b = base, .c = @intCast(x.args.len) });
            },
            // Fallback nodes: abort compile if they contain a recur (so recur
            // stays handled cleanly by eval.ev); otherwise run via eval_node.
            .try_, .case_, .letfn => {
                if (containsRecur(n)) {
                    self.failed = true;
                    return;
                }
                const ni = self.addNode(n);
                _ = self.emit(.{ .op = .eval_node, .a = dst, .d = @intCast(ni) });
            },
            .fn_, .def, .throw, .set_var, .vec_lit, .map_lit, .set_lit, .with_meta, .host_call, .new_ => {
                const ni = self.addNode(n);
                _ = self.emit(.{ .op = .eval_node, .a = dst, .d = @intCast(ni) });
            },
        }
    }

    fn compileIf(self: *Compiler, c: *Node, t: *Node, f: *Node, dst: u8, top: u32, tail: bool) void {
        const j_else = self.emitBranch(c, true, top);
        self.compileExpr(t, dst, top, tail);
        const j_end = self.emit(.{ .op = .jmp });
        self.patch(j_else, self.insns_len);
        self.compileExpr(f, dst, top, tail);
        self.patch(j_end, self.insns_len);
    }

    /// Emit a conditional jump taken when `cond` evaluates to `!want_true`
    /// (i.e., jump to the alternate branch). Fuses (< a b), (<= a b), (> a b), (>= a b).
    fn emitBranch(self: *Compiler, cond: *Node, want_true: bool, temp_top: u32) u32 {
        var top = temp_top;
        if (cond.* == .prim2) {
            const x = &cond.prim2;
            const vi = self.addVar(x.v);
            if (vi < 256) {
                const fused_op: ?enum { lt, le, gt, ge } = switch (x.op) {
                    .lt => if (want_true) .ge else .lt,
                    .le => if (want_true) .gt else .le,
                    .gt => if (want_true) .le else .gt,
                    .ge => if (want_true) .lt else .ge,
                    else => null,
                };
                if (fused_op) |fo| {
                    const ra = self.compileToReg(x.a, &top);
                    if (x.b.* == .constant and x.b.constant.isFix()) {
                        const ci = self.addConst(x.b.constant);
                        if (ci < 256) {
                            const op: Op = switch (fo) {
                                .lt => .jmp_lt_rk,
                                .le => .jmp_le_rk,
                                .gt => .jmp_gt_rk,
                                .ge => .jmp_ge_rk,
                            };
                            return self.emit(.{ .op = op, .a = ra, .b = @intCast(ci), .c = @intCast(vi) });
                        }
                    }
                    const rb = self.compileToReg(x.b, &top);
                    const op: Op = switch (fo) {
                        .lt => .jmp_lt_rr,
                        .le => .jmp_le_rr,
                        .gt => .jmp_gt_rr,
                        .ge => .jmp_ge_rr,
                    };
                    return self.emit(.{ .op = op, .a = ra, .b = rb, .c = @intCast(vi) });
                }
            }
        }
        const rc = self.compileToReg(cond, &top);
        return self.emit(.{ .op = if (want_true) .jmp_false else .jmp_true, .a = rc });
    }

    fn compileRecur(self: *Compiler, slots: []u32, args: []*Node, temp_top: u32) void {
        if (self.loops_len == 0) {
            self.failed = true;
            return;
        }
        var top = temp_top;
        if (args.len == 1) {
            const s = slots[0];
            if (s >= max_regs) {
                self.failed = true;
                return;
            }
            self.compileExpr(args[0], @intCast(s), top, false);
        } else {
            const base = self.reserveTemps(&top, @intCast(args.len));
            for (args, 0..) |a, i| self.compileExpr(a, base + @as(u8, @intCast(i)), top, false);
            for (slots, 0..) |s, i| {
                if (s >= max_regs) {
                    self.failed = true;
                    return;
                }
                const src = base + @as(u8, @intCast(i));
                if (s != src) _ = self.emit(.{ .op = .mov, .a = @intCast(s), .b = src });
            }
        }
        const target = self.loops[self.loops_len - 1].pc;
        const here = self.emit(.{ .op = .tick_jmp });
        self.patch(here, target);
    }
};

pub fn worthCompiling(n: *const Node, self_slot: ?u32) bool {
    if (hasLoop(n)) return true;
    // Compile pure arithmetic/comparison/kw_get leaf fns and self-recursive fns
    // (like fib, #(* % %), #(< % 1e15)); leave call-heavy lazy-seq plumbing on
    // eval.ev's zero-copy invokeNode.
    return isFastEligible(n, self_slot);
}

fn isFastEligible(n: *const Node, self_slot: ?u32) bool {
    return switch (n.*) {
        .constant, .local, .closed, .var_ref, .the_var => true,
        .prim1 => |x| isFastEligible(x.a, self_slot),
        .prim2 => |x| isFastEligible(x.a, self_slot) and isFastEligible(x.b, self_slot),
        .if_ => |x| isFastEligible(x.c, self_slot) and isFastEligible(x.t, self_slot) and isFastEligible(x.f, self_slot),
        .do_ => |xs| blk: {
            for (xs) |x| if (!isFastEligible(x, self_slot)) break :blk false;
            break :blk true;
        },
        .let_ => |x| blk: {
            for (x.inits) |i| if (!isFastEligible(i, self_slot)) break :blk false;
            break :blk isFastEligible(x.body, self_slot);
        },
        .kw_get => |x| isFastEligible(x.coll, self_slot) and (if (x.nf) |nf| isFastEligible(nf, self_slot) else true),
        .invoke => |x| blk: {
            if (x.args.len != 1) break :blk false;
            const is_self = (self_slot != null and x.f.* == .local and x.f.local == self_slot.?) or x.f.* == .var_ref;
            if (!is_self) break :blk false;
            break :blk isFastEligible(x.args[0], self_slot);
        },
        else => false,
    };
}

pub fn hasLoop(n: *const Node) bool {
    return switch (n.*) {
        .loop_, .loop_if => true,
        .if_ => |x| hasLoop(x.c) or hasLoop(x.t) or hasLoop(x.f),
        .do_ => |xs| blk: {
            for (xs) |x| if (hasLoop(x)) break :blk true;
            break :blk false;
        },
        .let_ => |x| blk: {
            for (x.inits) |i| if (hasLoop(i)) break :blk true;
            break :blk hasLoop(x.body);
        },
        .invoke => |x| blk: {
            if (hasLoop(x.f)) break :blk true;
            for (x.args) |a| if (hasLoop(a)) break :blk true;
            break :blk false;
        },
        else => false,
    };
}

fn containsRecur(n: *const Node) bool {
    return switch (n.*) {
        .recur => true,
        .if_ => |x| containsRecur(x.c) or containsRecur(x.t) or containsRecur(x.f),
        .do_ => |xs| blk: {
            for (xs) |x| if (containsRecur(x)) break :blk true;
            break :blk false;
        },
        .let_ => |x| blk: {
            for (x.inits) |i| if (containsRecur(i)) break :blk true;
            break :blk containsRecur(x.body);
        },
        .try_ => |x| blk: {
            if (containsRecur(x.body)) break :blk true;
            for (x.catches) |c| if (containsRecur(c.body)) break :blk true;
            if (x.finally) |f| if (containsRecur(f)) break :blk true;
            break :blk false;
        },
        .case_ => |x| blk: {
            if (containsRecur(x.expr)) break :blk true;
            for (x.bodies) |b| if (containsRecur(b)) break :blk true;
            if (x.default) |d| if (containsRecur(d)) break :blk true;
            break :blk false;
        },
        .letfn => |x| containsRecur(x.body),
        else => false,
    };
}

pub fn compileArity(ar: *eval.Arity) ?*Code {
    if (ar.frame_size >= max_regs) return null;
    return compileBody(ar.body, ar.frame_size, ar.nparams + @intFromBool(ar.variadic), ar.variadic, ar.self_slot, true);
}

pub fn compileTop(n: *Node, frame_size: u32) ?*Code {
    if (frame_size >= max_regs) return null;
    const z = trace.zone(@src(), "compile");
    defer z.end();
    return compileBody(n, frame_size, 0, false, null, false);
}

fn compileBody(body: *Node, frame_size: u32, nparams: u32, variadic: bool, self_slot: ?u32, fn_recur: bool) ?*Code {
    var c = Compiler{
        .base_regs = frame_size,
        .max_reg_used = frame_size,
        .self_slot = self_slot,
    };
    if (fn_recur) {
        c.loops[0] = .{ .pc = 0 };
        c.loops_len = 1;
    }
    var top = frame_size;
    const dst = c.allocTemp(&top);
    c.compileExpr(body, dst, top, fn_recur);
    _ = c.emit(.{ .op = .ret, .a = dst });
    if (c.failed or c.insns_len == 0) return null;

    const code = heap.codeOne(Code) catch return null;
    const insns = heap.code(Inst, c.insns_len) catch return null;
    @memcpy(insns, c.insns[0..c.insns_len]);
    const consts: []const Value = if (c.consts_len > 0) blk: {
        const dst_s = heap.code(Value, c.consts_len) catch return null;
        @memcpy(dst_s, c.consts[0..c.consts_len]);
        break :blk dst_s;
    } else &.{};
    const vars: []const *value.Var = if (c.vars_len > 0) blk: {
        const dst_s = heap.code(*value.Var, c.vars_len) catch return null;
        @memcpy(dst_s, c.vars[0..c.vars_len]);
        break :blk dst_s;
    } else &.{};
    const nodes: []const *Node = if (c.nodes_len > 0) blk: {
        const dst_s = heap.code(*Node, c.nodes_len) catch return null;
        @memcpy(dst_s, c.nodes[0..c.nodes_len]);
        break :blk dst_s;
    } else &.{};
    const shapes: []const *value.Shape = if (c.shapes_len > 0) blk: {
        const dst_s = heap.code(*value.Shape, c.shapes_len) catch return null;
        @memcpy(dst_s, c.shapes[0..c.shapes_len]);
        break :blk dst_s;
    } else &.{};

    code.* = .{
        .insns = insns,
        .consts = consts,
        .vars = vars,
        .nodes = nodes,
        .shapes = shapes,
        .frame_size = c.max_reg_used,
        .base_regs = c.base_regs,
        .nparams = nparams,
        .variadic = variadic,
        .self_slot = self_slot,
        .has_loop = c.has_loop,
        .has_self_var_call = c.has_self_var_call,
    };
    return code;
}

// ---------------------------------------------------------------- VM execution

pub fn exec(code: *Code, fr: [*]Value, cl: ?*value.Fn) E!Value {
    code.calls +%= 1;
    if (code.jit_fn == null or code.jit_gen == 0 or code.jit_gen != jit.process_gen) {
        if (!code.jit_failed and (code.has_loop or code.calls >= 16) and jit.enabled()) {
            if (jit.compile(code)) |jfn| {
                code.jit_fn = jfn;
                code.jit_gen = jit.process_gen;
            } else {
                code.jit_failed = true;
            }
        }
    }
    if (code.jit_fn) |jfn| {
        if (code.jit_gen != 0 and code.jit_gen == jit.process_gen and eval.prims_intact) {
            const r = jfn(fr, cl, code);
            if (r == .thrown) return error.Thrown;
            return r;
        }
    }
    const r = dispatch[@backingInt(code.insns[0].op)](code.insns.ptr, fr, cl, code);
    if (r == .thrown) return error.Thrown;
    return r;
}

const Handler = *const fn (pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value;

inline fn step(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const nxt = pc + 1;
    return @call(.always_tail, dispatch[@backingInt(nxt[0].op)], .{ nxt, fr, cl, code });
}

inline fn jump(pc: [*]const Inst, off: i32, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const nxt: [*]const Inst = if (off >= 0) pc + @as(usize, @intCast(off)) else pc - @as(usize, @intCast(-off));
    return @call(.always_tail, dispatch[@backingInt(nxt[0].op)], .{ nxt, fr, cl, code });
}

noinline fn slowPrim1(v: *value.Var, a: Value) Value {
    return eval.primSlowPub(v, &.{a}) catch return .thrown;
}

noinline fn slowPrim2(v: *value.Var, a: Value, b: Value) Value {
    return eval.primSlowPub(v, &.{ a, b }) catch return .thrown;
}

fn hRet(pc: [*]const Inst, fr: [*]Value, _: ?*value.Fn, _: *const Code) Value {
    return fr[pc[0].a];
}

fn hMov(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    fr[pc[0].a] = fr[pc[0].b];
    return step(pc, fr, cl, code);
}

fn hLoadConst(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    fr[pc[0].a] = code.consts[@intCast(pc[0].d)];
    return step(pc, fr, cl, code);
}

fn hLoadClosed(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    fr[pc[0].a] = cl.?.closed()[pc[0].b];
    return step(pc, fr, cl, code);
}

fn hLoadVar(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const v = code.vars[@intCast(pc[0].d)];
    if (v.bound_count == 0 and v.root != .unbound) {
        fr[pc[0].a] = v.root;
        return step(pc, fr, cl, code);
    }
    const r = eval.derefVarPub(v) catch return .thrown;
    fr[pc[0].a] = r;
    return step(pc, fr, cl, code);
}

fn hLoadTheVar(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    fr[pc[0].a] = Value.fromObj(code.vars[@intCast(pc[0].d)]);
    return step(pc, fr, cl, code);
}

fn hClearReg(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    fr[pc[0].a] = .nil;
    return step(pc, fr, cl, code);
}

fn hAddRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        const s = a.fix() + b.fix();
        if (Value.fitsFix(s)) {
            fr[i.a] = Value.makeFix(s);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hSubRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        const s = a.fix() - b.fix();
        if (Value.fitsFix(s)) {
            fr[i.a] = Value.makeFix(s);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hMulRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        const m = @mulWithOverflow(a.fix(), b.fix());
        if (m[1] == 0 and Value.fitsFix(m[0])) {
            fr[i.a] = Value.makeFix(m[0]);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hAddRI(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        const s = a.fix() + @as(i64, i.d);
        if (Value.fitsFix(s)) {
            fr[i.a] = Value.makeFix(s);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[i.c], a, Value.makeFix(i.d));
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hSubRI(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        const s = a.fix() - @as(i64, i.d);
        if (Value.fitsFix(s)) {
            fr[i.a] = Value.makeFix(s);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[i.c], a, Value.makeFix(i.d));
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hBitAndRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        fr[i.a] = Value.from(a.bits() & b.bits());
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hBitOrRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        fr[i.a] = Value.from(a.bits() | b.bits());
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hBitXorRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        fr[i.a] = Value.from((a.bits() ^ b.bits()) | 1);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hBitAndRI(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        fr[i.a] = Value.makeFix(a.fix() & @as(i64, i.d));
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[i.c], a, Value.makeFix(i.d));
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hIncR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        const x = a.fix();
        if (x < value.fix_max) {
            fr[i.a] = Value.makeFix(x + 1);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], a);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hDecR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        const x = a.fix();
        if (x > value.fix_min) {
            fr[i.a] = Value.makeFix(x - 1);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], a);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hZeroP(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        fr[i.a] = Value.bool_(a.fix() == 0);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], a);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hPosP(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        fr[i.a] = Value.bool_(a.fix() > 0);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], a);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hNegP(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    if (eval.prims_intact and a.isFix()) {
        fr[i.a] = Value.bool_(a.fix() < 0);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], a);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hNilP(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    if (eval.prims_intact) {
        fr[i.a] = Value.bool_(fr[i.b] == .nil);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], fr[i.b]);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hSomeP(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    if (eval.prims_intact) {
        fr[i.a] = Value.bool_(fr[i.b] != .nil);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], fr[i.b]);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hNotR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    if (eval.prims_intact) {
        fr[i.a] = Value.bool_(!fr[i.b].truthy());
        return step(pc, fr, cl, code);
    }
    const r = slowPrim1(code.vars[@intCast(i.d)], fr[i.b]);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

inline fn cmpRR(comptime kind: enum { lt, le, gt, ge }, pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        const res = switch (kind) {
            .lt => a.fix() < b.fix(),
            .le => a.fix() <= b.fix(),
            .gt => a.fix() > b.fix(),
            .ge => a.fix() >= b.fix(),
        };
        fr[i.a] = Value.bool_(res);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hLtRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return cmpRR(.lt, pc, fr, cl, code);
}
fn hLeRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return cmpRR(.le, pc, fr, cl, code);
}
fn hGtRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return cmpRR(.gt, pc, fr, cl, code);
}
fn hGeRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return cmpRR(.ge, pc, fr, cl, code);
}

fn hEqRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact) {
        if (a == b and !a.isObj()) {
            fr[i.a] = .true;
            return step(pc, fr, cl, code);
        }
        if (a.isFix() and b.isFix()) {
            fr[i.a] = Value.bool_(a == b);
            return step(pc, fr, cl, code);
        }
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hNumEqRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.b];
    const b = fr[i.c];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        fr[i.a] = Value.bool_(a == b);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], a, b);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hIdenticalRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    if (eval.prims_intact) {
        fr[i.a] = Value.bool_(fr[i.b] == fr[i.c]);
        return step(pc, fr, cl, code);
    }
    const r = slowPrim2(code.vars[@intCast(i.d)], fr[i.b], fr[i.c]);
    if (r == .thrown) return .thrown;
    fr[i.a] = r;
    return step(pc, fr, cl, code);
}

fn hJmp(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jump(pc, pc[0].d, fr, cl, code);
}

fn hTickJmp(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    eval.tickPub(cl) catch return .thrown;
    return jump(pc, pc[0].d, fr, cl, code);
}

fn hJmpFalse(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    if (!fr[pc[0].a].truthy()) return jump(pc, pc[0].d, fr, cl, code);
    return step(pc, fr, cl, code);
}

fn hJmpTrue(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    if (fr[pc[0].a].truthy()) return jump(pc, pc[0].d, fr, cl, code);
    return step(pc, fr, cl, code);
}

inline fn jmpCmp(comptime kind: enum { lt, le, gt, ge }, comptime is_const: bool, pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const a = fr[i.a];
    const b = if (is_const) code.consts[i.b] else fr[i.b];
    if (eval.prims_intact and a.isFix() and b.isFix()) {
        const take = switch (kind) {
            .lt => a.fix() < b.fix(),
            .le => a.fix() <= b.fix(),
            .gt => a.fix() > b.fix(),
            .ge => a.fix() >= b.fix(),
        };
        if (take) return jump(pc, i.d, fr, cl, code);
        return step(pc, fr, cl, code);
    }
    // Slow path: note that the jump condition was inverted for `want_true`,
    // whereas code.vars[i.c] is the ORIGINAL comparison var! Wait: to keep
    // the slow path exact regardless of inversion, compare via slowPrim2 on
    // the original operator? Wait: emitBranch stored the original var, which
    // may be `<` while kind is `ge` (inverted!). So check if kind matches var:
    const v = code.vars[i.c];
    const r = slowPrim2(v, a, b);
    if (r == .thrown) return .thrown;
    const orig_op = eval.primOpOfVar(v);
    const matches = switch (orig_op) {
        .lt => kind == .lt,
        .le => kind == .le,
        .gt => kind == .gt,
        .ge => kind == .ge,
        else => true,
    };
    const take = if (matches) r.truthy() else !r.truthy();
    if (take) return jump(pc, i.d, fr, cl, code);
    return step(pc, fr, cl, code);
}

fn hJmpLtRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.lt, false, pc, fr, cl, code);
}
fn hJmpLeRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.le, false, pc, fr, cl, code);
}
fn hJmpGtRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.gt, false, pc, fr, cl, code);
}
fn hJmpGeRR(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.ge, false, pc, fr, cl, code);
}
fn hJmpLtRK(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.lt, true, pc, fr, cl, code);
}
fn hJmpLeRK(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.le, true, pc, fr, cl, code);
}
fn hJmpGtRK(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.gt, true, pc, fr, cl, code);
}
fn hJmpGeRK(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    return jmpCmp(.ge, true, pc, fr, cl, code);
}

fn hKwGetIC(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const x = code.nodes[@intCast(i.d)].kw_get;
    const c = fr[i.b];
    if (c.is(.shape_map)) {
        const sm = c.as(value.ShapeMap);
        if (sm.shape == x.ic.shape) {
            fr[i.a] = sm.vals()[x.ic.idx];
            return step(pc, fr, cl, code);
        }
        const idx_opt = coll.shapeIndex(sm.shape, x.kw) catch return .thrown;
        if (idx_opt) |idx| {
            x.ic.shape = sm.shape;
            x.ic.idx = @intCast(idx);
            fr[i.a] = sm.vals()[idx];
            return step(pc, fr, cl, code);
        }
        fr[i.a] = if (i.c != 255) fr[i.c] else .nil;
        return step(pc, fr, cl, code);
    }
    const nf: Value = if (i.c != 255) fr[i.c] else .nil;
    fr[i.a] = rt.get(c, x.kw, nf) catch return .thrown;
    return step(pc, fr, cl, code);
}

fn hShapeMap(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const s = code.shapes[@intCast(i.d)];
    fr[i.a] = coll.shapeMap(s, fr[i.b .. i.b + i.c], .nil) catch return .thrown;
    return step(pc, fr, cl, code);
}

/// Move args from caller frame into eval.stack[base..], clearing any caller
/// temporary slots (>= base_regs) so lazy-seq heads are never retained across calls.
pub noinline fn callFromFrame(f: Value, fr: [*]Value, arg_start: u8, nargs: u8, base_regs: u32) E!Value {
    const base = eval.stack_top;
    defer eval.stack_top = base;
    if (base + nargs + 1 >= eval.stack_slots) return eval.overflowPub();
    var k: u32 = 0;
    while (k < nargs) : (k += 1) {
        const s = @as(u32, arg_start) + k;
        eval.stack[base + k] = fr[s];
        if (s >= base_regs) fr[s] = .nil;
    }
    eval.stack_top = base + nargs;
    return eval.callAtPub(f, base, nargs);
}

fn hCallVar(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const v = code.vars[@intCast(i.d)];
    const f = if (v.bound_count == 0 and v.root != .unbound) v.root else (eval.derefVarPub(v) catch return .thrown);
    fr[i.a] = callFromFrame(f, fr, i.b, i.c, code.base_regs) catch return .thrown;
    return step(pc, fr, cl, code);
}

fn hCallVar1(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const v = code.vars[@intCast(i.d)];
    const f = if (v.bound_count == 0 and v.root != .unbound) v.root else (eval.derefVarPub(v) catch return .thrown);
    fr[i.a] = callFromFrame(f, fr, i.b, 1, code.base_regs) catch return .thrown;
    return step(pc, fr, cl, code);
}

fn hCallSelf1(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    fr[i.a] = callFromFrame(Value.fromObj(cl.?), fr, i.b, 1, code.base_regs) catch return .thrown;
    return step(pc, fr, cl, code);
}

fn hCallReg(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    const f = fr[i.b];
    if (i.b >= code.base_regs) fr[i.b] = .nil;
    fr[i.a] = callFromFrame(f, fr, i.b + 1, i.c, code.base_regs) catch return .thrown;
    return step(pc, fr, cl, code);
}

fn hEvalNode(pc: [*]const Inst, fr: [*]Value, cl: ?*value.Fn, code: *const Code) Value {
    const i = pc[0];
    fr[i.a] = eval.ev(code.nodes[@intCast(i.d)], fr, cl) catch return .thrown;
    return step(pc, fr, cl, code);
}

const dispatch = [_]Handler{
    hRet,
    hMov,
    hLoadConst,
    hLoadClosed,
    hLoadVar,
    hLoadTheVar,
    hClearReg,
    hAddRR,
    hSubRR,
    hMulRR,
    hAddRI,
    hSubRI,
    hBitAndRR,
    hBitOrRR,
    hBitXorRR,
    hBitAndRI,
    hIncR,
    hDecR,
    hZeroP,
    hPosP,
    hNegP,
    hNilP,
    hSomeP,
    hNotR,
    hLtRR,
    hLeRR,
    hGtRR,
    hGeRR,
    hEqRR,
    hNumEqRR,
    hIdenticalRR,
    hJmp,
    hTickJmp,
    hJmpFalse,
    hJmpTrue,
    hJmpLtRR,
    hJmpLeRR,
    hJmpGtRR,
    hJmpGeRR,
    hJmpLtRK,
    hJmpLeRK,
    hJmpGtRK,
    hJmpGeRK,
    hKwGetIC,
    hShapeMap,
    hCallVar,
    hCallVar1,
    hCallSelf1,
    hCallReg,
    hEvalNode,
};
