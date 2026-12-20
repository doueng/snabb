//! The analyser: forms to nodes, once per form (docs/index.html#interpreter:
//! analyse once). It resolves locals to frame slots, captured locals to
//! closure indexes, and globals to vars, expands macros (vars.qnt: a
//! macro expands once, when its caller is analysed) and checks the special
//! forms with SCI's messages.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const trace = @import("trace");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const ns = @import("ns.zig");
const rt = @import("rt.zig");
const str = @import("str.zig");
const eval = @import("eval.zig");
const classes = @import("classes.zig");
const interop = @import("interop.zig");
const limits = @import("limits.zig");
const printer = @import("printer.zig");
const Value = value.Value;
const Node = eval.Node;
const E = err.Error;

const Bind = struct { sym: *value.Symbol, slot: u32 };

/// Local bindings of every fn being analysed, innermost last: analysis of
/// a fn nests inside its parent's, so one stack serves them all.
var bind_stack: [limits.frame_locals_max * 4]Bind = undefined;
/// One past the highest slot of bind_stack in use. A form evaluated while
/// another is being analysed (a require that loads a namespace on first
/// use) starts its root above it, so the outer analysis keeps its locals.
var bind_top: u32 = 0;

pub const FnCtx = struct {
    parent: ?*FnCtx,
    binds: [*]Bind,
    nbinds: u32 = 0,
    cap_syms: [*]*value.Symbol,
    caps: [*]eval.Capture,
    ncaps: u32 = 0,
    cap_cap: u32 = 0,
    next_slot: u32 = 0,
    recur_slots: ?[]u32 = null,
    /// Analysing a try's body or clauses: a recur there crosses the try.
    in_try: bool = false,

    pub fn new(parent: ?*FnCtx) E!*FnCtx {
        const c = try heap.codeOne(FnCtx);
        const base = if (parent) |p| (@intFromPtr(p.binds) - @intFromPtr(&bind_stack)) / @sizeOf(Bind) + p.nbinds else bind_top;
        if (base >= bind_stack.len) return err.exInfo("Too many locals in nested fns (limits.frame_locals_max)", .{}, .nil);
        c.* = .{
            .parent = parent,
            .binds = @ptrCast(&bind_stack[base]),
            .cap_syms = undefined,
            .caps = undefined,
        };
        return c;
    }

    fn room(self: *FnCtx) u32 {
        const base = (@intFromPtr(self.binds) - @intFromPtr(&bind_stack)) / @sizeOf(Bind);
        return @intCast(bind_stack.len - base);
    }

    fn addCapture(self: *FnCtx, s: *value.Symbol, from: eval.Capture) E!u32 {
        if (self.ncaps == self.cap_cap) {
            const n = @max(8, self.cap_cap * 2);
            if (n > limits.frame_locals_max) return err.exInfo("Too many captured locals (limits.frame_locals_max)", .{}, .nil);
            const ns_ = try heap.code(*value.Symbol, n);
            const cs = try heap.code(eval.Capture, n);
            if (self.ncaps > 0) {
                @memcpy(ns_[0..self.ncaps], self.cap_syms[0..self.ncaps]);
                @memcpy(cs[0..self.ncaps], self.caps[0..self.ncaps]);
            }
            self.cap_syms = ns_.ptr;
            self.caps = cs.ptr;
            self.cap_cap = n;
        }
        self.cap_syms[self.ncaps] = s;
        self.caps[self.ncaps] = from;
        self.ncaps += 1;
        return self.ncaps - 1;
    }

    fn slot(self: *FnCtx) E!u32 {
        if (self.next_slot >= limits.frame_locals_max) return err.exInfo("Too many locals in one fn (limits.frame_locals_max)", .{}, .nil);
        const s = self.next_slot;
        self.next_slot += 1;
        return s;
    }

    fn bind(self: *FnCtx, s: *value.Symbol, sl: u32) E!void {
        if (self.nbinds + 1 >= self.room()) return err.exInfo("Too many locals in nested fns (limits.frame_locals_max)", .{}, .nil);
        self.binds[self.nbinds] = .{ .sym = s.base, .slot = sl };
        self.nbinds += 1;
        self.raiseTop();
    }

    /// Keep bind_top above this fn's locals, so a form evaluated during
    /// analysis (a namespace loaded on first use) roots above them.
    fn raiseTop(self: *FnCtx) void {
        const top: u32 = @intCast((@intFromPtr(self.binds) - @intFromPtr(&bind_stack)) / @sizeOf(Bind) + self.nbinds);
        bind_top = @max(bind_top, top);
    }

    /// &env for a macro: every local in scope, innermost fn first, each
    /// mapped to its symbol (Clojure maps them to LocalBinding objects).
    fn envMap(self: *FnCtx) E!Value {
        var m = coll.empty_map;
        var c: ?*FnCtx = self;
        var depth: u32 = 0;
        while (c) |x| : (c = x.parent) {
            depth += 1;
            std.debug.assert(depth < limits.frame_locals_max);
            var i: u32 = 0;
            while (i < x.nbinds) : (i += 1) {
                const sv = Value.fromObj(x.binds[i].sym);
                if (try coll.mapFind(m, sv) == null) m = try coll.mapAssoc(m, sv, sv);
            }
            i = 0;
            while (i < x.ncaps) : (i += 1) {
                const sv = Value.fromObj(x.cap_syms[i]);
                if (try coll.mapFind(m, sv) == null) m = try coll.mapAssoc(m, sv, sv);
            }
        }
        return m;
    }

    fn resolve(self: *FnCtx, s: *value.Symbol) E!?eval.Capture {
        var i = self.nbinds;
        while (i > 0) {
            i -= 1;
            if (self.binds[i].sym == s.base) return .{ .local = self.binds[i].slot };
        }
        var k: u32 = 0;
        while (k < self.ncaps) : (k += 1) {
            if (self.cap_syms[k] == s.base) return .{ .closed = k };
        }
        const p = self.parent orelse return null;
        const from = (try p.resolve(s)) orelse return null;
        return .{ .closed = try self.addCapture(s.base, from) };
    }
};

fn node(n: Node) E!*Node {
    const p = try heap.codeOne(Node);
    p.* = n;
    return p;
}

fn constant(v: Value) E!*Node {
    return node(.{ .constant = v });
}

pub var syms: struct {
    quote: *value.Symbol = undefined,
    if_: *value.Symbol = undefined,
    do_: *value.Symbol = undefined,
    let_: *value.Symbol = undefined,
    loop_: *value.Symbol = undefined,
    recur: *value.Symbol = undefined,
    fn_: *value.Symbol = undefined,
    def: *value.Symbol = undefined,
    var_: *value.Symbol = undefined,
    throw: *value.Symbol = undefined,
    try_: *value.Symbol = undefined,
    catch_: *value.Symbol = undefined,
    finally: *value.Symbol = undefined,
    set: *value.Symbol = undefined,
    letfn: *value.Symbol = undefined,
    case_: *value.Symbol = undefined,
    new: *value.Symbol = undefined,
    dot: *value.Symbol = undefined,
    amp: *value.Symbol = undefined,
    import_: *value.Symbol = undefined,
} = .{};

pub fn init() !void {
    syms.quote = try ns.intern(null, "quote");
    syms.if_ = try ns.intern(null, "if");
    syms.do_ = try ns.intern(null, "do");
    syms.let_ = try ns.intern(null, "let*");
    syms.loop_ = try ns.intern(null, "loop*");
    syms.recur = try ns.intern(null, "recur");
    syms.fn_ = try ns.intern(null, "fn*");
    syms.def = try ns.intern(null, "def");
    syms.var_ = try ns.intern(null, "var");
    syms.throw = try ns.intern(null, "throw");
    syms.try_ = try ns.intern(null, "try");
    syms.catch_ = try ns.intern(null, "catch");
    syms.finally = try ns.intern(null, "finally");
    syms.set = try ns.intern(null, "set!");
    syms.letfn = try ns.intern(null, "letfn*");
    syms.case_ = try ns.intern(null, "case*");
    syms.new = try ns.intern(null, "new");
    syms.dot = try ns.intern(null, ".");
    syms.amp = try ns.intern(null, "&");
    syms.import_ = try ns.intern(null, "import*");
}

pub fn isSpecial(s: *value.Symbol) bool {
    const b = s.base;
    inline for (@typeInfo(@TypeOf(syms)).@"struct".field_names) |name| {
        if (@field(syms, name) == b) return true;
    }
    return false;
}

fn showForm(v: Value) []const u8 {
    var b = str.Builder{};
    printer.prStr(&b, v, true) catch return "?";
    return b.slice();
}

/// Analyse a form in ctx.
pub fn analyze(form: Value, ctx: *FnCtx) E!*Node {
    if (form.is(.symbol)) return analyzeSymbol(form, ctx);
    if (!form.isObj()) return constant(form);
    switch (form.obj().tag) {
        .list => {
            if (coll.listCount(form) == 0) return constant(form);
            return analyzeList(form, ctx);
        },
        .cons, .lazy_seq, .chunked_cons, .arr_seq => {
            if (try seq.seq(form) == .nil) return constant(coll.empty_list);
            // As a list, keeping the form's metadata (^{:m 1} on a macro's output).
            const l = try rt.seqToList(form);
            const m = try rt.meta(form);
            return analyzeList(if (m != .nil) try rt.withMeta(l, m) else l, ctx);
        },
        .vector => return analyzeColl(form, ctx, .vector),
        .array_map, .shape_map, .hash_map => return analyzeColl(form, ctx, .map),
        .hash_set => return analyzeColl(form, ctx, .set),
        else => return constant(form),
    }
}

const CollKind = enum { vector, map, set };

fn analyzeColl(form: Value, ctx: *FnCtx, kind: CollKind) E!*Node {
    const items = switch (kind) {
        .vector => try seq.toSlice(form),
        .map => try coll.mapKvs(form),
        .set => blk: {
            const kvs = try coll.mapKvs(form.as(value.HashSet).map);
            const out: [*]Value = @ptrCast(@alignCast(try heap.bytes(kvs.len / 2 * 8 + 8)));
            var i: usize = 0;
            while (i < kvs.len / 2) : (i += 1) out[i] = kvs[2 * i];
            break :blk out[0 .. kvs.len / 2];
        },
    };
    const saved_recur = ctx.recur_slots;
    ctx.recur_slots = null;
    defer ctx.recur_slots = saved_recur;
    const nodes = try heap.code(*Node, items.len);
    var all_const = true;
    for (items, 0..) |x, i| {
        nodes[i] = try analyze(x, ctx);
        if (nodes[i].* != .constant or nodes[i].constant != x) all_const = false;
    }
    // Metadata on a literal is evaluated too: ^{:n (+ 1 2)} {} has {:n 3}.
    var meta_node: ?*Node = null;
    const meta = try rt.meta(form);
    if (meta != .nil) {
        const mn = try analyze(meta, ctx);
        if (mn.* != .constant or mn.constant != meta) meta_node = mn;
    }
    if (all_const and meta_node == null) return constant(form);
    const n = if (all_const) try constant(form) else blk: {
        if (kind == .map and items.len >= 2 and items.len <= 2 * coll.array_map_entries_max) {
            const npairs = items.len / 2;
            var const_keys: [coll.array_map_entries_max]Value = undefined;
            var keys_const = true;
            for (0..npairs) |i| {
                if (nodes[2 * i].* != .constant) {
                    keys_const = false;
                    break;
                }
                const_keys[i] = nodes[2 * i].constant;
            }
            if (keys_const) {
                var distinct = true;
                outer: for (0..npairs) |i| {
                    for (0..i) |j| {
                        if (const_keys[i] == const_keys[j] or try @import("eq.zig").equiv(const_keys[i], const_keys[j])) {
                            distinct = false;
                            break :outer;
                        }
                    }
                }
                if (distinct) {
                    const shape = try coll.makeShape(const_keys[0..npairs]);
                    const val_nodes = try heap.code(*Node, npairs);
                    for (0..npairs) |i| val_nodes[i] = nodes[2 * i + 1];
                    break :blk try node(.{ .shape_map_lit = .{ .shape = shape, .vals = val_nodes } });
                }
            }
        }
        break :blk try node(switch (kind) {
            .vector => .{ .vec_lit = nodes },
            .map => .{ .map_lit = nodes },
            .set => .{ .set_lit = nodes },
        });
    };
    if (meta_node) |mn| return node(.{ .with_meta = .{ .expr = n, .meta = mn } });
    if (meta != .nil and !all_const) return node(.{ .with_meta = .{ .expr = n, .meta = try constant(meta) } });
    return n;
}

fn analyzeSymbol(form: Value, ctx: *FnCtx) E!*Node {
    const s = form.as(value.Symbol);
    if (s.ns == .nil) {
        if (try ctx.resolve(s)) |c| return node(switch (c) {
            .local => |i| .{ .local = i },
            .closed => |i| .{ .closed = i },
        });
    }
    const g = try resolveGlobal(form, true);
    if (g.is(.var_)) {
        const v = g.as(value.Var);
        if (v.macro) return err.throwf(.IllegalStateException, "Can't take value of a macro: #'{s}/{s}", .{ ns.nsName(v.ns), ns.symName(Value.fromObj(v.sym)) });
        // A ^:const var's value is compiled in, as Clojure does.
        if (v.root != .unbound and v.meta != .nil and v.meta.isObj()) {
            if (try coll.mapFind(v.meta, try ns.kw("const"))) |c| if (c.*.truthy()) return constant(v.root);
        }
        // bb's user/*input*: stdin read as EDN when first evaluated
        // (snabb.cli/input), so a script that never names it reads nothing.
        if (std.mem.eql(u8, ns.symName(Value.fromObj(v.sym)), "*input*") and std.mem.eql(u8, ns.nsName(v.ns), "user")) {
            if (ns.findNs(try ns.intern(null, "snabb.cli"))) |cli| if (ns.lookup(cli, try ns.intern(null, "input"))) |f| if (f.is(.var_)) {
                return node(.{ .invoke = .{ .f = try node(.{ .var_ref = f.as(value.Var) }), .args = &.{} } });
            };
        }
        return node(.{ .var_ref = v });
    }
    return constant(g);
}

/// Clojure 1.12's class symbols: long/2 and String/1 name array classes,
/// String/new a fn of the constructor, String/.length a fn of the method.
fn classValueMember(nsname: []const u8, member: []const u8) E!?Value {
    const prims = [_][2][]const u8{ .{ "long", "J" }, .{ "int", "I" }, .{ "double", "D" }, .{ "float", "F" }, .{ "byte", "B" }, .{ "char", "C" }, .{ "short", "S" }, .{ "boolean", "Z" } };
    var prim: ?[]const u8 = null;
    for (prims) |p| if (std.mem.eql(u8, nsname, p[0])) {
        prim = p[1];
    };
    const class = classes.byName(nsname);
    if (prim == null and class == null) return null;
    var buf: [256]u8 = undefined;
    if (member.len == 1 and member[0] >= '1' and member[0] <= '9') {
        const dims = member[0] - '0';
        @memset(buf[0..dims], '[');
        const tail = if (prim) |p| p else std.fmt.bufPrint(buf[dims..], "L{s};", .{class.?.name.as(value.Str).bytes()}) catch return null;
        if (prim != null) @memcpy(buf[dims .. dims + tail.len], tail);
        const jname = buf[0 .. dims + tail.len];
        if (classes.byName(jname)) |c| return Value.fromObj(c);
        const name_val = try str.fromBytes(jname);
        const c = try heap.alloc(value.Class, 0);
        c.name = name_val;
        c.super = classes.val(.Object);
        c.ifaces = .nil;
        c.fields = .nil;
        c.methods = .nil;
        c.record = false;
        c.kind = 0;
        classes.addHost(c) catch return err.throwf(.OutOfMemoryError, "too many classes", .{});
        return Value.fromObj(c);
    }
    if (class == null) return null;
    const cname = class.?.name.as(value.Str).bytes();
    const text = if (std.mem.eql(u8, member, "new"))
        std.fmt.bufPrint(&buf, "(fn* ([] (new {0s})) ([a] (new {0s} a)) ([a b] (new {0s} a b)) ([a b c] (new {0s} a b c)))", .{cname}) catch return null
    else if (member.len > 1 and member[0] == '.')
        std.fmt.bufPrint(&buf, "(fn* ([o] (. o {0s})) ([o a] (. o {0s} a)) ([o a b] (. o {0s} a b)) ([o a b c] (. o {0s} a b c)))", .{member[1..]}) catch return null
    else
        return null;
    var r = @import("reader.zig").Reader{ .src = text };
    const f = (try r.read()) orelse return null;
    return try evalForm(f);
}

/// A global symbol's var, class or static member. With must, an
/// unresolvable symbol is SCI's error; without, it is .unbound.
pub fn resolveGlobal(form: Value, must: bool) E!Value {
    const s = form.as(value.Symbol);
    const cur = rt.currentNs();
    if (s.ns != .nil) {
        const nsname = ns.symNs(form).?;
        const nss = try ns.intern(null, nsname);
        if (ns.resolveNs(cur, nss)) |target| {
            try rt.ensureLoaded(target);
            const nm = try ns.intern(null, ns.symName(form));
            if (ns.data(target).mappings.get(nm)) |m| return m;
            if (target == ns.core) {
                if (ns.lookup(ns.core, nm)) |m| return m;
            }
            if (!must) return .unbound;
            return err.exInfo("Unable to resolve symbol: {s}", .{showForm(form)}, .nil);
        }
        if (try interop.staticMember(nsname, ns.symName(form))) |m| return m;
        if (try classValueMember(nsname, ns.symName(form))) |m| return m;
        if (!must) return .unbound;
        if (classes.byName(nsname) != null or rt.recordClass(nsname) != null)
            return err.throwf(.IllegalArgumentException, "No matching field found: {s} for class {s}", .{ ns.symName(form), nsname });
        return err.exInfo("Unable to resolve symbol: {s}", .{showForm(form)}, .nil);
    }
    if (ns.lookup(cur, s)) |m| return m;
    const name = ns.symName(form);
    // ns-unmap of a default import (String, Object) hides it here.
    const hidden = ns.data(cur).excludes.get(s.base) != null;
    if (!hidden) {
        if (rt.recordClass(name)) |c| return c;
        if (classes.byName(name)) |c| return Value.fromObj(c);
    }
    if (!must) return .unbound;
    // While clojure.core loads, a name used before its definition is a
    // forward declaration, so core.clj can be ordered for reading.
    if (rt.booting) return Value.fromObj(try ns.internVar(cur, s));
    return err.exInfo("Unable to resolve symbol: {s}", .{name}, .nil);
}

pub fn isSeqForm(v: Value) bool {
    const t = v.tag() orelse return false;
    return switch (t) {
        .list, .cons, .lazy_seq, .chunked_cons, .arr_seq => true,
        else => false,
    };
}

fn listItems(form: Value) E![]Value {
    return seq.toSlice(form);
}

/// The source location of the innermost form being analyzed that has
/// one: a def inside a macro's expansion takes the macro call's line.
var cur_line: Value = .nil;
var cur_col: Value = .nil;

fn noteLoc(form: Value) E!void {
    if (!form.is(.list)) return;
    const fm = form.as(value.List).meta;
    if (fm == .nil) return;
    if (try coll.mapFind(fm, try ns.kw("line"))) |l| {
        cur_line = l.*;
        cur_col = if (try coll.mapFind(fm, try ns.kw("column"))) |c| c.* else .nil;
    }
}

fn analyzeList(form: Value, ctx: *FnCtx) E!*Node {
    const saved_line = cur_line;
    const saved_col = cur_col;
    defer {
        cur_line = saved_line;
        cur_col = saved_col;
    }
    try noteLoc(form);
    const items = try listItems(form);
    const head = items[0];
    // (#'m args), as eval of a built list can have: the var's macro expands.
    if (head.is(.var_) and head.as(value.Var).macro) {
        return analyze(try macroexpandWith(head.as(value.Var), form, items, ctx), ctx);
    }
    if (head.is(.symbol)) {
        const s = head.as(value.Symbol);
        // A special form wins over a local of its name, as in Clojure.
        // catch and finally are special only directly inside a try.
        if (s.ns == .nil and isSpecial(s) and s.base != syms.catch_ and s.base != syms.finally) return analyzeSpecial(s.base, items, form, ctx);
        const local = s.ns == .nil and (try ctx.resolve(s)) != null;
        if (!local) {
            const g = try resolveGlobal(head, false);
            // (Integer/SIZE): a static field read, as Clojure allows.
            if (items.len == 1 and s.ns != .nil and g != .unbound and !g.is(.var_) and !g.is(.native) and !g.is(.fn_) and classes.byName(ns.symNs(head).?) != null) return constant(g);
            if (g.is(.var_) and g.as(value.Var).macro) {
                return analyze(try macroexpandWith(g.as(value.Var), form, items, ctx), ctx);
            }
            if (g == .unbound and s.ns == .nil) {
                const name = ns.symName(head);
                // (.method target args) and (Class. args)
                // A call is never a tail: recur in it is refused, as in
                // Clojure and bb 1.13.230 (corpus core-recur-not-tail).
                const saved_recur = ctx.recur_slots;
                ctx.recur_slots = null;
                defer ctx.recur_slots = saved_recur;
                if (name.len > 1 and name[0] == '.' and name[1] != '.') {
                    if (items.len < 2) return err.exInfo("Malformed member expression, expecting (.member target ...)", .{}, .nil);
                    return hostCall(name[1..], items[1], items[2..], ctx);
                }
                if (name.len > 1 and name[name.len - 1] == '.') {
                    return newNode(try classValue(name[0 .. name.len - 1]), items[1..], ctx);
                }
            }
        }
    }
    const saved_recur = ctx.recur_slots;
    ctx.recur_slots = null;
    defer ctx.recur_slots = saved_recur;
    const f = try analyze(head, ctx);
    if (f.* == .var_ref) {
        if (try primNode(f.var_ref, items[1..], ctx)) |p| return p;
    }
    if (f.* == .constant and f.constant.is(.keyword) and (items.len == 2 or items.len == 3)) {
        const ic = try heap.codeOne(eval.KwIC);
        ic.* = .{};
        return node(.{ .kw_get = .{
            .kw = f.constant,
            .coll = try analyze(items[1], ctx),
            .nf = if (items.len == 3) try analyze(items[2], ctx) else null,
            .ic = ic,
        } });
    }
    const args = try heap.code(*Node, items.len - 1);
    for (items[1..], 0..) |a, i| args[i] = try analyze(a, ctx);
    return node(.{ .invoke = .{ .f = f, .args = args } });
}

/// A call of a clojure.core primitive native as an inline node (eval.prims).
fn primNode(v: *value.Var, args: []Value, ctx: *FnCtx) E!?*Node {
    if (v.ns != ns.core or !v.root.is(.native) or args.len == 0 or args.len > 2) return null;
    const name = ns.symName(Value.fromObj(v.sym));
    for (eval.prims) |p| {
        if (p.nargs != args.len or !std.mem.eql(u8, p.name, name)) continue;
        const a = try analyze(args[0], ctx);
        if (args.len == 1) return try node(.{ .prim1 = .{ .op = p.op, .v = v, .orig = v.root, .a = a, .fast = eval.fast1For(p.op, a) } });
        const b = try analyze(args[1], ctx);
        return try node(.{ .prim2 = .{ .op = p.op, .v = v, .orig = v.root, .a = a, .b = b, .fast = eval.fast2For(p.op, a, b) } });
    }
    return null;
}

fn classValue(name: []const u8) E!Value {
    // A class the namespace imported, as a deftype from another namespace.
    if (ns.lookup(rt.currentNs(), try ns.intern(null, name))) |m| if (m.is(.class)) return m;
    if (rt.recordClass(name)) |c| return c;
    if (classes.byName(name)) |c| return Value.fromObj(c);
    if (interop.knownClassName(name)) return str.fromBytes(name);
    return err.exInfo("Unable to resolve classname: {s}", .{name}, .nil);
}

fn newNode(cls: Value, args: []Value, ctx: *FnCtx) E!*Node {
    if (args.len > limits.host_args_max) return err.exInfo("constructor call with more than {d} args (limits.host_args_max)", .{limits.host_args_max}, .nil);
    const ns_ = try heap.code(*Node, args.len);
    for (args, 0..) |a, i| ns_[i] = try analyze(a, ctx);
    return node(.{ .new_ = .{ .class = cls, .args = ns_ } });
}

fn hostCall(method: []const u8, target: Value, args: []Value, ctx: *FnCtx) E!*Node {
    // (.method Class args) on a class name is a static call.
    if (target.is(.symbol) and target.as(value.Symbol).ns == .nil and (try ctx.resolve(target.as(value.Symbol))) == null) {
        const tn = ns.symName(target);
        if (try interop.staticMember(tn, method)) |m| {
            const f = try constant(m);
            const a = try heap.code(*Node, args.len);
            for (args, 0..) |x, i| a[i] = try analyze(x, ctx);
            return node(.{ .invoke = .{ .f = f, .args = a } });
        }
    }
    if (args.len > limits.host_args_max) return err.exInfo("method call with more than {d} args (limits.host_args_max)", .{limits.host_args_max}, .nil);
    const t = try analyze(target, ctx);
    const a = try heap.code(*Node, args.len);
    for (args, 0..) |x, i| a[i] = try analyze(x, ctx);
    const m = try heap.code(u8, method.len);
    @memcpy(m, method);
    const kw = try ns.keyword(.nil, try str.fromBytes(method));
    const ic = try heap.codeOne(eval.HostIC);
    ic.* = .{};
    return node(.{ .host_call = .{ .method = m, .kw = kw, .target = t, .args = a, .ic = ic } });
}

/// Macros running now. A fiber never switches inside one (lib_fiber.zig),
/// so no fiber is left mid-analysis.
pub var expanding: u32 = 0;

/// What each fiber has of its own here.
pub const State = struct { top: u32, line: Value, col: Value };

pub fn saveState() State {
    return .{ .top = bind_top, .line = cur_line, .col = cur_col };
}

pub fn loadState(s: State) void {
    bind_top = s.top;
    cur_line = s.line;
    cur_col = s.col;
}

/// Expand a macro call once: the macro fn gets &form, &env, then the args.
pub fn macroexpandWith(v: *value.Var, form: Value, items: []Value, ctx: ?*FnCtx) E!Value {
    expanding += 1;
    defer expanding -= 1;
    const f = try eval.deref(v);
    var args: [256]Value = undefined;
    if (items.len + 1 > args.len) return err.exInfo("Too many arguments to macro", .{}, .nil);
    args[0] = form;
    args[1] = if (ctx) |c| try c.envMap() else .nil;
    @memcpy(args[2 .. items.len + 1], items[1..]);
    return eval.call(f, args[0 .. items.len + 1]);
}

/// macroexpand-1 for evaluation: macros only.
pub fn macroexpand1(form: Value) E!Value {
    return macroexpand1Env(form, .nil, false);
}

/// macroexpand-1 from Clojure code: env holds the locals that shadow a
/// macro (and becomes &env); with interop, (.m x) becomes (. x m) and
/// (C. args) (new C args), as SCI's macroexpand-1 shows them.
pub fn macroexpand1Env(form: Value, env: Value, interop_: bool) E!Value {
    if (!isSeqForm(form)) return form;
    const z = trace.zone(@src(), "macroexpand");
    defer z.end();
    const items = try listItems(form);
    if (items.len == 0) return form;
    if (items[0].is(.var_)) {
        if (items[0].as(value.Var).macro) return macroexpandEnv(items[0].as(value.Var), form, items, env);
        return form;
    }
    if (!items[0].is(.symbol)) return form;
    const s = items[0].as(value.Symbol);
    if (s.ns == .nil and isSpecial(s)) return form;
    if (env != .nil and s.ns == .nil and (try coll.mapFind(env, items[0])) != null) return form;
    const g = try resolveGlobal(items[0], false);
    if (g.is(.var_) and g.as(value.Var).macro) return macroexpandEnv(g.as(value.Var), form, items, env);
    if (!interop_) return form;
    const name = ns.symName(items[0]);
    var parts = @import("reader.zig").Buf{};
    if (s.ns == .nil and name.len > 1 and name[0] == '.' and name[1] != '.') {
        try parts.push(Value.fromObj(syms.dot));
        if (items.len > 1) {
            const t = items[1];
            const is_class = t.is(.symbol) and (env == .nil or (try coll.mapFind(env, t)) == null) and blk: {
                const r = try resolveGlobal(t, false);
                break :blk r.is(.class) or rt.recordClass(ns.symName(t)) != null;
            };
            try parts.push(if (is_class) try coll.listFrom(&.{ Value.fromObj(try ns.intern("clojure.core", "identity")), t }) else t);
        } else try parts.push(.nil);
        try parts.push(try ns.sym(name[1..]));
        if (items.len > 2) for (items[2..]) |x| try parts.push(x);
        return coll.listFrom(parts.slice());
    }
    if (name.len > 1 and name[name.len - 1] == '.' and name[0] != '.') {
        try parts.push(try ns.sym("new"));
        try parts.push(Value.fromObj(try ns.intern(ns.symNs(items[0]), name[0 .. name.len - 1])));
        for (items[1..]) |x| try parts.push(x);
        return coll.listFrom(parts.slice());
    }
    return form;
}

fn macroexpandEnv(v: *value.Var, form: Value, items: []Value, env: Value) E!Value {
    const f = try eval.deref(v);
    var args: [256]Value = undefined;
    if (items.len + 1 > args.len) return err.exInfo("Too many arguments to macro", .{}, .nil);
    args[0] = form;
    args[1] = env;
    @memcpy(args[2 .. items.len + 1], items[1..]);
    return eval.call(f, args[0 .. items.len + 1]);
}

fn body(forms: []Value, ctx: *FnCtx) E!*Node {
    if (forms.len == 0) return constant(.nil);
    if (forms.len == 1) return analyze(forms[0], ctx);
    const ns_ = try heap.code(*Node, forms.len);
    for (forms, 0..) |f, i| ns_[i] = if (i + 1 < forms.len) try analyzeNoRecur(f, ctx) else try analyze(f, ctx);
    return node(.{ .do_ = ns_ });
}

fn analyzeSpecial(s: *value.Symbol, items: []Value, form: Value, ctx: *FnCtx) E!*Node {
    if (s == syms.quote) {
        if (items.len != 2) return err.exInfo("Wrong number of args ({d}) passed to quote", .{items.len - 1}, .nil);
        return constant(items[1]);
    }
    if (s == syms.if_) {
        if (items.len < 3) return err.exInfo("Too few arguments to if", .{}, .nil);
        if (items.len > 4) return err.exInfo("Too many arguments to if", .{}, .nil);
        const saved = ctx.recur_slots;
        ctx.recur_slots = null;
        const c = try analyze(items[1], ctx);
        ctx.recur_slots = saved;
        return node(.{ .if_ = .{ .c = c, .t = try analyze(items[2], ctx), .f = if (items.len == 4) try analyze(items[3], ctx) else try constant(.nil) } });
    }
    if (s == syms.do_) return body(items[1..], ctx);
    if (s == syms.let_ or s == syms.loop_) return analyzeLet(items, ctx, s == syms.loop_);
    if (s == syms.recur) {
        const slots = ctx.recur_slots orelse {
            if (ctx.in_try) return err.exInfo("Cannot recur across try", .{}, .nil);
            return err.exInfo("Can only recur from tail position", .{}, .nil);
        };
        if (items.len - 1 != slots.len) return err.exInfo("Mismatched argument count to recur, expected: {d} args, got: {d}", .{ slots.len, items.len - 1 }, .nil);
        const saved = ctx.recur_slots;
        ctx.recur_slots = null;
        defer ctx.recur_slots = saved;
        if (items.len - 1 > limits.recur_args_max) return err.exInfo("recur with more than {d} args (limits.recur_args_max)", .{limits.recur_args_max}, .nil);
        const args = try heap.code(*Node, items.len - 1);
        for (items[1..], 0..) |a, i| args[i] = try analyze(a, ctx);
        return node(.{ .recur = .{ .slots = slots, .args = args } });
    }
    if (s == syms.fn_) return analyzeFn(items, form, ctx);
    if (s == syms.def) return analyzeDef(items, form, ctx);
    if (s == syms.var_) {
        if (items.len != 2 or !items[1].is(.symbol)) return err.exInfo("var expects a symbol", .{}, .nil);
        const g = try resolveGlobal(items[1], false);
        if (!g.is(.var_)) return err.exInfo("Unable to resolve var: {s}", .{showForm(items[1])}, .nil);
        return node(.{ .the_var = g.as(value.Var) });
    }
    if (s == syms.throw) {
        if (items.len != 2) return err.exInfo("Too many arguments to throw, throw expects a single Throwable instance", .{}, .nil);
        return node(.{ .throw = try analyzeNoRecur(items[1], ctx) });
    }
    if (s == syms.try_) return analyzeTry(items, ctx);
    if (s == syms.set) {
        if (items.len != 3) return err.exInfo("Malformed assignment, expecting (set! target val)", .{}, .nil);
        if (!items[1].is(.symbol)) return err.exInfo("Invalid assignment target", .{}, .nil);
        const g = try resolveGlobal(items[1], true);
        if (!g.is(.var_)) return err.exInfo("Invalid assignment target", .{}, .nil);
        return node(.{ .set_var = .{ .v = g.as(value.Var), .val = try analyzeNoRecur(items[2], ctx) } });
    }
    if (s == syms.letfn) return analyzeLetfn(items, ctx);
    if (s == syms.case_) return analyzeCase(items, ctx);
    if (s == syms.new) {
        if (items.len < 2 or !items[1].is(.symbol)) return err.exInfo("new expects a class name", .{}, .nil);
        return newNode(try classValue(ns.symName(items[1])), items[2..], ctx);
    }
    if (s == syms.dot) {
        if (items.len < 3) return err.exInfo("Malformed member expression", .{}, .nil);
        var m = items[2];
        var args = items[3..];
        if (isSeqForm(m)) {
            const mi = try listItems(m);
            m = mi[0];
            args = mi[1..];
        }
        if (!m.is(.symbol)) return err.exInfo("Malformed member expression", .{}, .nil);
        var name = ns.symName(m);
        if (name.len > 1 and name[0] == '-') name = name[1..];
        // (. Integer SIZE): a static field of a class named by a symbol.
        if (args.len == 0 and !isSeqForm(items[2]) and items[1].is(.symbol) and items[1].as(value.Symbol).ns == .nil and (try ctx.resolve(items[1].as(value.Symbol))) == null) {
            const cn = ns.symName(items[1]);
            if (classes.byName(cn) != null) {
                if (try interop.staticMember(cn, name)) |v| {
                    if (!v.is(.native) and !v.is(.fn_)) return constant(v);
                }
            }
        }
        return hostCall(name, items[1], args, ctx);
    }
    if (s == syms.import_) return constant(.nil);
    if (s == syms.amp or s == syms.catch_ or s == syms.finally) return err.exInfo("Unable to resolve symbol: {s}", .{ns.symName(Value.fromObj(s))}, .nil);
    unreachable;
}

fn analyzeNoRecur(form: Value, ctx: *FnCtx) E!*Node {
    const saved = ctx.recur_slots;
    ctx.recur_slots = null;
    defer ctx.recur_slots = saved;
    return analyze(form, ctx);
}

fn analyzeLet(items: []Value, ctx: *FnCtx, is_loop: bool) E!*Node {
    const what = if (is_loop) "loop" else "let";
    if (items.len < 2 or !items[1].is(.vector)) return err.exInfo("{s} requires a vector for its binding", .{what}, .nil);
    const bv = try seq.toSlice(items[1]);
    if (bv.len % 2 != 0) return err.exInfo("{s} requires an even number of forms in binding vector", .{what}, .nil);
    const n = bv.len / 2;
    const slots = try heap.code(u32, n);
    const inits = try heap.code(*Node, n);
    const saved_binds = ctx.nbinds;
    defer ctx.nbinds = saved_binds;
    const saved_recur = ctx.recur_slots;
    for (0..n) |i| {
        const sym = bv[2 * i];
        if (!sym.is(.symbol) or sym.as(value.Symbol).ns != .nil) return err.exInfo("Bad binding form, expected symbol, got: {s}", .{showForm(sym)}, .nil);
        ctx.recur_slots = null;
        inits[i] = try analyze(bv[2 * i + 1], ctx);
        slots[i] = try ctx.slot();
        try ctx.bind(sym.as(value.Symbol), slots[i]);
    }
    ctx.recur_slots = if (is_loop) slots else saved_recur;
    defer ctx.recur_slots = saved_recur;
    const b = try body(items[2..], ctx);
    if (is_loop) {
        if (b.* == .if_) {
            const x = b.if_;
            const on_true = x.t.* == .recur;
            if (on_true or x.f.* == .recur) {
                const r = if (on_true) x.t.recur else x.f.recur;
                const li = try heap.codeOne(eval.LoopIf);
                li.* = .{ .slots = slots, .inits = inits, .test_ = x.c, .recur_on_true = on_true, .rslots = r.slots, .rargs = r.args, .other = if (on_true) x.f else x.t };
                return node(.{ .loop_if = li });
            }
        }
        return node(.{ .loop_ = .{ .slots = slots, .inits = inits, .body = b } });
    }
    return node(.{ .let_ = .{ .slots = slots, .inits = inits, .body = b } });
}

fn analyzeLetfn(items: []Value, ctx: *FnCtx) E!*Node {
    if (items.len < 2 or !items[1].is(.vector)) return err.exInfo("letfn requires a vector for its binding", .{}, .nil);
    const bv = try seq.toSlice(items[1]);
    const n = bv.len / 2;
    const slots = try heap.code(u32, n);
    const fns = try heap.code(*Node, n);
    const saved_binds = ctx.nbinds;
    defer ctx.nbinds = saved_binds;
    for (0..n) |i| {
        slots[i] = try ctx.slot();
        try ctx.bind(bv[2 * i].as(value.Symbol), slots[i]);
    }
    const saved_recur = ctx.recur_slots;
    ctx.recur_slots = null;
    for (0..n) |i| fns[i] = try analyze(bv[2 * i + 1], ctx);
    ctx.recur_slots = saved_recur;
    return node(.{ .letfn = .{ .slots = slots, .fns = fns, .body = try body(items[2..], ctx) } });
}

fn analyzeFn(items: []Value, form: Value, ctx: *FnCtx) E!*Node {
    var i: usize = 1;
    var name: Value = .nil;
    if (i < items.len and items[i].is(.symbol)) {
        name = items[i];
        i += 1;
    }
    var arities: []Value = undefined;
    if (i < items.len and items[i].is(.vector)) {
        arities = try heap.code(Value, 1);
        arities[0] = try coll.listFrom(items[i..]);
    } else {
        arities = items[i..];
    }
    if (arities.len == 0) return err.exInfo("Parameter declaration missing", .{}, .nil);
    const fctx = try FnCtx.new(ctx);
    const proto = try heap.codeOne(eval.FnProto);
    const fn_file = eval.deref(rt.file_var) catch .nil;
    const fn_line: i32 = if (cur_line.isFix()) @intCast(@min(std.math.maxInt(i32), @max(0, cur_line.fix()))) else 0;
    const fn_col: i32 = if (cur_col.isFix()) @intCast(@min(std.math.maxInt(i32), @max(0, cur_col.fix()))) else 0;
    proto.* = .{ .fixed = &.{}, .variadic = null, .name = if (name != .nil) name.as(value.Symbol).name else .nil, .ns = rt.currentNs(), .file = fn_file, .line = fn_line, .col = fn_col };
    var fixed = try heap.code(eval.Arity, arities.len);
    var nfixed: usize = 0;
    for (arities) |a| {
        if (!isSeqForm(a)) return err.exInfo("Parameter declaration missing", .{}, .nil);
        const parts = try listItems(a);
        if (parts.len == 0 or !parts[0].is(.vector)) return err.exInfo("Parameter declaration missing", .{}, .nil);
        const ar = try analyzeArity(fctx, name, try seq.toSlice(parts[0]), parts[1..]);
        if (ar.variadic) {
            if (proto.variadic != null) return err.exInfo("Can't have more than 1 variadic overload", .{}, .nil);
            const p = try heap.codeOne(eval.Arity);
            p.* = ar;
            proto.variadic = p;
        } else {
            fixed[nfixed] = ar;
            nfixed += 1;
        }
    }
    proto.fixed = fixed[0..nfixed];
    if (proto.variadic) |v| {
        for (proto.fixed) |f| if (f.nparams > v.nparams)
            return err.exInfo("Can't have fixed arity function with more params than variadic function", .{}, .nil);
    }
    const caps = try heap.code(eval.Capture, fctx.ncaps);
    @memcpy(caps, fctx.caps[0..fctx.ncaps]);
    var meta_node: ?*Node = null;
    const m = try rt.meta(form);
    if (m != .nil) {
        const clean = try rt.dissocLocation(m);
        if (clean != .nil and coll.mapCount(clean) > 0) meta_node = try analyze(clean, ctx);
    }
    return node(.{ .fn_ = .{ .proto = proto, .captures = caps, .meta = meta_node } });
}

fn analyzeArity(fctx: *FnCtx, name: Value, params: []Value, forms: []Value) E!eval.Arity {
    fctx.nbinds = 0;
    fctx.next_slot = 0;
    var nparams: u32 = 0;
    var variadic = false;
    const slots = try heap.code(u32, params.len);
    var k: usize = 0;
    var i: usize = 0;
    while (i < params.len) : (i += 1) {
        const p = params[i];
        if (!p.is(.symbol)) return err.exInfo("Unsupported binding form: {s}", .{showForm(p)}, .nil);
        if (p.as(value.Symbol).base == syms.amp) {
            if (i + 2 != params.len) return err.exInfo("Unsupported binding form, only :as can follow & parameter", .{}, .nil);
            variadic = true;
            continue;
        }
        const sl = try fctx.slot();
        slots[k] = sl;
        k += 1;
        try fctx.bind(p.as(value.Symbol), sl);
        if (!variadic) nparams += 1;
    }
    var self_slot: ?u32 = null;
    if (name != .nil) {
        // The fn's own name, bound unless a param shadows it.
        const s = name.as(value.Symbol);
        var shadowed = false;
        for (params) |p| if (p.is(.symbol) and p.as(value.Symbol).base == s.base) {
            shadowed = true;
        };
        if (!shadowed) {
            const sl = try fctx.slot();
            self_slot = sl;
            // Bind below the params so params shadow it.
            if (fctx.nbinds + 1 >= fctx.room()) return err.exInfo("Too many locals in nested fns (limits.frame_locals_max)", .{}, .nil);
            var j = fctx.nbinds;
            while (j > 0) : (j -= 1) fctx.binds[j] = fctx.binds[j - 1];
            fctx.binds[0] = .{ .sym = s.base, .slot = sl };
            fctx.nbinds += 1;
            fctx.raiseTop();
        }
    }
    fctx.recur_slots = slots[0..k];
    const b = try body(forms, fctx);
    return .{ .nparams = nparams, .variadic = variadic, .frame_size = fctx.next_slot, .self_slot = self_slot, .body = b };
}

fn analyzeDef(items: []Value, form: Value, ctx: *FnCtx) E!*Node {
    if (items.len < 2) return err.exInfo("Too few arguments to def", .{}, .nil);
    if (!items[1].is(.symbol)) return err.exInfo("First argument to def must be a Symbol", .{}, .nil);
    const sym = items[1].as(value.Symbol);
    if (sym.ns != .nil) {
        const cur = ns.nsName(rt.currentNs());
        if (!std.mem.eql(u8, ns.symNs(items[1]).?, cur)) return err.exInfo("Var name should be simple symbol.", .{}, .nil);
    }
    if (items.len > 4 or (items.len == 4 and !items[2].is(.string))) return err.throwf(.IllegalArgumentException, "Too many arguments to def", .{});
    const nm = try ns.intern(null, ns.symName(items[1]));
    if (ns.data(rt.currentNs()).mappings.get(nm)) |m| {
        if (m.is(.var_) and m.as(value.Var).ns != rt.currentNs() and m.as(value.Var).ns != ns.core) {
            const o = m.as(value.Var);
            return err.exInfo("{s} already refers to #'{s}/{s} in namespace {s}", .{ ns.symName(items[1]), ns.nsName(o.ns), ns.symName(Value.fromObj(o.sym)), ns.nsName(rt.currentNs()) }, .nil);
        }
    }
    const v = try ns.internVar(rt.currentNs(), nm);
    var meta = sym.meta;
    var init_form: ?Value = null;
    if (items.len == 3) init_form = items[2];
    if (items.len == 4) {
        init_form = items[3];
        if (items[2].is(.string)) {
            if (meta == .nil) meta = coll.empty_map;
            meta = try coll.mapAssoc(meta, try ns.kw("doc"), items[2]);
        }
    }
    // The def form's source location, as SCI records it: :line and
    // :column after the symbol's own metadata, then :file.
    _ = form;
    if (cur_line != .nil) {
        if (meta == .nil) meta = coll.empty_map;
        meta = try coll.mapAssoc(meta, try ns.kw("line"), cur_line);
        if (cur_col != .nil) meta = try coll.mapAssoc(meta, try ns.kw("column"), cur_col);
        const file = try eval.deref(rt.file_var);
        meta = try coll.mapAssoc(meta, try ns.kw("file"), if (file == .nil) try str.fromBytes("NO_SOURCE_PATH") else file);
    }
    if (meta != .nil) {
        // Dynamic and macro flags take effect now, for the rest of this form.
        if (try coll.mapFind(meta, try ns.kw("dynamic"))) |p| {
            if (p.*.truthy()) eval.varChanged(v);
            v.dynamic = p.*.truthy();
        }
    }
    const saved = ctx.recur_slots;
    ctx.recur_slots = null;
    defer ctx.recur_slots = saved;
    const init_node: ?*Node = if (init_form) |f| try analyze(f, ctx) else null;
    const meta_node: ?*Node = if (meta != .nil) try analyze(meta, ctx) else null;
    return node(.{ .def = .{ .v = v, .init = init_node, .meta = meta_node } });
}

fn analyzeTry(items: []Value, ctx: *FnCtx) E!*Node {
    var body_end: usize = items.len;
    var catches = try heap.code(eval.Catch, items.len);
    var ncatch: usize = 0;
    var finally: ?*Node = null;
    const saved_recur = ctx.recur_slots;
    const saved_in_try = ctx.in_try;
    ctx.recur_slots = null;
    ctx.in_try = true;
    defer {
        ctx.recur_slots = saved_recur;
        ctx.in_try = saved_in_try;
    }
    // The body first, so a def in it is interned before the clauses.
    for (items[1..], 1..) |x, i| {
        if (!isSeqForm(x)) continue;
        const parts = try listItems(x);
        if (parts.len == 0 or !parts[0].is(.symbol)) continue;
        const h = parts[0].as(value.Symbol).base;
        if (h == syms.catch_ or h == syms.finally) {
            body_end = i;
            break;
        }
    }
    const b = try body(items[1..body_end], ctx);
    for (items[1..], 1..) |x, i| {
        if (i < body_end) continue;
        if (!isSeqForm(x)) continue;
        const parts = try listItems(x);
        if (parts.len == 0 or !parts[0].is(.symbol)) continue;
        const h = parts[0].as(value.Symbol).base;
        if (h == syms.catch_) {
            if (parts.len < 3) return err.exInfo("Invalid catch form", .{}, .nil);
            var cls: Value = .nil;
            if (parts[1].is(.symbol)) {
                const g = try resolveGlobal(parts[1], false);
                if (g.is(.class)) {
                    cls = g;
                } else if (g == .unbound) {
                    return err.exInfo("Unable to resolve classname: {s}", .{showForm(parts[1])}, .nil);
                }
            }
            const saved_binds = ctx.nbinds;
            const sl = try ctx.slot();
            try ctx.bind(parts[2].as(value.Symbol), sl);
            catches[ncatch] = .{ .class = cls, .slot = sl, .body = try body(parts[3..], ctx) };
            ncatch += 1;
            ctx.nbinds = saved_binds;
        } else if (h == syms.finally) {
            finally = try body(parts[1..], ctx);
        }
    }
    if (ncatch == 0 and finally == null) return b;
    return node(.{ .try_ = .{ .body = b, .catches = catches[0..ncatch], .finally = finally } });
}

/// (case* expr default-or-unbound k1 body1 k2 body2 ...), from the case
/// macro in core.clj; a list key in the source was already spread.
fn analyzeCase(items: []Value, ctx: *FnCtx) E!*Node {
    const expr = try analyzeNoRecur(items[1], ctx);
    const has_default = items[2] != .nil;
    const pairs = items[4..];
    const n = pairs.len / 2;
    const keys = try heap.code(Value, n);
    const bodies = try heap.code(*Node, n);
    for (0..n) |i| {
        keys[i] = pairs[2 * i];
        bodies[i] = try analyze(pairs[2 * i + 1], ctx);
    }
    var table: ?*eval.CaseTable = null;
    if (n >= 4) {
        const eq = @import("eq.zig");
        const cap: usize = std.math.ceilPowerOfTwoAssert(usize, n * 2);
        const mask: u32 = @intCast(cap - 1);
        const entries = try heap.code(eval.CaseEntry, cap);
        for (entries) |*e| e.* = .{ .hash = 0, .key = .unbound, .body = undefined };
        for (0..n) |i| {
            const h = try eq.hasheq(keys[i]);
            var slot = h & mask;
            while (entries[slot].key != .unbound) : (slot = (slot + 1) & mask) {}
            entries[slot] = .{ .hash = h, .key = keys[i], .body = bodies[i] };
        }
        const t = try heap.codeOne(eval.CaseTable);
        t.* = .{ .entries = entries, .mask = mask };
        table = t;
    }
    return node(.{ .case_ = .{ .expr = expr, .keys = keys, .bodies = bodies, .default = if (has_default) try analyze(items[3], ctx) else null, .table = table } });
}

/// Analyse and run one top-level form; a top-level do runs its forms one
/// by one, so an ns form inside it changes how the rest resolve.
pub fn evalForm(form: Value) E!Value {
    const saved_line = cur_line;
    const saved_col = cur_col;
    const saved_top = bind_top;
    defer {
        cur_line = saved_line;
        cur_col = saved_col;
        bind_top = saved_top;
    }
    var f = form;
    var steps: u32 = 0;
    while (steps < limits.macroexpand_steps_max) : (steps += 1) {
        if (!isSeqForm(f)) break;
        try noteLoc(f);
        const items = try listItems(f);
        if (items.len == 0) break;
        if (items[0].is(.symbol) and items[0].as(value.Symbol).base == syms.do_) {
            var r: Value = .nil;
            for (items[1..]) |x| r = try evalForm(x);
            return r;
        }
        const e = try macroexpand1(f);
        if (e == f) break;
        f = e;
    }
    const ctx = try FnCtx.new(null);
    const n = try analyze(f, ctx);
    return eval.evalTop(n, ctx.next_slot);
}
