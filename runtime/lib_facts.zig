//! snabb.facts: Zero-deserialization read views and native Datalog query engine
//! over virke.facts 16 KB page-aligned PROT_READ | MAP_SHARED segments.
//!
//! Scalar immediates and pre-hashed Str/Double/Long leaves are handed directly
//! from PROT_READ mappings into snabb with 0% COW and 0 allocations. Compound
//! EDN values (FBBFLAT1 blobs) are relocated into a handle-owned bump arena
//! without creating per-blob kernel VMAs.
const std = @import("std");
const sys = @import("sys");
const facts = @import("facts");
const fmt = facts.format;
const privacy = facts.privacy;
const ring_mod = facts.ring;
const store_mod = facts.store;
const reader_mod = facts.reader;
const wire_mod = facts.wire;

const value = @import("value.zig");
const err = @import("err.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const ns = @import("ns.zig");
const coll = @import("coll.zig");
const eq = @import("eq.zig");
const eval = @import("eval.zig");
const lib_flat = @import("lib_flat.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;
const gpa = std.heap.page_allocator;

// Compile-time ABI parity proof between virke.facts and snabb/runtime/value.zig.
comptime {
    std.debug.assert(@backingInt(value.Tag.long) == fmt.SNABB_TAG_LONG);
    std.debug.assert(@backingInt(value.Tag.double) == fmt.SNABB_TAG_DOUBLE);
    std.debug.assert(@backingInt(value.Tag.string) == fmt.SNABB_TAG_STRING);
    std.debug.assert(value.flag_hashed == fmt.SNABB_FLAG_HASHED);
    std.debug.assert(@sizeOf(value.Obj) == @sizeOf(fmt.SnabbObj));
    std.debug.assert(@sizeOf(value.Long) == @sizeOf(fmt.SnabbLong));
    std.debug.assert(@sizeOf(value.Double) == @sizeOf(fmt.SnabbDouble));
    std.debug.assert(@sizeOf(value.Str) == @sizeOf(fmt.SnabbStr));
    std.debug.assert(@offsetOf(value.Str, "len") == @offsetOf(fmt.SnabbStr, "len"));
    std.debug.assert(@offsetOf(value.Str, "units") == @offsetOf(fmt.SnabbStr, "units"));
    std.debug.assert(value.Value.nil.bits() == fmt.SNABB_NIL);
    std.debug.assert(value.Value.false.bits() == fmt.SNABB_FALSE);
    std.debug.assert(value.Value.true.bits() == fmt.SNABB_TRUE);
}

const MAX_HANDLES: usize = 64;
const MAX_RINGS: usize = 32;

const ReaderHandle = struct {
    in_use: bool = false,
    rd: reader_mod.StoreReader = undefined,
    blob_arena: std.heap.ArenaAllocator = undefined,
};

var handles: [MAX_HANDLES]ReaderHandle = @splat(.{});
var default_handle_id: ?usize = null;

const RingHandle = struct {
    in_use: bool = false,
    ring: ring_mod.SpscRing = undefined,
};
var ring_handles: [MAX_RINGS]RingHandle = @splat(.{});

fn oom() E {
    return err.throwf(.OutOfMemoryError, "snabb.facts: out of memory", .{});
}

fn allocHandle(dir: []const u8) E!usize {
    for (&handles, 0..) |*h, i| {
        if (!h.in_use) {
            h.rd = reader_mod.StoreReader.open(gpa, dir) catch |e|
                return err.throwf(.IOException, "snabb.facts/open {s}: {s}", .{ dir, @errorName(e) });
            h.blob_arena = std.heap.ArenaAllocator.init(gpa);
            h.in_use = true;
            return i;
        }
    }
    return err.throwf(.IllegalStateException, "snabb.facts: too many open handles", .{});
}

fn getHandle(v: Value) E!*ReaderHandle {
    const id_i = try num.toLong(v);
    if (id_i < 0 or id_i >= MAX_HANDLES) return err.throwf(.IllegalArgumentException, "snabb.facts: invalid handle", .{});
    const h = &handles[@intCast(id_i)];
    if (!h.in_use) return err.throwf(.IllegalStateException, "snabb.facts: handle closed", .{});
    return h;
}

fn getDefaultHandle() E!*ReaderHandle {
    if (default_handle_id) |id| {
        if (handles[id].in_use) {
            handles[id].rd.refresh() catch {};
            return &handles[id];
        }
        default_handle_id = null;
    }
    var dir_buf: [sys.max_path_bytes]u8 = undefined;
    const dir = wire_mod.defaultStateDir(&dir_buf) catch return err.throwf(.IOException, "snabb.facts: state dir path too long", .{});
    const id = try allocHandle(dir);
    default_handle_id = id;
    return &handles[id];
}

fn kwParts(v: Value) E!struct { ns: []const u8, name: []const u8 } {
    if (!v.is(.keyword)) return err.throwf(.IllegalArgumentException, "snabb.facts: expected keyword", .{});
    const sym = v.as(value.Keyword).sym;
    const ns_s: []const u8 = if (sym.ns == .nil) "" else sym.ns.as(value.Str).bytes();
    const name_s: []const u8 = sym.name.as(value.Str).bytes();
    return .{ .ns = ns_s, .name = name_s };
}

fn makeKw(ns_s: []const u8, name_s: []const u8) E!Value {
    const s = try ns.intern(if (ns_s.len == 0) null else ns_s, name_s);
    return ns.keywordSym(s);
}

fn makeEntityVal(eid: u64) E!Value {
    const signed: i64 = @bitCast(eid);
    return num.makeLong(signed);
}

fn entityArg(v: Value) E!u64 {
    const signed = try num.toLong(v);
    return @bitCast(signed);
}

/// Zero-copy conversion of a ResolvedDatom's value to a first-class snabb.Value.
/// Immediates and pre-hashed PROT_READ Str/Double/Long leaves allocate 0 bytes!
fn resolvedValToSnabb(h: *ReaderHandle, rd: reader_mod.ResolvedDatom) E!Value {
    _ = h;
    const d = rd.datom;
    return switch (d.val_kind) {
        .snabb_imm => Value.from(d.val_raw),
        .f64_inline => num.makeDouble(@bitCast(d.val_raw)),
        .entity_ref => makeEntityVal(d.val_raw),
        .kw_id => blk: {
            const an = rd.seg.attrName(@intCast(d.val_raw)) orelse break :blk .nil;
            break :blk try makeKw(an.ns, an.name);
        },
        .snabb_leaf => blk: {
            const ptr = rd.leafPtr() orelse break :blk .nil;
            // Pre-hashed object living in PROT_READ | MAP_SHARED segment: 0 alloc, 0 COW!
            break :blk Value.from(@intFromPtr(ptr));
        },
        .flat_blob => blk: {
            const blob = rd.flatBlob() orelse break :blk .nil;
            break :blk try lib_flat.decodeToHeap(blob);
        },
    };
}

fn resolvedToMap(h: *ReaderHandle, rd: reader_mod.ResolvedDatom) E!Value {
    const an = rd.attrName() orelse reader_mod.AttrName{ .ns = "", .name = "unknown" };
    const k_e = try makeKw("", "e");
    const k_a = try makeKw("", "a");
    const k_v = try makeKw("", "v");
    const k_t = try makeKw("", "t");
    const k_tx = try makeKw("", "tx");
    const k_op = try makeKw("", "op");
    const k_p = try makeKw("", "producer");

    const op_kw = switch (rd.datom.op) {
        .assert => try makeKw("", "assert"),
        .retract => try makeKw("", "retract"),
        .keyframe => try makeKw("", "keyframe"),
        .tombstone => try makeKw("", "tombstone"),
    };

    const kvs = [_]Value{
        k_e,  try makeEntityVal(rd.datom.entity),
        k_a,  try makeKw(an.ns, an.name),
        k_v,  try resolvedValToSnabb(h, rd),
        k_t,  try num.makeLong(rd.datom.tx_ns),
        k_tx, try num.makeLong(@intCast(rd.datom.tx_seq)),
        k_op, op_kw,
        k_p,  Value.makeFix(@intCast(rd.datom.producer)),
    };
    return coll.mapFromKvs(&kvs, false);
}

/// Parses duration string ("2h", "30m", "10s", "500ms") -> nanoseconds, or integer ns.
fn parseDurationNs(v: Value) E!i64 {
    if (num.isNumber(v)) return num.toLong(v);
    if (!v.is(.string)) return err.throwf(.IllegalArgumentException, "snabb.facts: duration must be int ns or string like \"2h\"", .{});
    const s = str.bytesOf(v);
    if (s.len < 2) return err.throwf(.IllegalArgumentException, "snabb.facts: bad duration {s}", .{s});
    var mult: i64 = 1;
    var digits: []const u8 = s;
    if (std.mem.endsWith(u8, s, "ms")) {
        mult = std.time.ns_per_ms;
        digits = s[0 .. s.len - 2];
    } else if (std.mem.endsWith(u8, s, "us")) {
        mult = std.time.ns_per_us;
        digits = s[0 .. s.len - 2];
    } else if (std.mem.endsWith(u8, s, "ns")) {
        mult = 1;
        digits = s[0 .. s.len - 2];
    } else if (std.mem.endsWith(u8, s, "s")) {
        mult = std.time.ns_per_s;
        digits = s[0 .. s.len - 1];
    } else if (std.mem.endsWith(u8, s, "m")) {
        mult = 60 * std.time.ns_per_s;
        digits = s[0 .. s.len - 1];
    } else if (std.mem.endsWith(u8, s, "h")) {
        mult = 3600 * std.time.ns_per_s;
        digits = s[0 .. s.len - 1];
    } else if (std.mem.endsWith(u8, s, "d")) {
        mult = 86400 * std.time.ns_per_s;
        digits = s[0 .. s.len - 1];
    } else {
        return err.throwf(.IllegalArgumentException, "snabb.facts: bad duration unit {s}", .{s});
    }
    const n = std.fmt.parseInt(i64, digits, 10) catch
        return err.throwf(.IllegalArgumentException, "snabb.facts: bad duration {s}", .{s});
    return n * mult;
}

/// Converts a snabb.Value into a virke.facts val_key for AVET range pruning.
fn snabbValToKey(v: Value) E!u64 {
    if (v.isFix()) return fmt.valKeySigned(v.fix());
    if (v.is(.long)) return fmt.valKeySigned(v.as(value.Long).v);
    if (v.is(.double)) return fmt.valKeyFloat(v.as(value.Double).v);
    if (v.is(.string)) return fmt.valKeyBytes(str.bytesOf(v));
    if (v == .true) return fmt.SNABB_TRUE;
    if (v == .false) return fmt.SNABB_FALSE;
    if (v == .nil) return fmt.SNABB_NIL;
    return err.throwf(.IllegalArgumentException, "snabb.facts: unsupported range key type", .{});
}

// ---------------------------------------------------------------------------
// Native Datalog Query Engine (snabb.facts/q)
// ---------------------------------------------------------------------------

fn isLogicVar(v: Value) bool {
    if (!v.is(.symbol)) return false;
    const s = v.as(value.Symbol);
    if (s.ns != .nil) return false;
    const name = s.name.as(value.Str).bytes();
    return name.len >= 2 and name[0] == '?';
}

const MAX_VARS = 32;

const VarTable = struct {
    names: [MAX_VARS][]const u8 = undefined,
    count: usize = 0,

    fn intern(self: *VarTable, name: []const u8) E!usize {
        for (self.names[0..self.count], 0..) |n, i| {
            if (std.mem.eql(u8, n, name)) return i;
        }
        if (self.count >= MAX_VARS) return err.throwf(.IllegalArgumentException, "snabb.facts/q: too many logic vars (max 32)", .{});
        const idx = self.count;
        self.names[idx] = name;
        self.count += 1;
        return idx;
    }

    fn find(self: *const VarTable, name: []const u8) ?usize {
        for (self.names[0..self.count], 0..) |n, i| {
            if (std.mem.eql(u8, n, name)) return i;
        }
        return null;
    }
};

const BindingRow = struct {
    vals: [MAX_VARS]Value = @splat(.unbound),
    bound_mask: u32 = 0,

    inline fn isBound(self: *const BindingRow, idx: usize) bool {
        return (self.bound_mask & (@as(u32, 1) << @intCast(idx))) != 0;
    }

    inline fn set(self: *BindingRow, idx: usize, v: Value) void {
        self.vals[idx] = v;
        self.bound_mask |= @as(u32, 1) << @intCast(idx);
    }

    inline fn get(self: *const BindingRow, idx: usize) ?Value {
        if (!self.isBound(idx)) return null;
        return self.vals[idx];
    }
};

const Term = union(enum) {
    wildcard,
    var_idx: usize,
    constant: Value,
};

const PredOp = enum { gt, lt, ge, le, eq_op, ne_op };

const PatternClause = struct {
    e: Term,
    attr_ns: ?[]const u8,
    attr_name: ?[]const u8,
    a_var: ?usize,
    v: Term,
    t: Term,
};

const PredClause = struct {
    op: PredOp,
    lhs: Term,
    rhs: Term,
};

const NearClause = struct {
    t1: Term,
    t2: Term,
    window_ns: i64,
};

const Clause = union(enum) {
    pattern: PatternClause,
    pred: PredClause,
    near: NearClause,
    optional: []Clause,
};

fn parseTerm(vt: *VarTable, v: Value) E!Term {
    if (v.is(.symbol)) {
        const s = v.as(value.Symbol);
        if (s.ns == .nil) {
            const name = s.name.as(value.Str).bytes();
            if (std.mem.eql(u8, name, "_")) return .wildcard;
            if (name.len >= 2 and name[0] == '?') {
                return .{ .var_idx = try vt.intern(name) };
            }
        }
    }
    return .{ .constant = v };
}

fn parseClauseList(alloc: std.mem.Allocator, vt: *VarTable, vec_v: Value) E![]Clause {
    if (!vec_v.is(.vector)) return err.throwf(.IllegalArgumentException, "snabb.facts/q: :where must be a vector", .{});
    const n = coll.vecCount(vec_v);
    var out = alloc.alloc(Clause, n) catch return oom();
    for (0..n) |i| {
        const c = coll.vecNth(vec_v, @intCast(i));
        out[i] = try parseClause(alloc, vt, c);
    }
    return out;
}

fn parseClause(alloc: std.mem.Allocator, vt: *VarTable, c: Value) E!Clause {
    if (!c.is(.vector)) return err.throwf(.IllegalArgumentException, "snabb.facts/q: clause must be a vector", .{});
    const n = coll.vecCount(c);
    if (n == 0) return err.throwf(.IllegalArgumentException, "snabb.facts/q: empty clause", .{});
    const first = coll.vecNth(c, 0);

    // Predicate / near? / optional clause: [(op ...)]
    if (first.is(.list) or first.is(.cons)) {
        // Extract list items into small stack array.
        var items: [16]Value = undefined;
        var len: usize = 0;
        var cur = first;
        while (cur != .nil and len < items.len) {
            if (cur.is(.list)) {
                const l = cur.as(value.List);
                if (l.count == 0) break;
                items[len] = l.first;
                cur = l.rest;
            } else if (cur.is(.cons)) {
                const co = cur.as(value.Cons);
                items[len] = co.first;
                cur = co.more;
            } else break;
            len += 1;
        }
        if (len == 0 or !items[0].is(.symbol)) return err.throwf(.IllegalArgumentException, "snabb.facts/q: bad expression clause", .{});
        const op_name = items[0].as(value.Symbol).name.as(value.Str).bytes();

        if (std.mem.eql(u8, op_name, "optional")) {
            var sub = alloc.alloc(Clause, len - 1) catch return oom();
            for (1..len) |si| {
                sub[si - 1] = try parseClause(alloc, vt, items[si]);
            }
            return .{ .optional = sub };
        }
        if (std.mem.eql(u8, op_name, "near?")) {
            if (len != 4) return err.throwf(.IllegalArgumentException, "snabb.facts/q: near? takes 3 args (t1 t2 window-ms)", .{});
            const win_ms = try num.toLong(items[3]);
            return .{ .near = .{
                .t1 = try parseTerm(vt, items[1]),
                .t2 = try parseTerm(vt, items[2]),
                .window_ns = win_ms * std.time.ns_per_ms,
            } };
        }
        if (len != 3) return err.throwf(.IllegalArgumentException, "snabb.facts/q: predicate {s} takes 2 args", .{op_name});
        const pop: PredOp = if (std.mem.eql(u8, op_name, ">"))
            .gt
        else if (std.mem.eql(u8, op_name, "<"))
            .lt
        else if (std.mem.eql(u8, op_name, ">="))
            .ge
        else if (std.mem.eql(u8, op_name, "<="))
            .le
        else if (std.mem.eql(u8, op_name, "="))
            .eq_op
        else if (std.mem.eql(u8, op_name, "not=") or std.mem.eql(u8, op_name, "!="))
            .ne_op
        else
            return err.throwf(.IllegalArgumentException, "snabb.facts/q: unsupported predicate {s}", .{op_name});
        return .{ .pred = .{
            .op = pop,
            .lhs = try parseTerm(vt, items[1]),
            .rhs = try parseTerm(vt, items[2]),
        } };
    }

    // Data pattern: [e a v] or [e a v t]
    if (n < 3 or n > 4) return err.throwf(.IllegalArgumentException, "snabb.facts/q: pattern clause expects 3 or 4 elements", .{});
    const e_term = try parseTerm(vt, first);
    const a_val = coll.vecNth(c, 1);
    var attr_ns: ?[]const u8 = null;
    var attr_name: ?[]const u8 = null;
    var a_var: ?usize = null;
    if (a_val.is(.keyword)) {
        const kp = try kwParts(a_val);
        attr_ns = kp.ns;
        attr_name = kp.name;
    } else if (isLogicVar(a_val)) {
        a_var = try vt.intern(a_val.as(value.Symbol).name.as(value.Str).bytes());
    } else {
        return err.throwf(.IllegalArgumentException, "snabb.facts/q: attribute must be keyword or ?var", .{});
    }
    const v_term = try parseTerm(vt, coll.vecNth(c, 2));
    const t_term: Term = if (n == 4) try parseTerm(vt, coll.vecNth(c, 3)) else .wildcard;
    return .{ .pattern = .{
        .e = e_term,
        .attr_ns = attr_ns,
        .attr_name = attr_name,
        .a_var = a_var,
        .v = v_term,
        .t = t_term,
    } };
}

fn evalTerm(row: *const BindingRow, t: Term) ?Value {
    return switch (t) {
        .wildcard => null,
        .var_idx => |i| row.get(i),
        .constant => |v| v,
    };
}

fn unifyTerm(row: *BindingRow, t: Term, val: Value) E!bool {
    switch (t) {
        .wildcard => return true,
        .constant => |c| return eq.equiv(c, val),
        .var_idx => |i| {
            if (row.get(i)) |existing| {
                return eq.equiv(existing, val);
            }
            row.set(i, val);
            return true;
        },
    }
}

fn evalPred(row: *const BindingRow, p: PredClause) E!bool {
    const lv = evalTerm(row, p.lhs) orelse return false;
    const rv = evalTerm(row, p.rhs) orelse return false;
    switch (p.op) {
        .eq_op => return eq.equiv(lv, rv),
        .ne_op => return !(try eq.equiv(lv, rv)),
        .gt, .lt, .ge, .le => {
            if (num.isNumber(lv) and num.isNumber(rv)) {
                const a = try num.toDouble(lv);
                const b = try num.toDouble(rv);
                return switch (p.op) {
                    .gt => a > b,
                    .lt => a < b,
                    .ge => a >= b,
                    .le => a <= b,
                    else => unreachable,
                };
            }
            if (lv.is(.string) and rv.is(.string)) {
                const cmp = std.mem.order(u8, str.bytesOf(lv), str.bytesOf(rv));
                return switch (p.op) {
                    .gt => cmp == .gt,
                    .lt => cmp == .lt,
                    .ge => cmp != .lt,
                    .le => cmp != .gt,
                    else => unreachable,
                };
            }
            return false;
        },
    }
}

const EvalCtx = struct {
    h: *ReaderHandle,
    since_ns: i64,
    until_ns: i64,
    as_of_ns: ?i64,
    alloc: std.mem.Allocator,
    /// The rows live in `alloc`, which the collector does not scan, so
    /// each row's bound values are also kept here, in the collected heap,
    /// for the query's lifetime (f117: decoded EDN values freed mid-query).
    keep: coll.ValueList = .{},
};

fn keepRow(ectx: *EvalCtx, row: *const BindingRow) E!void {
    for (row.vals, 0..) |v, i| {
        if (row.isBound(i) and v.isObj()) try ectx.keep.append(v);
    }
}

fn evalClauses(
    ectx: *EvalCtx,
    clauses: []const Clause,
    rows: *std.ArrayListUnmanaged(BindingRow),
) E!void {
    for (clauses, 0..) |cl, ci| {
        if (rows.items.len == 0) return;

        switch (cl) {
            .pred => |p| {
                var kept: usize = 0;
                for (rows.items) |row| {
                    if (try evalPred(&row, p)) {
                        rows.items[kept] = row;
                        kept += 1;
                    }
                }
                rows.shrinkRetainingCapacity(kept);
            },
            .near => |nc| {
                var kept: usize = 0;
                for (rows.items) |row| {
                    const t1v = evalTerm(&row, nc.t1) orelse continue;
                    const t2v = evalTerm(&row, nc.t2) orelse continue;
                    const t1 = try num.toLong(t1v);
                    const t2 = try num.toLong(t2v);
                    const diff = if (t1 >= t2) t1 - t2 else t2 - t1;
                    if (diff <= nc.window_ns) {
                        rows.items[kept] = row;
                        kept += 1;
                    }
                }
                rows.shrinkRetainingCapacity(kept);
            },
            .optional => |sub| {
                var next_rows: std.ArrayListUnmanaged(BindingRow) = .empty;
                errdefer next_rows.deinit(ectx.alloc);

                for (rows.items) |row| {
                    var sub_rows: std.ArrayListUnmanaged(BindingRow) = .empty;
                    defer sub_rows.deinit(ectx.alloc);
                    sub_rows.append(ectx.alloc, row) catch return oom();
                    try evalClauses(ectx, sub, &sub_rows);
                    if (sub_rows.items.len == 0) {
                        next_rows.append(ectx.alloc, row) catch return oom();
                    } else {
                        for (sub_rows.items) |sr| next_rows.append(ectx.alloc, sr) catch return oom();
                    }
                }
                rows.deinit(ectx.alloc);
                rows.* = next_rows;
            },
            .pattern => |pat| {
                // Look ahead for a tight time window from an immediately following `near?` clause
                // or a tight AVET range from a following numeric predicate on `pat.v`!
                var near_window_opt: ?struct { other_term: Term, win_ns: i64 } = null;
                var avet_min_vk: u64 = 0;
                var avet_max_vk: u64 = std.math.maxInt(u64);
                var has_avet_bound = false;

                if (ci + 1 < clauses.len) {
                    switch (clauses[ci + 1]) {
                        .near => |nc| {
                            if (pat.t == .var_idx) {
                                const tv = pat.t.var_idx;
                                if (nc.t1 == .var_idx and nc.t1.var_idx == tv) {
                                    near_window_opt = .{ .other_term = nc.t2, .win_ns = nc.window_ns };
                                } else if (nc.t2 == .var_idx and nc.t2.var_idx == tv) {
                                    near_window_opt = .{ .other_term = nc.t1, .win_ns = nc.window_ns };
                                }
                            }
                        },
                        .pred => |pr| {
                            if (pat.v == .var_idx and pr.lhs == .var_idx and pr.lhs.var_idx == pat.v.var_idx and pr.rhs == .constant) {
                                const c = pr.rhs.constant;
                                if (c.isFix() or c.is(.long) or c.is(.double)) {
                                    const vk = snabbValToKey(c) catch 0;
                                    switch (pr.op) {
                                        .gt => {
                                            avet_min_vk = vk +| 1;
                                            has_avet_bound = true;
                                        },
                                        .ge => {
                                            avet_min_vk = vk;
                                            has_avet_bound = true;
                                        },
                                        .lt => {
                                            avet_max_vk = vk -| 1;
                                            has_avet_bound = true;
                                        },
                                        .le => {
                                            avet_max_vk = vk;
                                            has_avet_bound = true;
                                        },
                                        .eq_op => {
                                            avet_min_vk = vk;
                                            avet_max_vk = vk;
                                            has_avet_bound = true;
                                        },
                                        .ne_op => {},
                                    }
                                }
                            }
                        },
                        else => {},
                    }
                }

                var next_rows: std.ArrayListUnmanaged(BindingRow) = .empty;
                errdefer next_rows.deinit(ectx.alloc);

                for (rows.items) |row| {
                    var scan_since = ectx.since_ns;
                    var scan_until = ectx.until_ns;
                    if (near_window_opt) |nw| {
                        if (evalTerm(&row, nw.other_term)) |other_v| {
                            const center = try num.toLong(other_v);
                            const lo = center -| nw.win_ns;
                            const hi = center +| nw.win_ns;
                            if (lo > scan_since) scan_since = lo;
                            if (hi < scan_until) scan_until = hi;
                        }
                    }

                    const bound_e = evalTerm(&row, pat.e);
                    const bound_v = evalTerm(&row, pat.v);

                    // As-of entity + attribute point lookup fast path!
                    if (ectx.as_of_ns) |as_of| {
                        if (bound_e != null and pat.attr_ns != null and pat.attr_name != null) {
                            const eid = try entityArg(bound_e.?);
                            if (ectx.h.rd.latestAttrAsOf(eid, pat.attr_ns.?, pat.attr_name.?, as_of)) |res| {
                                var r2 = row;
                                const vv = try resolvedValToSnabb(ectx.h, res);
                                if (try unifyTerm(&r2, pat.v, vv) and try unifyTerm(&r2, pat.t, try num.makeLong(res.datom.tx_ns))) {
                                    try keepRow(ectx, &r2);
                                    next_rows.append(ectx.alloc, r2) catch return oom();
                                }
                            }
                            continue;
                        }
                    }

                    const CollectCtx = struct {
                        ectx: *EvalCtx,
                        base_row: BindingRow,
                        pat: PatternClause,
                        out: *std.ArrayListUnmanaged(BindingRow),
                        failed: ?E = null,
                        scan_since: i64,
                        scan_until: i64,

                        fn onDatom(self: *@This(), rd: reader_mod.ResolvedDatom) bool {
                            if (rd.datom.op == .retract or rd.datom.op == .tombstone) return true;
                            if (rd.datom.tx_ns < self.scan_since or rd.datom.tx_ns > self.scan_until) return true;
                            var r2 = self.base_row;
                            const ev = makeEntityVal(rd.datom.entity) catch |e| {
                                self.failed = e;
                                return false;
                            };
                            if (!(unifyTerm(&r2, self.pat.e, ev) catch |e| {
                                self.failed = e;
                                return false;
                            })) return true;

                            if (self.pat.a_var) |av| {
                                const an = rd.attrName() orelse return true;
                                const akw = makeKw(an.ns, an.name) catch |e| {
                                    self.failed = e;
                                    return false;
                                };
                                if (!(unifyTerm(&r2, .{ .var_idx = av }, akw) catch |e| {
                                    self.failed = e;
                                    return false;
                                })) return true;
                            }

                            const vv = resolvedValToSnabb(self.ectx.h, rd) catch |e| {
                                self.failed = e;
                                return false;
                            };
                            if (!(unifyTerm(&r2, self.pat.v, vv) catch |e| {
                                self.failed = e;
                                return false;
                            })) return true;

                            const tv = num.makeLong(rd.datom.tx_ns) catch |e| {
                                self.failed = e;
                                return false;
                            };
                            if (!(unifyTerm(&r2, self.pat.t, tv) catch |e| {
                                self.failed = e;
                                return false;
                            })) return true;

                            keepRow(self.ectx, &r2) catch |e| {
                                self.failed = e;
                                return false;
                            };
                            self.out.append(self.ectx.alloc, r2) catch {
                                self.failed = oom();
                                return false;
                            };
                            return true;
                        }
                    };

                    var cc = CollectCtx{
                        .ectx = ectx,
                        .base_row = row,
                        .pat = pat,
                        .out = &next_rows,
                        .scan_since = scan_since,
                        .scan_until = scan_until,
                    };

                    if (bound_e) |ev| {
                        // Index 1: EAVT lookup on bound entity!
                        const eid = try entityArg(ev);
                        ectx.h.rd.scanEntity(eid, pat.attr_ns, pat.attr_name, ectx.as_of_ns orelse scan_until, &cc, CollectCtx.onDatom);
                    } else if (pat.attr_ns != null and pat.attr_name != null and (bound_v != null or has_avet_bound)) {
                        // Index 2: AVET range scan with zone-map pruning!
                        var lo = avet_min_vk;
                        var hi = avet_max_vk;
                        if (bound_v) |bv| {
                            const vk = snabbValToKey(bv) catch 0;
                            lo = vk;
                            hi = vk;
                        }
                        ectx.h.rd.scanAvet(pat.attr_ns.?, pat.attr_name.?, lo, hi, scan_since, ectx.as_of_ns orelse scan_until, &cc, CollectCtx.onDatom);
                    } else {
                        // Index 3: T-log time-range binary search!
                        ectx.h.rd.scanTimeRange(scan_since, ectx.as_of_ns orelse scan_until, pat.attr_ns, pat.attr_name, &cc, CollectCtx.onDatom);
                    }

                    if (cc.failed) |fe| return fe;
                }

                rows.deinit(ectx.alloc);
                rows.* = next_rows;
            },
        }
    }
}

// ---------------------------------------------------------------------------
// Clojure Native Builtins (snabb.facts/*)
// ---------------------------------------------------------------------------

fn openF(args: []Value) E!Value {
    if (args.len > 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/open", .{args.len});
    var dir_buf: [sys.max_path_bytes]u8 = undefined;
    const dir = if (args.len == 1 and args[0] != .nil) blk: {
        if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "snabb.facts/open: dir must be a string", .{});
        break :blk str.bytesOf(args[0]);
    } else wire_mod.defaultStateDir(&dir_buf) catch return err.throwf(.IOException, "snabb.facts/open: state dir path too long", .{});
    const id = try allocHandle(dir);
    return Value.makeFix(@intCast(id));
}

fn closeF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/close!", .{args.len});
    const h = try getHandle(args[0]);
    h.rd.close();
    h.blob_arena.deinit();
    h.in_use = false;
    return .true;
}

fn refreshF(args: []Value) E!Value {
    if (args.len > 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/refresh!", .{args.len});
    const h = if (args.len == 1) try getHandle(args[0]) else try getDefaultHandle();
    h.rd.refresh() catch |e| return err.throwf(.IOException, "snabb.facts/refresh!: {s}", .{@errorName(e)});
    return Value.makeFix(@intCast(h.rd.manifest_gen));
}

fn statsF(args: []Value) E!Value {
    if (args.len > 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/stats", .{args.len});
    const h = if (args.len == 1) try getHandle(args[0]) else try getDefaultHandle();
    const kvs = [_]Value{
        try makeKw("", "manifest-gen"), Value.makeFix(@intCast(h.rd.manifest_gen)),
        try makeKw("", "sealed-count"), Value.makeFix(@intCast(h.rd.sealed.items.len)),
        try makeKw("", "total-datoms"), try num.makeLong(@intCast(h.rd.totalDatoms())),
        try makeKw("", "mapped-bytes"), try num.makeLong(@intCast(h.rd.totalMappedBytes())),
    };
    return coll.mapFromKvs(&kvs, false);
}

fn entityIdF(args: []Value) E!Value {
    if (args.len != 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/entity-id", .{args.len});
    const ns_s = if (args[0].is(.string)) str.bytesOf(args[0]) else if (args[0].is(.keyword)) (try kwParts(args[0])).name else return err.throwf(.IllegalArgumentException, "snabb.facts/entity-id: ns must be string or keyword", .{});
    const eid: u64 = if (args[1].is(.string))
        fmt.entityId(ns_s, str.bytesOf(args[1]))
    else if (num.isNumber(args[1]))
        fmt.entityIdInt(ns_s, try num.toLong(args[1]))
    else
        return err.throwf(.IllegalArgumentException, "snabb.facts/entity-id: key must be string or int", .{});
    return makeEntityVal(eid);
}

fn entityF(args: []Value) E!Value {
    if (args.len < 2 or args.len > 3) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/entity", .{args.len});
    const h = try getHandle(args[0]);
    const eid = try entityArg(args[1]);
    var attr_ns: ?[]const u8 = null;
    var attr_name: ?[]const u8 = null;
    var as_of: ?i64 = null;
    if (args.len == 3 and coll.isMap(args[2])) {
        const av = try coll.mapGet(args[2], try makeKw("", "attr"), .nil);
        if (av != .nil) {
            const kp = try kwParts(av);
            attr_ns = kp.ns;
            attr_name = kp.name;
        }
        const aov = try coll.mapGet(args[2], try makeKw("", "as-of"), .nil);
        if (aov != .nil) as_of = try num.toLong(aov);
    }

    var out: coll.ValueList = .{};
    const Ctx = struct {
        h: *ReaderHandle,
        out: *coll.ValueList,
        failed: ?E = null,
        fn cb(c: *@This(), rd: reader_mod.ResolvedDatom) bool {
            const m = resolvedToMap(c.h, rd) catch |e| {
                c.failed = e;
                return false;
            };
            c.out.append(m) catch |e| {
                c.failed = e;
                return false;
            };
            return true;
        }
    };
    var ctx = Ctx{ .h = h, .out = &out };
    h.rd.scanEntity(eid, attr_ns, attr_name, as_of, &ctx, Ctx.cb);
    if (ctx.failed) |fe| return fe;
    return coll.vectorFrom(out.items());
}

fn asOfF(args: []Value) E!Value {
    if (args.len < 3 or args.len > 4) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/as-of", .{args.len});
    const h = try getHandle(args[0]);
    const eid = try entityArg(args[1]);
    const kp = try kwParts(args[2]);
    const t_ns: i64 = if (args.len == 4 and args[3] != .nil) try num.toLong(args[3]) else std.math.maxInt(i64);
    const res = h.rd.latestAttrAsOf(eid, kp.ns, kp.name, t_ns) orelse return .nil;
    return resolvedValToSnabb(h, res);
}

fn rangeF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/range", .{args.len});
    const h = if (args.len == 2) try getHandle(args[0]) else try getDefaultHandle();
    const opts = if (args.len == 2) args[1] else args[0];
    if (!coll.isMap(opts)) return err.throwf(.IllegalArgumentException, "snabb.facts/range: opts must be a map", .{});

    const now_ns: i64 = @intCast(sys.nanoTimestamp());
    var since_ns: i64 = std.math.minInt(i64);
    var until_ns: i64 = std.math.maxInt(i64);
    var limit: usize = 10000;
    var attr_ns: ?[]const u8 = null;
    var attr_name: ?[]const u8 = null;

    const sv = try coll.mapGet(opts, try makeKw("", "since"), .nil);
    if (sv != .nil) {
        if (sv.is(.string)) since_ns = now_ns - (try parseDurationNs(sv)) else since_ns = try num.toLong(sv);
    }
    const uv = try coll.mapGet(opts, try makeKw("", "until"), .nil);
    if (uv != .nil) until_ns = try num.toLong(uv);
    const lv = try coll.mapGet(opts, try makeKw("", "limit"), .nil);
    if (lv != .nil) limit = @intCast(try num.toLong(lv));
    const av = try coll.mapGet(opts, try makeKw("", "attr"), .nil);
    if (av != .nil) {
        const kp = try kwParts(av);
        attr_ns = kp.ns;
        attr_name = kp.name;
    }

    var out: coll.ValueList = .{};
    const Ctx = struct {
        h: *ReaderHandle,
        out: *coll.ValueList,
        limit: usize,
        failed: ?E = null,
        fn cb(c: *@This(), rd: reader_mod.ResolvedDatom) bool {
            if (c.out.len >= c.limit) return false;
            const m = resolvedToMap(c.h, rd) catch |e| {
                c.failed = e;
                return false;
            };
            c.out.append(m) catch |e| {
                c.failed = e;
                return false;
            };
            return true;
        }
    };
    var ctx = Ctx{ .h = h, .out = &out, .limit = limit };
    h.rd.scanTimeRange(since_ns, until_ns, attr_ns, attr_name, &ctx, Ctx.cb);
    if (ctx.failed) |fe| return fe;
    return coll.vectorFrom(out.items());
}

fn avetRangeF(args: []Value) E!Value {
    if (args.len < 4 or args.len > 5) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/avet-range", .{args.len});
    const h = try getHandle(args[0]);
    const kp = try kwParts(args[1]);
    const min_vk: u64 = if (args[2] == .nil) 0 else try snabbValToKey(args[2]);
    const max_vk: u64 = if (args[3] == .nil) std.math.maxInt(u64) else try snabbValToKey(args[3]);
    var since_ns: i64 = std.math.minInt(i64);
    var until_ns: i64 = std.math.maxInt(i64);
    var limit: usize = 10000;
    if (args.len == 5 and coll.isMap(args[4])) {
        const sv = try coll.mapGet(args[4], try makeKw("", "since"), .nil);
        if (sv != .nil) since_ns = try num.toLong(sv);
        const uv = try coll.mapGet(args[4], try makeKw("", "until"), .nil);
        if (uv != .nil) until_ns = try num.toLong(uv);
        const lv = try coll.mapGet(args[4], try makeKw("", "limit"), .nil);
        if (lv != .nil) limit = @intCast(try num.toLong(lv));
    }

    var out: coll.ValueList = .{};
    const Ctx = struct {
        h: *ReaderHandle,
        out: *coll.ValueList,
        limit: usize,
        failed: ?E = null,
        fn cb(c: *@This(), rd: reader_mod.ResolvedDatom) bool {
            if (c.out.len >= c.limit) return false;
            const m = resolvedToMap(c.h, rd) catch |e| {
                c.failed = e;
                return false;
            };
            c.out.append(m) catch |e| {
                c.failed = e;
                return false;
            };
            return true;
        }
    };
    var ctx = Ctx{ .h = h, .out = &out, .limit = limit };
    h.rd.scanAvet(kp.ns, kp.name, min_vk, max_vk, since_ns, until_ns, &ctx, Ctx.cb);
    if (ctx.failed) |fe| return fe;
    return coll.vectorFrom(out.items());
}

/// (snabb.facts/q query-map) or (snabb.facts/q handle query-map)
fn qF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/q", .{args.len});
    const h = if (args.len == 2) try getHandle(args[0]) else try getDefaultHandle();
    const qm = if (args.len == 2) args[1] else args[0];
    if (!coll.isMap(qm)) return err.throwf(.IllegalArgumentException, "snabb.facts/q: query must be a map", .{});

    const find_v = try coll.mapGet(qm, try makeKw("", "find"), .nil);
    const where_v = try coll.mapGet(qm, try makeKw("", "where"), .nil);
    if (!find_v.is(.vector) or !where_v.is(.vector)) {
        return err.throwf(.IllegalArgumentException, "snabb.facts/q: requires :find and :where vectors", .{});
    }

    const now_ns: i64 = @intCast(sys.nanoTimestamp());
    var since_ns: i64 = std.math.minInt(i64);
    var until_ns: i64 = std.math.maxInt(i64);
    var as_of_ns: ?i64 = null;

    const sv = try coll.mapGet(qm, try makeKw("", "since"), .nil);
    if (sv != .nil) {
        if (sv.is(.string)) since_ns = now_ns - (try parseDurationNs(sv)) else since_ns = try num.toLong(sv);
    }
    const uv = try coll.mapGet(qm, try makeKw("", "until"), .nil);
    if (uv != .nil) until_ns = try num.toLong(uv);
    const aov = try coll.mapGet(qm, try makeKw("", "as-of"), .nil);
    if (aov != .nil) as_of_ns = try num.toLong(aov);

    var q_arena = std.heap.ArenaAllocator.init(gpa);
    defer q_arena.deinit();
    const qa = q_arena.allocator();

    var vt: VarTable = .{};
    const clauses = try parseClauseList(qa, &vt, where_v);

    var rows: std.ArrayListUnmanaged(BindingRow) = .empty;
    defer rows.deinit(qa);
    rows.append(qa, .{}) catch return oom();

    var ectx = EvalCtx{
        .h = h,
        .since_ns = since_ns,
        .until_ns = until_ns,
        .as_of_ns = as_of_ns,
        .alloc = qa,
    };
    try evalClauses(&ectx, clauses, &rows);

    // Project :find vars into a vector of maps keyed by stripped keyword (e.g. ?psi -> :psi).
    const fn_count = coll.vecCount(find_v);
    var find_idxs: [MAX_VARS]usize = undefined;
    var find_kws: [MAX_VARS]Value = undefined;
    if (fn_count > MAX_VARS) return err.throwf(.IllegalArgumentException, "snabb.facts/q: too many :find vars", .{});
    for (0..fn_count) |i| {
        const fv = coll.vecNth(find_v, @intCast(i));
        if (!isLogicVar(fv)) return err.throwf(.IllegalArgumentException, "snabb.facts/q: :find items must be ?vars", .{});
        const name = fv.as(value.Symbol).name.as(value.Str).bytes();
        find_idxs[i] = vt.find(name) orelse try vt.intern(name);
        find_kws[i] = try makeKw("", name[1..]); // strip leading '?'
    }

    var results: coll.ValueList = .{};
    var kvs_buf: [MAX_VARS * 2]Value = undefined;

    for (rows.items) |row| {
        for (0..fn_count) |i| {
            kvs_buf[i * 2] = find_kws[i];
            kvs_buf[i * 2 + 1] = row.get(find_idxs[i]) orelse .nil;
        }
        const m = try coll.mapFromKvs(kvs_buf[0 .. fn_count * 2], false);
        try results.append(m);
    }
    return coll.vectorFrom(results.items());
}

/// Converts a Clojure map {:e :a :v :t :op :producer} into a store.InputDatom,
/// serializing compound EDN values (maps/vectors/sets/lists) into FBBFLAT1 blobs.
fn mapToInputDatom(alloc: std.mem.Allocator, m: Value) E!store_mod.InputDatom {
    if (!coll.isMap(m)) return err.throwf(.IllegalArgumentException, "snabb.facts/emit-sync!: datom must be a map", .{});
    const ev = try coll.mapGet(m, try makeKw("", "e"), .nil);
    const av = try coll.mapGet(m, try makeKw("", "a"), .nil);
    const vv = try coll.mapGet(m, try makeKw("", "v"), .nil);
    const tv = try coll.mapGet(m, try makeKw("", "t"), .nil);
    const opv = try coll.mapGet(m, try makeKw("", "op"), .nil);
    const pv = try coll.mapGet(m, try makeKw("", "producer"), .nil);

    const eid = try entityArg(ev);
    const kp = try kwParts(av);
    const tx_ns: i64 = if (tv == .nil) @intCast(sys.nanoTimestamp()) else try num.toLong(tv);
    const producer: u16 = if (pv == .nil) 0 else @intCast(try num.toLong(pv));

    var op: fmt.OpKind = .assert;
    if (opv.is(.keyword)) {
        const on = (try kwParts(opv)).name;
        if (std.mem.eql(u8, on, "retract")) op = .retract else if (std.mem.eql(u8, on, "keyframe")) op = .keyframe else if (std.mem.eql(u8, on, "tombstone")) op = .tombstone;
    }

    var val_kind: fmt.ValKind = .snabb_imm;
    var val_raw: u64 = fmt.SNABB_NIL;
    var payload: []const u8 = &.{};

    if (!vv.isObj()) {
        val_kind = .snabb_imm;
        val_raw = vv.bits();
    } else switch (vv.obj().tag) {
        .string => {
            val_kind = .snabb_leaf;
            val_raw = fmt.SNABB_TAG_STRING;
            payload = str.bytesOf(vv);
        },
        .double => {
            val_kind = .f64_inline;
            val_raw = @bitCast(vv.as(value.Double).v);
        },
        .long => {
            val_kind = .snabb_leaf;
            val_raw = fmt.SNABB_TAG_LONG;
            const buf = alloc.alloc(u8, 8) catch return oom();
            std.mem.writeInt(i64, buf[0..8], vv.as(value.Long).v, .little);
            payload = buf;
        },
        .keyword => {
            val_kind = .kw_id;
            const vkp = try kwParts(vv);
            const buf = alloc.alloc(u8, vkp.ns.len + 1 + vkp.name.len) catch return oom();
            @memcpy(buf[0..vkp.ns.len], vkp.ns);
            buf[vkp.ns.len] = 0;
            @memcpy(buf[vkp.ns.len + 1 ..], vkp.name);
            payload = buf;
        },
        else => {
            // Compound EDN value (vector, map, set, list) -> FBBFLAT1 blob!
            val_kind = .flat_blob;
            val_raw = 0;
            payload = try lib_flat.encodeToAlloc(alloc, vv);
        },
    }

    return .{
        .tx_ns = tx_ns,
        .entity = eid,
        .attr_ns = kp.ns,
        .attr_name = kp.name,
        .val_kind = val_kind,
        .val_raw = val_raw,
        .payload = payload,
        .op = op,
        .producer = producer,
        .flags = fmt.FLAG_DURABLE_SYNC,
    };
}

/// (snabb.facts/emit-sync! [sock-path] datoms-vec) -> assigned tx_seq
fn emitSyncF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/emit-sync!", .{args.len});
    var sbuf: [sys.max_path_bytes]u8 = undefined;
    const sock = if (args.len == 2) blk: {
        if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "snabb.facts/emit-sync!: sock path must be string", .{});
        break :blk str.bytesOf(args[0]);
    } else wire_mod.defaultSockPath(&sbuf) catch return err.throwf(.IOException, "snabb.facts/emit-sync!: sock path too long", .{});
    const vec = if (args.len == 2) args[1] else args[0];
    if (!vec.is(.vector)) return err.throwf(.IllegalArgumentException, "snabb.facts/emit-sync!: datoms must be a vector", .{});

    var tmp_arena = std.heap.ArenaAllocator.init(gpa);
    defer tmp_arena.deinit();
    const ta = tmp_arena.allocator();

    const n = coll.vecCount(vec);
    const items = ta.alloc(store_mod.InputDatom, n) catch return oom();
    for (0..n) |i| {
        items[i] = try mapToInputDatom(ta, coll.vecNth(vec, @intCast(i)));
    }
    const seq = wire_mod.clientCommitSync(ta, sock, items) catch |e|
        return err.throwf(.IOException, "snabb.facts/emit-sync!: {s}", .{@errorName(e)});
    return num.makeLong(@intCast(seq));
}

/// (snabb.facts/forget! [sock-path] entity-id) -> removed datoms count
fn forgetF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/forget!", .{args.len});
    var sbuf: [sys.max_path_bytes]u8 = undefined;
    const sock = if (args.len == 2) str.bytesOf(args[0]) else wire_mod.defaultSockPath(&sbuf) catch return err.throwf(.IOException, "sock path too long", .{});
    const eid = try entityArg(if (args.len == 2) args[1] else args[0]);
    const removed = wire_mod.clientForgetEntity(sock, eid) catch |e|
        return err.throwf(.IOException, "snabb.facts/forget!: {s}", .{@errorName(e)});
    return num.makeLong(@intCast(removed));
}

fn sealF(args: []Value) E!Value {
    if (args.len > 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/seal!", .{args.len});
    var sbuf: [sys.max_path_bytes]u8 = undefined;
    const sock = if (args.len == 1) str.bytesOf(args[0]) else wire_mod.defaultSockPath(&sbuf) catch return err.throwf(.IOException, "sock path too long", .{});
    wire_mod.clientSeal(sock) catch |e| return err.throwf(.IOException, "snabb.facts/seal!: {s}", .{@errorName(e)});
    return .true;
}

fn statusF(args: []Value) E!Value {
    if (args.len > 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/status", .{args.len});
    var sbuf: [sys.max_path_bytes]u8 = undefined;
    const sock = if (args.len == 1) str.bytesOf(args[0]) else wire_mod.defaultSockPath(&sbuf) catch return err.throwf(.IOException, "sock path too long", .{});
    const rep = wire_mod.clientStatus(sock) catch |e| return err.throwf(.IOException, "snabb.facts/status: {s}", .{@errorName(e)});
    const kvs = [_]Value{
        try makeKw("", "manifest-gen"),              Value.makeFix(@intCast(rep.manifest_gen)),
        try makeKw("", "sealed-count"),              Value.makeFix(@intCast(rep.sealed_count)),
        try makeKw("", "hot-datoms"),                try num.makeLong(@intCast(rep.hot_datoms)),
        try makeKw("", "total-tx-seq"),              try num.makeLong(@intCast(rep.total_tx_seq)),
        try makeKw("", "rejected-privacy"),          try num.makeLong(@intCast(rep.rejected_privacy)),
        try makeKw("", "recovered-dropped-batches"), try num.makeLong(@intCast(rep.recovered_dropped_batches)),
    };
    return coll.mapFromKvs(&kvs, false);
}

/// (snabb.facts/watch opts callback): subscribes to factd.sock notifications (zero polling)
/// and invokes (callback {:e :a :v :t :tx}) for each new matching datom.
/// opts: {:sock path :dir path :attrs #{:kw ...} :max-events N}
fn watchF(args: []Value) E!Value {
    if (args.len != 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/watch", .{args.len});
    const opts = args[0];
    const cb_fn = args[1];
    if (!coll.isMap(opts)) return err.throwf(.IllegalArgumentException, "snabb.facts/watch: opts must be a map", .{});

    var sbuf: [sys.max_path_bytes]u8 = undefined;
    const sv = try coll.mapGet(opts, try makeKw("", "sock"), .nil);
    const sock = if (sv.is(.string)) str.bytesOf(sv) else wire_mod.defaultSockPath(&sbuf) catch return err.throwf(.IOException, "sock path too long", .{});

    var dbuf: [sys.max_path_bytes]u8 = undefined;
    const dv = try coll.mapGet(opts, try makeKw("", "dir"), .nil);
    const dir = if (dv.is(.string)) str.bytesOf(dv) else wire_mod.defaultStateDir(&dbuf) catch return err.throwf(.IOException, "dir path too long", .{});

    const attrs_v = try coll.mapGet(opts, try makeKw("", "attrs"), .nil);
    const max_v = try coll.mapGet(opts, try makeKw("", "max-events"), .nil);
    const max_events: usize = if (max_v == .nil) std.math.maxInt(usize) else @intCast(try num.toLong(max_v));

    const hid = try allocHandle(dir);
    defer {
        handles[hid].rd.close();
        handles[hid].blob_arena.deinit();
        handles[hid].in_use = false;
    }
    const h = &handles[hid];
    var last_tx_seq: u64 = 0;
    if (h.rd.hot) |*hot| last_tx_seq = hot.watermark().max_tx_seq;

    const fd = wire_mod.connectUnix(sock) catch |e| return err.throwf(.IOException, "snabb.facts/watch connect: {s}", .{@errorName(e)});
    defer sys.close(fd);
    wire_mod.sendFrame(fd, .subscribe, 0, &.{}) catch |e| return err.throwf(.IOException, "snabb.facts/watch subscribe: {s}", .{@errorName(e)});

    var delivered: usize = 0;
    while (delivered < max_events) {
        var note: wire_mod.WireNotify = undefined;
        wire_mod.readExactSock(fd, std.mem.asBytes(&note)) catch break;
        if (note.magic != wire_mod.WIRE_MAGIC) break;
        h.rd.refresh() catch {};

        // Emit all datoms with tx_seq > the floor seen before this note.
        // Sealed T-logs are in time order, not tx_seq order, so the floor is
        // fixed for the whole scan and the new maximum is kept aside.
        const EmitCtx = struct {
            h: *ReaderHandle,
            floor_seq: u64,
            last_seq: *u64,
            attrs_v: Value,
            cb_fn: Value,
            delivered: *usize,
            max_events: usize,
            failed: ?E = null,
            fn onDatom(c: *@This(), rd: reader_mod.ResolvedDatom) bool {
                if (c.delivered.* >= c.max_events) return false;
                if (rd.datom.tx_seq <= c.floor_seq) return true;
                if (rd.datom.tx_seq > c.last_seq.*) c.last_seq.* = rd.datom.tx_seq;
                const m = resolvedToMap(c.h, rd) catch |e| {
                    c.failed = e;
                    return false;
                };
                if (c.attrs_v != .nil) {
                    const ak = coll.mapGet(m, makeKw("", "a") catch return false, .nil) catch return false;
                    if (eq.isSet(c.attrs_v)) {
                        const found = coll.mapGet(eq.setMap(c.attrs_v), ak, .nil) catch return false;
                        if (found == .nil) return true;
                    }
                }
                _ = eval.call(c.cb_fn, &.{m}) catch |e| {
                    c.failed = e;
                    return false;
                };
                c.delivered.* += 1;
                return c.delivered.* < c.max_events;
            }
        };
        var ec = EmitCtx{
            .h = h,
            .floor_seq = last_tx_seq,
            .last_seq = &last_tx_seq,
            .attrs_v = attrs_v,
            .cb_fn = cb_fn,
            .delivered = &delivered,
            .max_events = max_events,
        };
        h.rd.scanTimeRange(note.tx_ns - std.time.ns_per_s, std.math.maxInt(i64), null, null, &ec, EmitCtx.onDatom);
        if (ec.failed) |fe| return fe;
    }
    return Value.makeFix(@intCast(delivered));
}

/// Tier A ring helpers for Clojure producers (segel/skal/tern/varv).
fn ringOpenF(args: []Value) E!Value {
    if (args.len < 1 or args.len > 2) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/ring-open", .{args.len});
    const name = if (args[0].is(.string)) str.bytesOf(args[0]) else return err.throwf(.IllegalArgumentException, "ring-open: name must be string", .{});
    const prod: u16 = if (args.len == 2) @intCast(try num.toLong(args[1])) else 0;
    var pbuf: [sys.max_path_bytes]u8 = undefined;
    const path = if (std.mem.indexOfScalar(u8, name, '/') != null)
        name
    else
        wire_mod.defaultRingPath(&pbuf, name) catch return err.throwf(.IOException, "ring path too long", .{});
    for (&ring_handles, 0..) |*rh, i| {
        if (!rh.in_use) {
            rh.ring = ring_mod.SpscRing.openOrCreate(path, @fromBackingInt(@intCast(prod))) catch |e|
                return err.throwf(.IOException, "snabb.facts/ring-open: {s}", .{@errorName(e)});
            rh.in_use = true;
            return Value.makeFix(@intCast(i));
        }
    }
    return err.throwf(.IllegalStateException, "snabb.facts: too many open rings", .{});
}

fn ringPushF(args: []Value) E!Value {
    if (args.len < 4 or args.len > 5) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/ring-push!", .{args.len});
    const id = try num.toLong(args[0]);
    if (id < 0 or id >= MAX_RINGS or !ring_handles[@intCast(id)].in_use) return err.throwf(.IllegalArgumentException, "invalid ring handle", .{});
    const rh = &ring_handles[@intCast(id)];
    const eid = try entityArg(args[1]);
    const kp = try kwParts(args[2]);
    const v = args[3];
    var op: fmt.OpKind = .assert;
    if (args.len == 5 and args[4].is(.keyword)) {
        const on = (try kwParts(args[4])).name;
        if (std.mem.eql(u8, on, "retract")) op = .retract else if (std.mem.eql(u8, on, "keyframe")) op = .keyframe;
    }
    const now_ns: i64 = @intCast(sys.nanoTimestamp());
    const ok = if (v.isFix())
        rh.ring.pushInt(now_ns, eid, kp.ns, kp.name, v.fix(), op)
    else if (v.is(.long))
        rh.ring.pushInt(now_ns, eid, kp.ns, kp.name, v.as(value.Long).v, op)
    else if (v.is(.double))
        rh.ring.pushFloat(now_ns, eid, kp.ns, kp.name, v.as(value.Double).v, op)
    else if (v == .true or v == .false)
        rh.ring.pushBool(now_ns, eid, kp.ns, kp.name, v == .true, op)
    else if (v.is(.string))
        rh.ring.pushStr(now_ns, eid, kp.ns, kp.name, str.bytesOf(v), op)
    else blk: {
        const flat = try lib_flat.encodeToAlloc(gpa, v);
        defer gpa.free(flat);
        break :blk rh.ring.pushFlatBlob(now_ns, eid, kp.ns, kp.name, flat, op);
    };
    return Value.bool_(ok);
}

fn ringCloseF(args: []Value) E!Value {
    if (args.len != 1) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.facts/ring-close!", .{args.len});
    const id = try num.toLong(args[0]);
    if (id < 0 or id >= MAX_RINGS or !ring_handles[@intCast(id)].in_use) return .false;
    ring_handles[@intCast(id)].ring.close();
    ring_handles[@intCast(id)].in_use = false;
    return .true;
}

fn scrubUrlF(args: []Value) E!Value {
    if (args.len != 1 or !args[0].is(.string)) return err.throwf(.IllegalArgumentException, "snabb.facts/scrub-url expects 1 string", .{});
    const u = str.bytesOf(args[0]);
    var buf: [4096]u8 = undefined;
    const out = privacy.scrubUrl(u, &buf);
    return str.fromBytes(out);
}

fn allowedEnvF(args: []Value) E!Value {
    if (args.len != 1 or !args[0].is(.string)) return err.throwf(.IllegalArgumentException, "snabb.facts/allowed-env? expects 1 string", .{});
    return Value.bool_(privacy.isAllowedEnvKey(str.bytesOf(args[0])));
}

pub const entries = [_]Entry{
    .{ .name = "snabb.facts/open", .f = openF },
    .{ .name = "snabb.facts/close!", .f = closeF },
    .{ .name = "snabb.facts/refresh!", .f = refreshF },
    .{ .name = "snabb.facts/stats", .f = statsF },
    .{ .name = "snabb.facts/entity-id", .f = entityIdF },
    .{ .name = "snabb.facts/entity", .f = entityF },
    .{ .name = "snabb.facts/as-of", .f = asOfF },
    .{ .name = "snabb.facts/range", .f = rangeF },
    .{ .name = "snabb.facts/avet-range", .f = avetRangeF },
    .{ .name = "snabb.facts/q", .f = qF },
    .{ .name = "snabb.facts/emit-sync!", .f = emitSyncF },
    .{ .name = "snabb.facts/forget!", .f = forgetF },
    .{ .name = "snabb.facts/seal!", .f = sealF },
    .{ .name = "snabb.facts/status", .f = statusF },
    .{ .name = "snabb.facts/watch", .f = watchF },
    .{ .name = "snabb.facts/ring-open", .f = ringOpenF },
    .{ .name = "snabb.facts/ring-push!", .f = ringPushF },
    .{ .name = "snabb.facts/ring-close!", .f = ringCloseF },
    .{ .name = "snabb.facts/scrub-url", .f = scrubUrlF },
    .{ .name = "snabb.facts/allowed-env?", .f = allowedEnvF },
};

// ---------------------------------------------------------------------------
// Gate 5 Unit Test: PROT_READ pre-hash safety (0 SIGSEGV on eq.hasheq)
// ---------------------------------------------------------------------------
test "snabb.facts PROT_READ pre-hashed Str/Double/Long hash parity & 0 SIGSEGV" {
    const linux = std.os.linux;
    var rnd: [8]u8 = undefined;
    _ = linux.getrandom(&rnd, rnd.len, 0);
    var dbuf: [128]u8 = undefined;
    const dir = try std.fmt.bufPrint(&dbuf, "/tmp/snabb-facts-ro-{x}", .{std.mem.readInt(u64, &rnd, .little)});
    defer {
        var pbuf: [256]u8 = undefined;
        if (std.fmt.bufPrintSentinel(&pbuf, "{s}/manifest.bin", .{dir}, 0)) |p| _ = linux.unlink(p) else |_| {}
        for (1..5) |id| {
            if (std.fmt.bufPrintSentinel(&pbuf, "{s}/seg-{d:0>6}.hot", .{ dir, id }, 0)) |p| _ = linux.unlink(p) else |_| {}
            if (std.fmt.bufPrintSentinel(&pbuf, "{s}/seg-{d:0>6}.sealed", .{ dir, id }, 0)) |p| _ = linux.unlink(p) else |_| {}
        }
        if (std.fmt.bufPrintSentinel(&pbuf, "{s}", .{dir}, 0)) |p| _ = linux.rmdir(p) else |_| {}
    }

    var w = try store_mod.StoreWriter.open(std.testing.allocator, dir, .{
        .hot_max_datoms = 2048,
        .hot_max_arena = 256 * 1024,
        .hot_max_dict = 64,
        .hot_max_batches = 64,
        .fsync_enabled = false,
    });
    defer w.close();

    var sbuf: [32]u8 = undefined;
    for (0..500) |i| {
        const s = try std.fmt.bufPrint(&sbuf, "chrome-tab-{d}-🚀", .{i});
        const eid = fmt.entityIdInt("test/ro", @intCast(i));
        _ = try w.appendBatch(&.{
            .{ .tx_ns = @intCast(i * 100), .entity = eid, .attr_ns = "test", .attr_name = "label", .val_kind = .snabb_leaf, .val_raw = fmt.SNABB_TAG_STRING, .payload = s },
        }, false);
    }
    try w.sealCurrentHot();

    var rd = try reader_mod.StoreReader.open(std.testing.allocator, dir);
    defer rd.close();

    // Every mapped segment is PROT_READ | MAP_SHARED. Hashing every SnabbStr via
    // snabb's real eq.hasheq MUST NOT write to the header (would SIGSEGV!) and
    // MUST match Clojure's Murmur3 hash bit-for-bit!
    for (0..500) |i| {
        const s = try std.fmt.bufPrint(&sbuf, "chrome-tab-{d}-🚀", .{i});
        const eid = fmt.entityIdInt("test/ro", @intCast(i));
        const res = rd.latestAttrAsOf(eid, "test", "label", std.math.maxInt(i64)).?;
        const ptr = res.leafPtr().?;
        const sv = Value.from(@intFromPtr(ptr));
        const h_got = try eq.hasheq(sv);
        const h_want = fmt.snabbHashStr(s);
        try std.testing.expectEqual(h_want, h_got);
        try std.testing.expectEqualStrings(s, sv.as(value.Str).bytes());
    }
}
