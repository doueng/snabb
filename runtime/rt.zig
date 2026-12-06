//! Runtime glue: metadata, invoking non-fn values, class-of, the current
//! namespace, print limits, loading source and require.
const std = @import("std");
const sys = @import("sys.zig");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const eq = @import("eq.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const eval = @import("eval.zig");
const classes = @import("classes.zig");
const printer = @import("printer.zig");
const reader = @import("reader.zig");
const analyze = @import("analyze.zig");
const limits = @import("limits.zig");
const Value = value.Value;
const E = err.Error;

pub var ns_var: *value.Var = undefined;
pub var print_length_var: *value.Var = undefined;
pub var print_level_var: *value.Var = undefined;
pub var print_ns_maps_var: *value.Var = undefined;
pub var print_meta_var: *value.Var = undefined;
pub var print_readably_var: *value.Var = undefined;
pub var flush_on_newline_var: *value.Var = undefined;
pub var out_var: *value.Var = undefined;
pub var file_var: *value.Var = undefined;
pub var unbound_class: Value = .nil;
pub var booting: bool = false;
pub var data_readers_var: *value.Var = undefined;
pub var default_reader_var: *value.Var = undefined;

pub fn currentNs() *value.Namespace {
    const v = eval.deref(ns_var) catch return ns.user;
    if (v.is(.namespace)) return v.as(value.Namespace);
    return ns.user;
}

pub const Limit = enum { length, level };

pub fn printLimit(which: Limit) E!?i64 {
    const v = try eval.deref(if (which == .length) print_length_var else print_level_var);
    if (v == .nil or v == .unbound) return null;
    if (!num.isNumber(v)) return null;
    return try num.toLong(v);
}

// ---------------------------------------------------------------- metadata

pub fn meta(v: Value) E!Value {
    if (!v.isObj()) return .nil;
    return switch (v.obj().tag) {
        .symbol => v.as(value.Symbol).meta,
        .list => v.as(value.List).meta,
        .cons => v.as(value.Cons).meta,
        .lazy_seq => v.as(value.LazySeq).meta,
        .vector => v.as(value.Vector).meta,
        .array_map, .shape_map, .hash_map, .sorted_map => coll.mapMeta(v),
        .hash_set => v.as(value.HashSet).meta,
        .sorted_set => v.as(value.SortedSet).meta,
        .fn_ => v.as(value.Fn).meta,
        .native => v.as(value.Native).meta,
        .var_ => varMeta(v.as(value.Var)),
        .namespace => v.as(value.Namespace).meta,
        .atom => v.as(value.Atom).meta,
        .record => {
            // A reify or proxy with a meta method answers for itself.
            if (!v.as(value.Record).class.record) if (try objMethod(v, "meta")) |f| return callObjMethod(f, v, &.{});
            return v.as(value.Record).meta;
        },
        .arr_seq => v.as(value.ArrSeq).meta,
        .vec_seq => v.as(value.VecSeq).meta,
        .chunked_cons => v.as(value.ChunkedCons).meta,
        .range => v.as(value.Range).meta,
        else => .nil,
    };
}

/// bb's metadata for the public vars of its built-in namespaces
/// (runtime/clj/meta.edn, from bb gen-meta), read on first use.
const builtin_meta_src = @embedFile("clj/meta.edn");
pub var builtin_meta: Value = .unbound;

/// A var's metadata. A built-in var's is bb's entry for it, with what the
/// runtime set (core.clj's defn, alter-meta!) kept where bb has no key.
fn varMeta(v: *value.Var) E!Value {
    if (v.meta_done) return v.meta;
    v.meta_done = true;
    const nsname = ns.nsName(v.ns);
    if (!std.mem.startsWith(u8, nsname, "clojure.")) return v.meta;
    if (builtin_meta == .unbound) {
        var r = reader.Reader{ .src = builtin_meta_src };
        builtin_meta = (try r.read()) orelse .nil;
    }
    const per = try get(builtin_meta, Value.fromObj(v.ns.name), .nil);
    if (per == .nil) return v.meta;
    var m = try get(per, Value.fromObj(v.sym), .nil);
    if (m == .nil) return v.meta;
    if (v.meta != .nil) {
        const kvs = try coll.mapKvs(v.meta);
        var i: usize = 0;
        while (i < kvs.len) : (i += 2) {
            if (try coll.mapFind(m, kvs[i]) == null) m = try coll.mapAssoc(m, kvs[i], kvs[i + 1]);
        }
    }
    m = try coll.mapAssoc(m, try ns.kw("ns"), Value.fromObj(v.ns));
    m = try coll.mapAssoc(m, try ns.kw("name"), Value.fromObj(v.sym));
    v.meta = m;
    @import("gc.zig").writeBarrier(@intFromPtr(v));
    return m;
}

pub fn withMeta(v: Value, m: Value) E!Value {
    if (!v.isObj()) return cantMeta(v);
    if (v.is(.record) and !v.as(value.Record).class.record) {
        if (try objMethod(v, "withMeta")) |f| return callObjMethod(f, v, &.{m});
    }
    switch (v.obj().tag) {
        .symbol => {
            const s = v.as(value.Symbol);
            const r = try heap.alloc(value.Symbol, 0);
            r.* = s.*;
            r.h.flags = 0;
            r.meta = m;
            return Value.fromObj(r);
        },
        .list => {
            const r = try heap.alloc(value.List, 0);
            r.* = v.as(value.List).*;
            r.meta = m;
            return Value.fromObj(r);
        },
        .cons => {
            const r = try heap.alloc(value.Cons, 0);
            r.* = v.as(value.Cons).*;
            r.meta = m;
            return Value.fromObj(r);
        },
        .vector => {
            const r = try heap.alloc(value.Vector, 0);
            r.* = v.as(value.Vector).*;
            r.meta = m;
            return Value.fromObj(r);
        },
        .map_entry => return withMeta(try coll.vectorFrom(&.{ coll.vecNth(v, 0), coll.vecNth(v, 1) }), m),
        .array_map, .shape_map, .hash_map, .sorted_map => return coll.withMetaMap(v, m),
        .hash_set => return coll.setFromMap(v.as(value.HashSet).map, m),
        .sorted_set => return coll.sortedSet(v.as(value.SortedSet).map, m),
        .fn_ => {
            const f = v.as(value.Fn);
            const r = try heap.alloc(value.Fn, @as(usize, f.len) * 8);
            r.proto = f.proto;
            r.len = f.len;
            @memcpy(r.closed(), f.closed());
            r.meta = m;
            return Value.fromObj(r);
        },
        .native => {
            const r = try heap.alloc(value.Native, 0);
            r.* = v.as(value.Native).*;
            r.meta = m;
            return Value.fromObj(r);
        },
        .record => {
            const rec = v.as(value.Record);
            const r = try heap.alloc(value.Record, @as(usize, rec.len) * 8);
            r.class = rec.class;
            r.ext = rec.ext;
            r.len = rec.len;
            @memcpy(r.fields(), rec.fields());
            r.meta = m;
            return Value.fromObj(r);
        },
        .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .range, .str_seq => {
            const s = try seq.seq(v);
            if (s == .nil) return withMeta(coll.empty_list, m);
            const items = try seq.toSlice(s);
            const l = try coll.listFrom(items);
            return withMeta(l, m);
        },
        else => return cantMeta(v),
    }
}

fn cantMeta(v: Value) E!Value {
    var b = str.Builder{};
    try printer.className(&b, v);
    return err.throwf(.ClassCastException, "class {s} cannot be cast to class clojure.lang.IObj", .{b.slice()});
}

/// The reader's ^: merge m into x's metadata.
pub fn varyMeta(x: Value, m: Value) E!Value {
    var cur = try meta(x);
    if (cur == .nil) return withMeta(x, m);
    const kvs = try coll.mapKvs(m);
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) cur = try coll.mapAssoc(cur, kvs[i], kvs[i + 1]);
    return withMeta(x, cur);
}

pub fn dissocLocation(m: Value) E!Value {
    if (!coll.isMap(m)) return m;
    var r = m;
    r = try coll.mapDissoc(r, try ns.kw("line"));
    r = try coll.mapDissoc(r, try ns.kw("column"));
    return r;
}

// ---------------------------------------------------------------- reader support

pub fn makeRegex(src: Value) E!Value {
    const r = try heap.alloc(value.Regex, 0);
    r.src = src;
    r.prog = null;
    r.md = null;
    r.flags = 0;
    r.groups = 0;
    return Value.fromObj(r);
}

/// #uuid and #inst read as values; another tag reads as its form.
pub fn taggedLiteral(tag: Value, form: Value) E!Value {
    if (tag.is(.symbol) and ns.symNs(tag) == null) {
        if (try @import("lib_host.zig").readTagged(ns.symName(tag), form)) |v| return v;
    }
    return form;
}

/// #?@ splicing: a marker the enclosing collection reader spreads.
pub fn markSplice(v: Value) E!Value {
    const r = try heap.alloc(value.Reduced, 0);
    r.h.aux = 1;
    r.val = v;
    return Value.fromObj(r);
}

pub fn isUnquote(form: Value, name: []const u8) bool {
    if (!form.is(.list)) return false;
    const l = form.as(value.List);
    if (l.count == 0 or !l.first.is(.symbol)) return false;
    const s = l.first;
    const sn = ns.symNs(s) orelse return false;
    return std.mem.eql(u8, sn, "clojure.core") and std.mem.eql(u8, ns.symName(s), name);
}

pub fn second(form: Value) E!Value {
    return seq.first(try seq.next(form));
}

pub fn seqToSlice(v: Value) E![]Value {
    return seq.toSlice(v);
}

pub fn seqToList(v: Value) E!Value {
    return coll.listFrom(try seq.toSlice(v));
}

/// How syntax quote qualifies a symbol: specials and & stay bare, a
/// class name becomes its full name, anything else is qualified by the
/// var it resolves to, or by the current namespace.
pub fn syntaxQuoteSymbol(form: Value) E!Value {
    const s = form.as(value.Symbol);
    const name = ns.symName(form);
    if (s.ns != .nil) {
        const nsname = ns.symNs(form).?;
        const target = ns.resolveNs(currentNs(), try ns.intern(null, nsname));
        if (target) |t| return Value.fromObj(try ns.intern(ns.nsName(t), name));
        // An array class, String/1, names its component class in full.
        if (name.len == 1 and name[0] >= '1' and name[0] <= '9') {
            const c: ?Value = if (ns.lookup(currentNs(), try ns.intern(null, nsname))) |m| (if (m.is(.class)) m else null) else if (classes.byName(nsname)) |k| Value.fromObj(k) else null;
            if (c) |cv| return Value.fromObj(try ns.intern(cv.as(value.Class).name.as(value.Str).bytes(), name));
        }
        return form;
    }
    if (analyze.isSpecial(s) or std.mem.eql(u8, name, "&")) return Value.fromObj(s.base);
    if (name.len > 1 and name[name.len - 1] == '.') {
        // (Foo.) of a class in scope names it in full: user.Foo.
        const cname = name[0 .. name.len - 1];
        const c: ?Value = if (ns.lookup(currentNs(), try ns.intern(null, cname))) |m| (if (m.is(.class)) m else null) else null;
        if (c) |cv| {
            var buf: [512]u8 = undefined;
            const full = std.fmt.bufPrint(&buf, "{s}.", .{cv.as(value.Class).name.as(value.Str).bytes()}) catch return Value.fromObj(s.base);
            return Value.fromObj(try ns.intern(null, full));
        }
        return Value.fromObj(s.base);
    }
    if (name.len > 0 and name[0] == '.') return Value.fromObj(s.base);
    // A dotted name is a class or namespace name: Clojure leaves it as is.
    if (std.mem.indexOfScalar(u8, name, '.')) |dot| if (dot > 0) {
        if (classes.byName(name)) |c| return Value.fromObj(try ns.intern(null, c.name.as(value.Str).bytes()));
        return Value.fromObj(s.base);
    };
    if (ns.lookup(currentNs(), s)) |m| {
        if (m.is(.var_)) {
            const v = m.as(value.Var);
            return Value.fromObj(try ns.intern(ns.nsName(v.ns), name));
        }
        if (m.is(.class)) return Value.fromObj(try ns.intern(null, m.as(value.Class).name.as(value.Str).bytes()));
    }
    if (ns.data(currentNs()).excludes.get(s.base) == null) {
        if (classes.byName(name)) |c| return Value.fromObj(try ns.intern(null, c.name.as(value.Str).bytes()));
    }
    return Value.fromObj(try ns.intern(ns.nsName(currentNs()), name));
}

// ---------------------------------------------------------------- classes

pub fn classOf(v: Value) E!Value {
    if (v == .nil) return .nil;
    if (v.isFix()) return classes.val(.Long);
    if (v.isChar()) return classes.val(.Character);
    if (v == .true or v == .false) return classes.val(.Boolean);
    if (!v.isObj()) return classes.val(.Object);
    const id: classes.Id = switch (v.obj().tag) {
        .long => switch (num.widthOf(v)) {
            .byte => .Byte,
            .short => .Short,
            else => .Long,
        },
        .double => .Double,
        .ratio => .Ratio,
        .bigint => .BigInt,
        .bigdec => .BigDecimal,
        .string => .String,
        .symbol => .Symbol,
        .keyword => .Keyword,
        .list => if (v.as(value.List).count == 0) .EmptyList else .PersistentList,
        .cons => .Cons,
        .lazy_seq => .LazySeq,
        .chunked_cons => .ChunkedCons,
        .chunk => .ArrayChunk,
        .vector => .PersistentVector,
        .map_entry => .MapEntry,
        .array_map, .shape_map => .PersistentArrayMap,
        .hash_map => .PersistentHashMap,
        .hash_set => .PersistentHashSet,
        .sorted_map => .PersistentTreeMap,
        .sorted_set => .PersistentTreeSet,
        .arr_seq => .ArraySeq,
        .vec_seq => .VectorSeq,
        .str_seq => .StringSeq,
        // An endless (range) is Clojure's (iterate inc' 0).
        .range => if (v.as(value.Range).count < 0) .Iterate else .LongRange,
        .fn_, .native => if (try isMultiFn(v)) .MultiFn else .Fn,
        .var_ => .SciVar,
        .namespace => .Namespace,
        .atom => if (v.obj().aux == 1) .Object else .Atom, // aux 1: (Object.), a lock
        .volatile_ => .Volatile,
        .delay => switch (v.as(value.Delay).kind) {
            0 => .Delay,
            1 => .Future,
            else => .Promise,
        },
        .reduced => .Reduced,
        .exception => return Value.fromObj(v.as(value.Exception).class),
        .class => .Class,
        .regex => .Pattern,
        .matcher => .Matcher,
        .record => return Value.fromObj(v.as(value.Record).class),
        .transient => switch (v.as(value.Transient).kind) {
            0 => .TransientVector,
            1 => .TransientMap,
            else => .TransientSet,
        },
        .string_builder => .StringBuilder,
        .array => switch (v.as(value.Array).kind) {
            1 => .LongArray,
            2 => .ByteArray,
            3 => .CharArray,
            4 => .DoubleArray,
            5 => .IntArray,
            6 => .BooleanArray,
            7 => .ShortArray,
            8 => .FloatArray,
            9 => .StringArray,
            else => .ObjectArray,
        },
        else => .Object,
    };
    return classes.val(id);
}

/// The fn implementing interface method name on a deftype, defrecord or
/// reify instance, or null when it has none.
pub fn objMethod(x: Value, name: []const u8) E!?Value {
    if (!x.is(.record)) return null;
    return objMethodKw(x, try methodKeyword(name));
}

/// objMethod by the method's keyword, as protocol dispatch has it.
pub fn objMethodKw(x: Value, kw: Value) E!?Value {
    if (!x.is(.record)) return null;
    std.debug.assert(kw.is(.keyword));
    const r = x.as(value.Record);
    const m = if (r.class.kind == 2) r.fields()[0] else r.class.methods;
    if (m == .nil) return null;
    const f = try coll.mapGet(m, kw, .unbound);
    return if (f == .unbound) null else f;
}

/// Interned keywords of method names, so a lookup on the hot paths (get on
/// a record asks for valAt) neither allocates nor interns. A slot is
/// trusted only when its keyword's name is the name asked for.
var method_kws: [64]Value = @splat(.nil);

fn methodKeyword(name: []const u8) E!Value {
    std.debug.assert(name.len > 0);
    const slot = (name.len *% 31 +% name[0] *% 7 +% name[name.len - 1]) & (method_kws.len - 1);
    const c = method_kws[slot];
    if (c != .nil and std.mem.eql(u8, c.as(value.Keyword).sym.name.as(value.Str).bytes(), name)) return c;
    const k = try ns.keyword(.nil, try str.fromBytes(name));
    method_kws[slot] = k;
    return k;
}

/// Call an interface method fn with this before args.
pub fn callObjMethod(f: Value, this: Value, args: []const Value) E!Value {
    var buf: [limits.method_args_max + 1]Value = undefined;
    if (args.len + 1 > buf.len) return err.throwf(.IllegalArgumentException, "too many arguments to a method ({d})", .{args.len});
    buf[0] = this;
    @memcpy(buf[1 .. args.len + 1], args);
    return eval.call(f, buf[0 .. args.len + 1]);
}

/// User classes from defrecord and deftype, by short or full name.
pub var record_classes: [512]Value = undefined;
pub var record_count: u32 = 0;

pub fn registerClass(c: Value) E!void {
    if (record_count == record_classes.len) return err.throwf(.IllegalStateException, "too many record types", .{});
    record_classes[record_count] = c;
    record_count += 1;
}

pub fn recordClass(name: []const u8) ?Value {
    var i = record_count;
    while (i > 0) {
        i -= 1;
        const c = record_classes[i];
        const full = c.as(value.Class).name.as(value.Str).bytes();
        if (std.mem.eql(u8, full, name)) return c;
    }
    i = record_count;
    while (i > 0) {
        i -= 1;
        const c = record_classes[i];
        const full = c.as(value.Class).name.as(value.Str).bytes();
        const dot = std.mem.lastIndexOfScalar(u8, full, '.') orelse continue;
        if (std.mem.eql(u8, full[dot + 1 ..], name)) {
            // Only in the namespace that defined it.
            const nsn = ns.nsName(currentNs());
            if (full.len > nsn.len and std.mem.startsWith(u8, full, nsn) and full[nsn.len] == '.') return c;
            var munged: [256]u8 = undefined;
            if (nsn.len <= munged.len) {
                for (nsn, 0..) |ch, k| munged[k] = if (ch == '-') '_' else ch;
                if (full.len > nsn.len and std.mem.startsWith(u8, full, munged[0..nsn.len]) and full[nsn.len] == '.') return c;
            }
        }
    }
    return null;
}

var class_name_buf: [256]u8 = undefined;

/// Clojure's munge of a name into a class name part (inc, even? -> even_QMARK_).
fn munge(b: *str.Builder, name: []const u8) E!void {
    for (name) |ch| try b.append(switch (ch) {
        '-' => "_",
        '?' => "_QMARK_",
        '!' => "_BANG_",
        '*' => "_STAR_",
        '+' => "_PLUS_",
        '>' => "_GT_",
        '<' => "_LT_",
        '=' => "_EQ_",
        '/' => "_SLASH_",
        '\'' => "_SINGLEQUOTE_",
        '&' => "_AMPERSAND_",
        '%' => "_PERCENT_",
        ':' => "_COLON_",
        else => &[_]u8{ch},
    });
}

/// The JVM class name bb prints for a fn: clojure.core$name for the core's
/// own, SCI's arity classes for everything interpreted.
/// A multimethod: core.clj's fn with its state under :snabb.impl/multifn.
pub fn isMultiFn(v: Value) E!bool {
    if (!v.is(.fn_)) return false;
    const m = v.as(value.Fn).meta;
    if (m == .nil or !coll.isMap(m)) return false;
    return (try coll.mapFind(m, try ns.keyword(try str.fromBytes("snabb.impl"), try str.fromBytes("multifn")))) != null;
}

pub fn fnClassName(v: Value) E![]const u8 {
    if (try isMultiFn(v)) return "clojure.lang.MultiFn";
    var b = str.Builder{};
    if (v.is(.native)) {
        try b.append("clojure.core$");
        try munge(&b, v.as(value.Native).name.as(value.Str).bytes());
    } else {
        const p: *eval.FnProto = @ptrCast(@alignCast(v.as(value.Fn).proto));
        if (p.ns == ns.core and p.def_var and p.name != .nil) {
            try b.append("clojure.core$");
            try munge(&b, p.name.as(value.Str).bytes());
        } else if (eval.isMultiArity(p)) {
            try b.append("sci.impl.fns$multi_arity_dispatch$multi_arity__1881");
        } else {
            const a = eval.soleArity(p);
            try b.print("sci.impl.fns$fun$arity_{d}__{d}", .{ a.nparams, eval.sciArityId(a.nparams, a.variadic) });
        }
    }
    const s = b.slice();
    const n = @min(s.len, class_name_buf.len);
    @memcpy(class_name_buf[0..n], s[0..n]);
    return class_name_buf[0..n];
}

// ---------------------------------------------------------------- invoke

pub var unbound_cls: ?*value.Class = null;

fn unboundToString(args: []Value) E!Value {
    var b = str.Builder{};
    try b.append("Unbound: ");
    try printer.prStr(&b, args[0].as(value.Record).fields()[0], true);
    return b.toValue();
}

fn unboundInvoke(args: []Value) E!Value {
    var b = str.Builder{};
    try printer.prStr(&b, args[0].as(value.Record).fields()[0], true);
    return err.throwf(.IllegalStateException, "Attempting to call unbound fn: {s}", .{b.slice()});
}

/// The value of a var with no root: a clojure.lang.Var$Unbound that prints
/// as Unbound: #'ns/name and fails when called.
pub fn unboundMarker(v: *value.Var) E!Value {
    const builtins = @import("builtins.zig");
    const cls = unbound_cls orelse blk: {
        const name_v = try str.fromBytes("sci.impl.vars.SciUnbound");
        const fields_v = try coll.vectorFrom(&.{try ns.sym("v")});
        const methods_v = try coll.mapFromKvs(&.{
            try ns.kw("toString"), try builtins.makeNative("toString", unboundToString),
            try ns.kw("invoke"),   try builtins.makeNative("invoke", unboundInvoke),
        }, false);
        const c = try heap.alloc(value.Class, 0);
        c.name = name_v;
        c.super = classes.val(.Object);
        c.ifaces = .nil;
        c.fields = fields_v;
        c.methods = methods_v;
        c.record = false;
        c.kind = 1;
        unbound_cls = c;
        break :blk c;
    };
    const r = try heap.alloc(value.Record, 8);
    r.class = cls;
    r.ext = .nil;
    r.meta = .nil;
    r.len = 1;
    r.fields()[0] = Value.fromObj(v);
    return Value.fromObj(r);
}

fn argCount(n: usize, what: []const u8) E {
    return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: {s}", .{ n, what });
}

/// Keywords, maps, sets, vectors, vars and symbols as functions.
pub fn invokeOther(f: Value, args: []Value) E!Value {
    if (!f.isObj()) {
        if (f == .unbound) return err.throwf(.IllegalStateException, "Attempting to call unbound fn", .{});
        return notFn(f);
    }
    switch (f.obj().tag) {
        .keyword, .symbol => {
            if (args.len == 0 or args.len > 2) return argCount(args.len, if (f.is(.keyword)) "clojure.lang.Keyword" else "clojure.lang.Symbol");
            return get(args[0], f, if (args.len == 2) args[1] else .nil);
        },
        .array_map, .shape_map, .hash_map, .sorted_map => {
            if (args.len == 0 or args.len > 2) return argCount(args.len, "clojure.lang.PersistentArrayMap");
            return coll.mapGet(f, args[0], if (args.len == 2) args[1] else .nil);
        },
        .hash_set, .sorted_set => {
            if (args.len != 1) return argCount(args.len, "clojure.lang.PersistentHashSet");
            const p = try coll.mapFind(eq.setMap(f), args[0]);
            return if (p) |x| x.* else .nil;
        },
        .vector, .map_entry => {
            if (args.len != 1) return argCount(args.len, "clojure.lang.PersistentVector");
            if (!num.isLong(args[0])) return err.throwf(.IllegalArgumentException, "Key must be integer", .{});
            const i = num.longOf(args[0]);
            if (i < 0 or i >= coll.vecCount(f)) return err.throwf(.IndexOutOfBoundsException, "", .{});
            return coll.vecNth(f, @intCast(i));
        },
        .var_ => return eval.call(try eval.deref(f.as(value.Var)), args),
        .record => {
            // Past IFn's fixed arities (20), Clojure goes through applyTo.
            if (args.len >= 20) if (try objMethod(f, "applyTo")) |m| {
                var l = coll.empty_list;
                var i = args.len;
                while (i > 0) {
                    i -= 1;
                    l = try coll.cons(args[i], l);
                }
                return callObjMethod(m, f, &.{l});
            };
            if (try objMethod(f, "invoke")) |m| return callObjMethod(m, f, args);
            if (!f.as(value.Record).class.record) return notFn(f);
            if (args.len == 0 or args.len > 2) return argCount(args.len, "record");
            return get(f, args[0], if (args.len == 2) args[1] else .nil);
        },
        .delay => {
            // A promise is callable: (p v) delivers.
            const d = f.as(value.Delay);
            if (d.kind == 2 and args.len == 1) {
                if (!d.done) {
                    d.val = args[0];
                    @import("gc.zig").writeBarrier(@intFromPtr(d));
                    d.done = true;
                    _ = @import("lib_fiber.zig").unpark(@intFromPtr(d));
                    return f;
                }
                return .nil;
            }
            return notFn(f);
        },
        else => return notFn(f),
    }
}

fn notFn(f: Value) E {
    var b = str.Builder{};
    try printer.className(&b, f);
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IFn", .{b.slice()});
}

/// (get coll k nf) over every lookup type.
pub fn get(c: Value, k: Value, nf: Value) E!Value {
    if (!c.isObj()) return nf;
    switch (c.obj().tag) {
        .array_map, .shape_map, .hash_map, .sorted_map => return coll.mapGet(c, k, nf),
        .hash_set, .sorted_set => {
            const p = try coll.mapFind(eq.setMap(c), k);
            return if (p) |x| x.* else nf;
        },
        .vector, .map_entry => {
            if (!num.isLong(k)) return nf;
            const i = num.longOf(k);
            if (i < 0 or i >= coll.vecCount(c)) return nf;
            return coll.vecNth(c, @intCast(i));
        },
        .string => {
            if (!num.isLong(k)) return nf;
            const s = c.as(value.Str);
            const i = num.longOf(k);
            if (i < 0 or i >= s.units) return nf;
            return Value.makeChar(str.charAt(s, @intCast(i)));
        },
        .record => {
            const r = c.as(value.Record);
            if (try objMethod(c, "valAt")) |f| return if (nf == .nil) callObjMethod(f, c, &.{k}) else callObjMethod(f, c, &.{ k, nf });
            if (!r.class.record and r.class.kind == 2) return nf;
            if (k.is(.keyword)) {
                const names = r.class.fields;
                const n = coll.vecCount(names);
                const kn = k.as(value.Keyword).sym;
                var i: u32 = 0;
                while (i < n) : (i += 1) {
                    if (kn.ns == .nil and coll.vecNth(names, i).as(value.Symbol).name == kn.name) return r.fields()[i];
                    if (kn.ns == .nil and std.mem.eql(u8, ns.symName(coll.vecNth(names, i)), kn.name.as(value.Str).bytes())) return r.fields()[i];
                }
            }
            if (r.ext != .nil) return coll.mapGet(r.ext, k, nf);
            return nf;
        },
        .transient => return @import("builtins.zig").transientGet(c, k, nf),
        .array => {
            if (!num.isLong(k)) return nf;
            const a = c.as(value.Array);
            const i = num.longOf(k);
            if (i < 0 or i >= a.len) return nf;
            return @import("lib_arr.zig").getElem(a, @intCast(i));
        },
        else => return nf,
    }
}

/// A lazy seq of a's items followed by b (apply's spread rest).
pub fn concatLazy(a: Value, b: Value) E!Value {
    const items = try seq.toSlice(a);
    var r = b;
    var i = items.len;
    while (i > 0) {
        i -= 1;
        r = try coll.cons(items[i], r);
    }
    return r;
}

// ---------------------------------------------------------------- exit

var hooks_ran = false;

/// Runs Runtime.addShutdownHook's hooks (clj/process.clj), once: at the end
/// of the script, uncaught exception or not, and from System/exit.
pub fn runShutdownHooks() void {
    if (hooks_ran) return;
    hooks_ran = true;
    const n = ns.findNs(ns.intern(null, "snabb.process") catch return) orelse return;
    const v = ns.lookup(n, ns.intern(null, "run-shutdown-hooks!") catch return) orelse return;
    if (!v.is(.var_)) return;
    const f = eval.deref(v.as(value.Var)) catch return;
    _ = eval.call(f, &.{}) catch {};
}

// ---------------------------------------------------------------- loading

pub var classpath: [16][]const u8 = undefined;
pub var classpath_len: u32 = 0;
pub var loaded: ns.SymTable = .{};

/// Read and evaluate every form of src; the value of the last.
pub fn loadString(src: []const u8, file: Value) E!Value {
    var r = reader.Reader{ .src = src, .locs = !booting };
    var last: Value = .nil;
    // As Clojure's load: *ns*, *file*, and the flags a file may set!.
    var kvs: [10]Value = undefined;
    var n: usize = 0;
    // A file's ns form reads in the caller's namespace. When that cannot
    // resolve ns (it excluded it, or is a sci.core sandbox), start in user,
    // as Clojure's compiler resolves ns and in-ns to clojure.core's anyway.
    const caller = currentNs();
    const start = if (!booting and (ns.data(caller).sandbox or ns.lookup(caller, try ns.intern(null, "ns")) == null)) ns.user else caller;
    for ([_]Value{ Value.fromObj(ns_var), Value.fromObj(start), Value.fromObj(file_var), file }) |x| {
        kvs[n] = x;
        n += 1;
    }
    if (!booting) for ([_][]const u8{ "*warn-on-reflection*", "*unchecked-math*", "*data-readers*" }) |name| {
        if (ns.lookup(ns.core, try ns.intern(null, name))) |v| if (v.is(.var_)) {
            kvs[n] = v;
            kvs[n + 1] = try eval.deref(v.as(value.Var));
            n += 2;
        };
    };
    try eval.pushBindings(try coll.mapFromKvs(kvs[0..n], false));
    defer eval.popBindings();
    var forms: u64 = 0;
    while (try r.read()) |form| : (forms += 1) {
        last = try analyze.evalForm(form);
    }
    return last;
}

/// A count per descriptor of the closes through closeFd, so a fiber that
/// waited on fd knows when it was closed meanwhile, even if the kernel gave
/// the number to a new socket: a ServerSocket closed while its accept
/// waits, then another opened, must not hand the new one's connections to
/// the old loop (Java's accept throws Socket closed). Descriptors past the
/// table are not tracked.
var fd_gens: [1 << 15]u32 = @splat(0);

pub fn fdGen(fd: i32) u32 {
    if (fd < 0 or fd >= fd_gens.len) return 0;
    return fd_gens[@intCast(fd)];
}

/// close(2) on fd, counted in fdGen.
pub fn closeFd(fd: i32) void {
    if (fd >= 0 and fd < fd_gens.len) fd_gens[@intCast(fd)] +%= 1;
    @import("lib_proc.zig").onCloseFd(fd);
    sys.close(fd);
}

pub const ReadError = error{ WouldBlock, ConnectionResetByPeer, Closed, Failed };

/// read(2) on fd into buf, with every errno an error: std.posix.read
/// treats EINVAL and EFAULT as unreachable, and a descriptor another fiber
/// closed and the kernel handed out again (an eventfd, a timerfd) gives
/// EINVAL, which must be a Java IOException, not a panic. Closed is EBADF
/// or EINVAL, as Java's Socket closed and Stream Closed.
pub fn readFd(fd: i32, buf: []u8) ReadError!usize {
    const linux = std.os.linux;
    while (true) {
        const rc = linux.read(fd, buf.ptr, buf.len);
        switch (linux.errno(rc)) {
            .SUCCESS => return rc,
            .INTR => continue,
            .AGAIN => return error.WouldBlock,
            .CONNRESET => return error.ConnectionResetByPeer,
            .BADF, .INVAL => return error.Closed,
            else => return error.Failed,
        }
    }
}

pub fn readFile(path: []const u8) ?[]u8 {
    @import("ns_image.zig").inputPath(path, true);
    const max = 256 << 20;
    const f = std.Io.Dir.cwd().openFile(sys.io(), path, .{}) catch return null;
    defer f.close(sys.io());
    const size = f.length(sys.io()) catch return null;
    if (size > max) return null;
    if (size > 0) {
        const buf = heap.bytes(size + 1) catch return null;
        const n = f.readPositionalAll(sys.io(), buf[0..size], 0) catch return null;
        return buf[0..n];
    }
    // /proc files and pipes report size 0: read to the end, bounded by max.
    var b = str.Builder{};
    var chunk: [4096]u8 = undefined;
    while (b.slice().len < max) {
        const n = f.readStreaming(sys.io(), &.{&chunk}) catch |e| switch (e) {
            error.EndOfStream => 0,
            else => return null,
        };
        if (n == 0) break;
        b.append(chunk[0..n]) catch return null;
    }
    return @constCast(b.slice());
}

pub fn loadFile(path: []const u8) E!Value {
    const src = readFile(path) orelse return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{path});
    return loadString(src, try str.fromBytes(path));
}

/// Load namespace s from the classpath once (require).
pub fn requireNs(s: *value.Symbol, reload: bool) E!void {
    if (!reload and loaded.get(s) != null) return;
    if (!reload and ns.findNs(s) != null) {
        const d = ns.data(ns.findNs(s).?);
        if (d.mappings.count > 0) return;
    }
    const name = ns.symName(Value.fromObj(s));
    const nsi = @import("ns_image.zig");
    if (@import("main.zig").embeddedSource(name)) |src| {
        try loaded.put(s, .true);
        try nsi.enter(name);
        errdefer nsi.leave(name, false);
        const fiber = @import("lib_fiber.zig");
        fiber.loading += 1;
        defer fiber.loading -= 1;
        _ = try loadString(src, try str.fromBytes(name));
        nsi.leave(name, true);
        return;
    }
    if (@import("builtins.zig").builtinNs(name)) return;
    var rel: [512]u8 = undefined;
    if (name.len + 8 > rel.len) return err.throwf(.FileNotFoundException, "namespace name too long", .{});
    for (name, 0..) |c, i| rel[i] = switch (c) {
        '.' => '/',
        '-' => '_',
        else => c,
    };
    const exts = [_][]const u8{ ".bb", ".clj", ".cljc" };
    var i: u32 = 0;
    while (i < classpath_len) : (i += 1) {
        for (exts) |ext| {
            var path: [1024]u8 = undefined;
            // A relative entry is under user.dir, and the entry normal, as
            // bb's classpath is.
            var fba_buf: [2048]u8 = undefined;
            var fba = std.heap.FixedBufferAllocator.init(&fba_buf);
            const dir = @import("lib_fs.zig").userDir() orelse "/";
            const cp = std.fs.path.resolvePosix(fba.allocator(), &.{ dir, classpath[i] }) catch classpath[i];
            const p = std.fmt.bufPrint(&path, "{s}/{s}{s}", .{ cp, rel[0..name.len], ext }) catch continue;
            if (readFile(p)) |src| {
                try loaded.put(s, .true);
                try nsi.enter(name);
                errdefer nsi.leave(name, false);
                const fiber = @import("lib_fiber.zig");
                fiber.loading += 1;
                defer fiber.loading -= 1;
                _ = try loadString(src, try str.fromBytes(p));
                nsi.leave(name, true);
                return;
            }
        }
    }
    return err.throwf(.FileNotFoundException, "Could not locate {s}.bb, {s}.clj or {s}.cljc on classpath.", .{ rel[0..name.len], rel[0..name.len], rel[0..name.len] });
}

/// Load an embedded library namespace on first use. Its namespace exists
/// from boot, as bb's preloaded ones do, but is filled only when needed.
pub fn ensureLoaded(n: *value.Namespace) E!void {
    if (ns.data(n).mappings.count != 0) return;
    if (loaded.get(n.name) != null) return;
    if (@import("main.zig").embeddedSource(ns.nsName(n)) == null) return;
    try requireNs(n.name, false);
}

/// The namespace named s, loading it when it is an embedded library.
pub fn findNsLoaded(s: *value.Symbol) E!?*value.Namespace {
    const n = ns.findNs(s) orelse return null;
    try ensureLoaded(n);
    return n;
}

pub fn markLoaded(s: *value.Symbol) E!void {
    try loaded.put(s, .true);
}
