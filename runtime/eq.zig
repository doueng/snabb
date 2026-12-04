//! Clojure's = (Util.equiv), hash (Util.hasheq) and compare, exactly:
//! hash order decides how maps and sets print (docs/index.html#values).
const std = @import("std");
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const hash = @import("hash.zig");
const num = @import("num.zig");
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const str = @import("str.zig");
const Value = value.Value;
const E = err.Error;

pub fn isSequential(v: Value) bool {
    const t = v.tag() orelse return false;
    return switch (t) {
        .list, .cons, .lazy_seq, .chunked_cons, .vector, .map_entry, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => true,
        else => false,
    };
}

pub fn isSet(v: Value) bool {
    const t = v.tag() orelse return false;
    return t == .hash_set or t == .sorted_set;
}

pub fn setMap(v: Value) Value {
    if (v.is(.hash_set)) return v.as(value.HashSet).map;
    return v.as(value.SortedSet).map;
}

pub fn equiv(a: Value, b: Value) E!bool {
    if (a == b) return !(a.is(.double) and std.math.isNan(a.as(value.Double).v));
    if (a == .nil or b == .nil) return false;
    if (a.is(.record)) {
        if (try @import("rt.zig").objMethod(a, "equals")) |f| return (try @import("rt.zig").callObjMethod(f, a, &.{b})).truthy();
        // A deftype or reify without equals is equal only to itself.
        const ac = a.as(value.Record).class;
        if (!ac.record and ac.kind != @import("lib_host.zig").kind_host) return false;
    }
    if (num.isNumber(a)) {
        if (!num.isNumber(b)) return false;
        return num.equiv(a, b);
    }
    if (!a.isObj() or !b.isObj()) return false;
    // A Clojure collection against a java.util one (clj/jdk.clj): compare
    // with the Java collection's Clojure value, as APersistentSet.equiv
    // takes any java.util.Set.
    if (b.is(.record) and !a.is(.record)) {
        if (try @import("builtins.zig").hostEntry(b.as(value.Record).class, "as")) |f| return equiv(a, try @import("eval.zig").call(f, &.{b}));
    }
    const ta = a.obj().tag;
    const tb = b.obj().tag;
    switch (ta) {
        .string => {
            if (tb != .string) return false;
            return std.mem.eql(u8, a.as(value.Str).bytes(), b.as(value.Str).bytes());
        },
        .symbol => {
            if (tb != .symbol) return false;
            return a.as(value.Symbol).base == b.as(value.Symbol).base;
        },
        .record => {
            if (tb != .record) return false;
            const ra = a.as(value.Record);
            const rb = b.as(value.Record);
            if (ra.class != rb.class) return false;
            for (ra.fields(), rb.fields()) |x, y| if (!try equiv(x, y)) return false;
            if (ra.ext == .nil and rb.ext == .nil) return true;
            if (ra.ext == .nil or rb.ext == .nil) return false;
            return equiv(ra.ext, rb.ext);
        },
        .array_map, .shape_map, .hash_map, .sorted_map => {
            if (!coll.isMap(b)) return false;
            return mapEquiv(a, b);
        },
        .hash_set, .sorted_set => {
            if (!isSet(b)) return false;
            return setEquiv(a, b);
        },
        else => {},
    }
    if (isSequential(a)) {
        if (!isSequential(b)) return false;
        return seqEquiv(a, b);
    }
    return false;
}

fn mapEquiv(a: Value, b: Value) E!bool {
    if (coll.mapCount(a) != coll.mapCount(b)) return false;
    const kvs = try coll.mapKvs(a);
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) {
        const p = (try coll.mapFind(b, kvs[i])) orelse return false;
        if (!try equiv(kvs[i + 1], p.*)) return false;
    }
    return true;
}

fn setEquiv(a: Value, b: Value) E!bool {
    const ma = setMap(a);
    const mb = setMap(b);
    if (coll.mapCount(ma) != coll.mapCount(mb)) return false;
    const kvs = try coll.mapKvs(ma);
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) {
        if (try coll.mapFind(mb, kvs[i]) == null) return false;
    }
    return true;
}

fn seqEquiv(a: Value, b: Value) E!bool {
    if (a.is(.vector) and b.is(.vector)) {
        const n = coll.vecCount(a);
        if (n != coll.vecCount(b)) return false;
        var i: u32 = 0;
        while (i < n) : (i += 1) {
            if (!try equiv(coll.vecNth(a, i), coll.vecNth(b, i))) return false;
        }
        return true;
    }
    var x = try seq.seq(a);
    var y = try seq.seq(b);
    while (x != .nil) {
        if (y == .nil) return false;
        if (!try equiv(try seq.first(x), try seq.first(y))) return false;
        x = try seq.next(x);
        y = try seq.next(y);
    }
    return y == .nil;
}

/// Identity hash for values without value semantics (fns, atoms, vars).
fn identityHash(v: Value) u32 {
    const x = v.bits() >> 3;
    return @truncate(x ^ (x >> 32));
}

pub fn hasheq(v: Value) E!u32 {
    if (v == .nil) return 0;
    if (v.isFix()) return hash.hashLong(v.fix());
    if (v.isChar()) return v.char();
    if (v == .true) return 1231;
    if (v == .false) return 1237;
    if (!v.isObj()) return identityHash(v);
    const o = v.obj();
    if (o.flags & value.flag_hashed != 0) return o.hash;
    const h: u32 = switch (o.tag) {
        .long, .double, .ratio, .bigint, .bigdec => num.hasheq(v),
        .string => hash.hashInt(hash.javaStringHash(v.as(value.Str).bytes())),
        .symbol => symbolHash(v.as(value.Symbol)),
        .keyword => symbolHash(v.as(value.Keyword).sym) +% 0x9e3779b9,
        .array_map, .shape_map, .hash_map, .sorted_map => try mapHash(v),
        .hash_set, .sorted_set => try setHash(v),
        .record => try recordHash(v),
        .list, .cons, .lazy_seq, .chunked_cons, .vector, .map_entry, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => try orderedHash(v),
        else => return identityHash(v),
    };
    o.hash = h;
    o.flags |= value.flag_hashed;
    return h;
}

pub fn symbolHash(s: *value.Symbol) u32 {
    const nh = hash.hashChars(s.name.as(value.Str).bytes());
    const ns: u32 = if (s.ns == .nil) 0 else hash.javaStringHash(s.ns.as(value.Str).bytes());
    return hash.combine(nh, ns);
}

pub fn orderedHash(v: Value) E!u32 {
    var h: u32 = 1;
    var n: u64 = 0;
    if (v.is(.vector)) {
        const c = coll.vecCount(v);
        var i: u32 = 0;
        while (i < c) : (i += 1) h = 31 *% h +% try hasheq(coll.vecNth(v, i));
        return hash.mixCollHash(h, c);
    }
    var s = try seq.seq(v);
    while (s != .nil) {
        h = 31 *% h +% try hasheq(try seq.first(s));
        n += 1;
        s = try seq.next(s);
    }
    return hash.mixCollHash(h, n);
}

fn entryHash(k: Value, x: Value) E!u32 {
    var h: u32 = 1;
    h = 31 *% h +% try hasheq(k);
    h = 31 *% h +% try hasheq(x);
    return hash.mixCollHash(h, 2);
}

fn mapHash(v: Value) E!u32 {
    const kvs = try coll.mapKvs(v);
    var h: u32 = 0;
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) h +%= try entryHash(kvs[i], kvs[i + 1]);
    return hash.mixCollHash(h, kvs.len / 2);
}

fn setHash(v: Value) E!u32 {
    const kvs = try coll.mapKvs(setMap(v));
    var h: u32 = 0;
    var i: usize = 0;
    while (i < kvs.len) : (i += 2) h +%= try hasheq(kvs[i]);
    return hash.mixCollHash(h, kvs.len / 2);
}

fn recordHash(v: Value) E!u32 {
    const r = v.as(value.Record);
    // A deftype or reify: its hashCode method, else Java's identity hash.
    if (!r.class.record and r.class.kind != @import("lib_host.zig").kind_host) {
        const rt = @import("rt.zig");
        if (try rt.objMethod(v, "hashCode")) |f| return @truncate(@as(u64, @bitCast(try num.toLong(try rt.callObjMethod(f, v, &.{})))));
        return identityHash(v);
    }
    var h: u32 = 0;
    var n: u64 = 0;
    const names = r.class.fields;
    for (r.fields(), 0..) |x, i| {
        const k = try @import("ns.zig").keyword(.nil, coll.vecNth(names, @intCast(i)).as(value.Symbol).name);
        h +%= try entryHash(k, x);
        n += 1;
    }
    if (r.ext != .nil) {
        const kvs = try coll.mapKvs(r.ext);
        var i: usize = 0;
        while (i < kvs.len) : (i += 2) h +%= try entryHash(kvs[i], kvs[i + 1]);
        n += kvs.len / 2;
    }
    const name = r.class.name.as(value.Str).bytes();
    const th = hash.combine(hash.hashChars(name), 0);
    return th ^ hash.mixCollHash(h, n);
}

/// Java's String.compareTo over UTF-16 units: the first difference of
/// units, or the difference of lengths.
pub fn compareStrings(a: []const u8, b: []const u8) i32 {
    var ia = std.unicode.Utf8View.initUnchecked(a).iterator();
    var ib = std.unicode.Utf8View.initUnchecked(b).iterator();
    var la: u32 = 0;
    var lb: u32 = 0;
    var pa: ?u16 = null;
    var pb: ?u16 = null;
    while (true) {
        const ua = nextUnit(&ia, &pa);
        const ub = nextUnit(&ib, &pb);
        if (ua == null or ub == null) {
            if (ua != null) la += 1 + countRest(&ia, &pa);
            if (ub != null) lb += 1 + countRest(&ib, &pb);
            return @as(i32, @intCast(la)) - @as(i32, @intCast(lb));
        }
        if (ua.? != ub.?) return @as(i32, ua.?) - @as(i32, ub.?);
        la += 1;
        lb += 1;
    }
}

fn nextUnit(it: *std.unicode.Utf8Iterator, pending: *?u16) ?u16 {
    if (pending.*) |p| {
        pending.* = null;
        return p;
    }
    const cp = it.nextCodepoint() orelse return null;
    if (cp >= 0x10000) {
        const c = cp - 0x10000;
        pending.* = @intCast(0xDC00 + (c & 0x3FF));
        return @intCast(0xD800 + (c >> 10));
    }
    return @intCast(cp);
}

fn countRest(it: *std.unicode.Utf8Iterator, pending: *?u16) u32 {
    var n: u32 = 0;
    while (nextUnit(it, pending) != null) n += 1;
    return n;
}

fn compareSymbols(a: *value.Symbol, b: *value.Symbol) i32 {
    if (a.base == b.base) return 0;
    if (a.ns == .nil and b.ns != .nil) return -1;
    if (a.ns != .nil) {
        if (b.ns == .nil) return 1;
        const c = compareStrings(a.ns.as(value.Str).bytes(), b.ns.as(value.Str).bytes());
        if (c != 0) return c;
    }
    return compareStrings(a.name.as(value.Str).bytes(), b.name.as(value.Str).bytes());
}

pub fn compare(a: Value, b: Value) E!i32 {
    if (a == b) return 0;
    if (a == .nil) return -1;
    if (b == .nil) return 1;
    if (num.isNumber(a)) {
        if (!num.isNumber(b)) return castFail(b, "java.lang.Number");
        return num.compare(a, b);
    }
    if (a.isChar()) {
        if (!b.isChar()) return castFail(b, "java.lang.Character");
        return @as(i32, a.char()) - @as(i32, b.char());
    }
    if (a == .true or a == .false) {
        if (b != .true and b != .false) return castFail(b, "java.lang.Boolean");
        return if (a == .true) 1 else -1;
    }
    if (a.isObj()) switch (a.obj().tag) {
        .string => {
            if (!b.is(.string)) return castFail(b, "java.lang.String");
            return compareStrings(a.as(value.Str).bytes(), b.as(value.Str).bytes());
        },
        .symbol => {
            if (!b.is(.symbol)) return castFail(b, "clojure.lang.Symbol");
            return compareSymbols(a.as(value.Symbol), b.as(value.Symbol));
        },
        .keyword => {
            if (!b.is(.keyword)) return castFail(b, "clojure.lang.Keyword");
            return compareSymbols(a.as(value.Keyword).sym, b.as(value.Keyword).sym);
        },
        .vector, .map_entry => {
            if (!(b.is(.vector) or b.is(.map_entry))) return castFail(b, "clojure.lang.IPersistentVector");
            const na = coll.vecCount(a);
            const nb = coll.vecCount(b);
            if (na < nb) return -1;
            if (na > nb) return 1;
            var i: u32 = 0;
            while (i < na) : (i += 1) {
                const c = try compare(coll.vecNth(a, i), coll.vecNth(b, i));
                if (c != 0) return c;
            }
            return 0;
        },
        .record => {
            // A deftype, reify or host object: its compareTo method.
            const rt = @import("rt.zig");
            if (try rt.objMethod(a, "compareTo")) |f| return @truncate(try num.toLong(try rt.callObjMethod(f, a, &.{b})));
        },
        else => {},
    };
    return castFail(a, "java.lang.Comparable");
}

fn castFail(v: Value, to: []const u8) E {
    var b = str.Builder{};
    printer.className(&b, v) catch {};
    return err.throwf(.ClassCastException, "{s} cannot be cast to {s}", .{ b.slice(), to });
}

/// Compare with a comparator fn (or compare when nil), as
/// AFunction.compare does: a boolean result means less-than.
pub fn compareWith(cmp: Value, a: Value, b: Value) E!i32 {
    if (cmp == .nil) return compare(a, b);
    const r = try eval.call(cmp, &.{ a, b });
    if (r == .true or r == .false) {
        if (r == .true) return -1;
        if ((try eval.call(cmp, &.{ b, a })).truthy()) return 1;
        return 0;
    }
    if (r.isFix()) {
        const x = r.fix();
        return if (x < 0) -1 else if (x > 0) 1 else 0;
    }
    if (num.isNumber(r)) {
        const s: f64 = std.math.sign(try num.toDouble(r));
        return @intFromFloat(s);
    }
    return castFail(r, "java.lang.Number");
}
