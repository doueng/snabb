//! The seq protocol: seq, first, next, rest over every seqable type, lazy
//! realisation (lazy.qnt: memoOnce, rest realises one cell, next two) and
//! chunks of 32 (chunked sources realise a whole chunk at a time).
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const str = @import("str.zig");
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const Value = value.Value;
const E = err.Error;

pub const chunk_size = 32;

pub fn arrSeq(items: []Value, owner: Value) E!Value {
    if (items.len == 0) return .nil;
    const s = try heap.alloc(value.ArrSeq, 0);
    s.* = .{ .h = .{ .tag = .arr_seq }, .items = items.ptr, .i = 0, .n = @intCast(items.len), .owner = owner, .meta = .nil };
    return Value.fromObj(s);
}

/// A seq over a fresh copy of items (apply's args, a map's entries).
pub fn arrSeqCopy(items: []const Value) E!Value {
    if (items.len == 0) return .nil;
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8)));
    @memcpy(p[0..items.len], items);
    return arrSeq(p[0..items.len], .nil);
}

fn vecSeq(vec: *value.Vector, i: u32) E!Value {
    if (i >= vec.count) return .nil;
    const s = try heap.alloc(value.VecSeq, 0);
    s.* = .{ .h = .{ .tag = .vec_seq }, .vec = vec, .i = i, .end = vec.count, .meta = .nil };
    return Value.fromObj(s);
}

fn mapSeq(m: Value) E!Value {
    const kvs = try coll.mapKvs(m);
    if (kvs.len == 0) return .nil;
    const n = kvs.len / 2;
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(n * 8)));
    var i: usize = 0;
    while (i < n) : (i += 1) {
        p[i] = try coll.mapEntry(kvs[2 * i], kvs[2 * i + 1]);
        @import("gc.zig").writeBarrier(@intFromPtr(p));
    }
    return arrSeq(p[0..n], .nil);
}

fn keysSeq(m: Value) E!Value {
    const kvs = try coll.mapKvs(m);
    if (kvs.len == 0) return .nil;
    const n = kvs.len / 2;
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(n * 8)));
    var i: usize = 0;
    while (i < n) : (i += 1) p[i] = kvs[2 * i];
    return arrSeq(p[0..n], .nil);
}

pub fn rangeOf(start: i64, step: i64, count: i64) E!Value {
    if (count == 0) return coll.empty_list;
    const r = try heap.alloc(value.Range, 0);
    r.* = .{ .h = .{ .tag = .range }, .start = start, .step = step, .count = count, .meta = .nil };
    return Value.fromObj(r);
}

/// Realise a lazy seq once. A lazy-seq body that throws stays unrealised
/// and runs again on the next access, as in bb 1.13.230 and Clojure (corpus
/// core-lazy-throw-ends); a native step that throws is dropped, leaving an
/// empty seq, as Clojure's compiled map does once locals clearing took its
/// source (core-lazy-throw-chunk; model/quint/lazy.qnt).
pub fn realize(ls: *value.LazySeq) E!Value {
    if (ls.realized) {
        if (ls.realizing) return awaitRealized(ls);
        return ls.sv;
    }
    if (@import("lib_fiber.zig").live > 0) return realizeShared(ls);
    ls.realized = true;
    return realizeBody(ls);
}

fn realizeBody(ls: *value.LazySeq) E!Value {
    var r: Value = .nil;
    if (ls.step) |p| {
        ls.step = null;
        const f: *const fn (*value.LazySeq) E!Value = @ptrCast(@alignCast(p));
        r = try f(ls);
    } else {
        r = eval.call(ls.fn_, &.{}) catch |e| {
            ls.realized = false;
            return e;
        };
        ls.fn_ = .nil;
    }
    // A thunk returning another lazy seq: unwrap without recursion.
    var depth: u32 = 0;
    while (r.is(.lazy_seq)) : (depth += 1) {
        std.debug.assert(depth < 1 << 30);
        r = try realize(r.as(value.LazySeq));
    }
    ls.sv = try seq(r);
    @import("gc.zig").writeBarrier(@intFromPtr(ls));
    return ls.sv;
}

/// realize while other fibers run: one that needs ls meanwhile waits for
/// it, as Clojure's LazySeq.sval is synchronized. Out of line, so a script
/// of one fiber realises as before (bench :lazy, whose memory a larger
/// frame of realize raised by a quarter: the stack is scanned conservatively).
noinline fn realizeShared(ls: *value.LazySeq) E!Value {
    const fiber = @import("lib_fiber.zig");
    ls.realized = true;
    ls.realizing = true;
    ls.owner = @intCast(fiber.current());
    defer {
        ls.realizing = false;
        if (ls.waited) {
            ls.waited = false;
            _ = fiber.unpark(@intFromPtr(ls));
        }
    }
    return realizeBody(ls);
}

/// A lazy seq another fiber is realising: wait for it. The fiber realising
/// it, re-entering, sees it empty, as before.
fn awaitRealized(ls: *value.LazySeq) E!Value {
    const fiber = @import("lib_fiber.zig");
    if (ls.owner == fiber.current()) return ls.sv;
    while (ls.realizing) {
        ls.waited = true;
        _ = try fiber.park(@intFromPtr(ls), -1, 0, -1);
    }
    // Its body threw: run it again here.
    if (!ls.realized) return realize(ls);
    return ls.sv;
}

pub fn lazy(step: *const fn (*value.LazySeq) E!Value, a: Value, b: Value, c: Value) E!Value {
    const ls = try heap.alloc(value.LazySeq, 0);
    ls.* = .{ .h = .{ .tag = .lazy_seq }, .fn_ = .nil, .sv = .nil, .meta = .nil, .step = step, .a = a, .b = b, .c = c };
    return Value.fromObj(ls);
}

pub fn lazyFn(f: Value) E!Value {
    const ls = try heap.alloc(value.LazySeq, 0);
    ls.* = .{ .h = .{ .tag = .lazy_seq }, .fn_ = f, .sv = .nil, .meta = .nil };
    return Value.fromObj(ls);
}

pub fn chunkOf(items: []const Value) E!Value {
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(items.len * 8)));
    @memcpy(p[0..items.len], items);
    return chunkOwned(p[0..items.len]);
}

/// A chunk over items the caller allocated and gives up.
pub fn chunkOwned(items: []Value) E!Value {
    const c = try heap.alloc(value.Chunk, 0);
    c.items = items.ptr;
    c.off = 0;
    c.end = @intCast(items.len);
    return Value.fromObj(c);
}

pub fn chunkedCons(chunk: Value, tail: Value) E!Value {
    const ch = chunk.as(value.Chunk);
    if (ch.count() == 0) return seq(tail);
    const c = try heap.alloc(value.ChunkedCons, 0);
    c.* = .{ .h = .{ .tag = .chunked_cons }, .chunk = chunk, .more = tail, .meta = .nil };
    return Value.fromObj(c);
}

pub fn notSeqable(v: Value) E {
    var b = str.Builder{};
    printer.className(&b, v) catch {};
    return err.throwf(.IllegalArgumentException, "Don't know how to create ISeq from: {s}", .{b.slice()});
}

/// (seq v): nil for an empty collection, else a seq.
pub fn seq(v: Value) E!Value {
    if (v == .nil) return .nil;
    if (!v.isObj()) return notSeqable(v);
    switch (v.obj().tag) {
        .list => return if (v.as(value.List).count == 0) .nil else v,
        .cons, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range => return v,
        .lazy_seq => return realize(v.as(value.LazySeq)),
        .vector => return vecSeq(v.as(value.Vector), 0),
        .map_entry => {
            const e = v.as(value.MapEntry);
            return arrSeqCopy(&.{ e.key, e.val });
        },
        .array_map, .shape_map, .hash_map, .sorted_map => return mapSeq(v),
        .hash_set => return keysSeq(v.as(value.HashSet).map),
        .sorted_set => return keysSeq(v.as(value.SortedSet).map),
        .string => {
            const s = v.as(value.Str);
            if (s.units == 0) return .nil;
            const ss = try heap.alloc(value.StrSeq, 0);
            ss.* = .{ .h = .{ .tag = .str_seq }, .s = s, .byte = 0, .unit = 0, .meta = .nil };
            return Value.fromObj(ss);
        },
        .array => {
            const a = v.as(value.Array);
            if (a.len == 0) return .nil;
            if (a.kind == 0 or a.kind == 9) return arrSeq(a.items(), v);
            const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(@as(usize, a.len) * 8)));
            const lib_arr = @import("lib_arr.zig");
            for (0..a.len) |i| {
                p[i] = try lib_arr.getElem(a, i);
                @import("gc.zig").writeBarrier(@intFromPtr(p));
            }
            return arrSeq(p[0..a.len], .nil);
        },
        .record => {
            const rt = @import("rt.zig");
            if (try rt.objMethod(v, "seq")) |f| return seq(try rt.callObjMethod(f, v, &.{}));
            if (!v.as(value.Record).class.record) return notSeqable(v);
            return recordSeq(v);
        },
        .iter_seq => return v,
        else => return notSeqable(v),
    }
}

fn recordSeq(v: Value) E!Value {
    const r = v.as(value.Record);
    const names = r.class.fields;
    const n = coll.vecCount(names);
    var buf: [64]Value = undefined;
    var items: std.ArrayListUnmanaged(Value) = .initBuffer(&buf);
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        if (items.items.len == items.capacity) break;
        const k = try @import("ns.zig").keyword(.nil, coll.vecNth(names, i).as(value.Symbol).name);
        items.appendAssumeCapacity(try coll.mapEntry(k, r.fields()[i]));
    }
    var s = try arrSeqCopy(items.items);
    if (r.ext != .nil) {
        const ext = try seq(r.ext);
        if (s == .nil) return ext;
        return concat2(s, ext);
    }
    if (s == .nil) s = .nil;
    return s;
}

fn concat2(a: Value, b: Value) E!Value {
    const xs = try toSlice(a);
    var r = b;
    var i = xs.len;
    while (i > 0) {
        i -= 1;
        r = try coll.cons(xs[i], r);
    }
    return r;
}

/// (first v) for any seqable.
pub fn first(v: Value) E!Value {
    const s = if (isSeq(v)) v else try seq(v);
    if (s == .nil) return .nil;
    return switch (s.obj().tag) {
        .list => s.as(value.List).first,
        .cons => s.as(value.Cons).first,
        .chunked_cons => blk: {
            const ch = s.as(value.ChunkedCons).chunk.as(value.Chunk);
            break :blk ch.items[ch.off];
        },
        .arr_seq => blk: {
            const a = s.as(value.ArrSeq);
            break :blk a.items[a.i];
        },
        .vec_seq => blk: {
            const a = s.as(value.VecSeq);
            break :blk coll.vecNth(Value.fromObj(a.vec), a.i);
        },
        .str_seq => Value.makeChar(strSeqChar(s.as(value.StrSeq))),
        .range => Value.makeFix(s.as(value.Range).start),
        .lazy_seq => first(try realize(s.as(value.LazySeq))),
        .iter_seq => s.as(value.Cons).first,
        else => unreachable,
    };
}

/// Is v already a seq object (so seq(v) is v or a realisation of it)?
pub inline fn isSeq(v: Value) bool {
    const t = v.tag() orelse return false;
    return switch (t) {
        .cons, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .lazy_seq => true,
        .list => v.as(value.List).count > 0,
        else => false,
    };
}

/// (next v): the rest as a seq, or nil.
pub fn next(v: Value) E!Value {
    const s = if (isSeq(v)) v else try seq(v);
    if (s == .nil) return .nil;
    return switch (s.obj().tag) {
        .list => blk: {
            const l = s.as(value.List);
            break :blk if (l.count <= 1) .nil else l.rest;
        },
        .cons => seq(s.as(value.Cons).more),
        .lazy_seq => next(try realize(s.as(value.LazySeq))),
        else => seq(try more(s)),
    };
}

/// (rest v): never nil. For a chunked seq, drops one element of the chunk.
pub fn rest(v: Value) E!Value {
    const s = if (isSeq(v)) v else try seq(v);
    if (s == .nil) return coll.empty_list;
    if (s.is(.lazy_seq)) {
        const r = try realize(s.as(value.LazySeq));
        if (r == .nil) return coll.empty_list;
        return rest(r);
    }
    return more(s);
}

fn more(s: Value) E!Value {
    switch (s.obj().tag) {
        .list => {
            const l = s.as(value.List);
            return if (l.count <= 1) coll.empty_list else l.rest;
        },
        .cons => {
            const m = s.as(value.Cons).more;
            return if (m == .nil) coll.empty_list else m;
        },
        .chunked_cons => {
            const c = s.as(value.ChunkedCons);
            const ch = c.chunk.as(value.Chunk);
            if (ch.count() > 1) {
                const view = try chunkView(ch, ch.off + 1);
                const r = try heap.alloc(value.ChunkedCons, 0);
                r.* = .{ .h = .{ .tag = .chunked_cons }, .chunk = view, .more = c.more, .meta = .nil };
                return Value.fromObj(r);
            }
            return if (c.more == .nil) coll.empty_list else c.more;
        },
        .arr_seq => {
            const a = s.as(value.ArrSeq);
            if (a.i + 1 >= a.n) return coll.empty_list;
            const r = try heap.alloc(value.ArrSeq, 0);
            r.* = .{ .h = .{ .tag = .arr_seq }, .items = a.items, .i = a.i + 1, .n = a.n, .owner = a.owner, .meta = .nil };
            return Value.fromObj(r);
        },
        .vec_seq => {
            const a = s.as(value.VecSeq);
            if (a.i + 1 >= a.end) return coll.empty_list;
            const r = try heap.alloc(value.VecSeq, 0);
            r.* = .{ .h = .{ .tag = .vec_seq }, .vec = a.vec, .i = a.i + 1, .end = a.end, .meta = .nil };
            return Value.fromObj(r);
        },
        .str_seq => {
            const a = s.as(value.StrSeq);
            if (a.unit + 1 >= a.s.units) return coll.empty_list;
            const b = a.s.bytes();
            const n: u32 = std.unicode.utf8ByteSequenceLength(b[a.byte]) catch 1;
            const r = try heap.alloc(value.StrSeq, 0);
            r.* = .{ .h = .{ .tag = .str_seq }, .s = a.s, .byte = a.byte, .unit = a.unit + 1, .meta = .nil };
            // Inside a surrogate pair the byte offset stays on the pair.
            if (n == 4 and a.h.aux == 0) {
                r.h.aux = 1;
            } else {
                r.byte = a.byte + n;
            }
            return Value.fromObj(r);
        },
        .range => {
            const r = s.as(value.Range);
            if (r.count == 1) return coll.empty_list;
            const st = std.math.add(i64, r.start, r.step) catch return coll.empty_list;
            return rangeOf(st, r.step, if (r.count < 0) -1 else r.count - 1);
        },
        else => unreachable,
    }
}

/// The char a StrSeq stands on, decoded at its byte offset.
fn strSeqChar(a: *value.StrSeq) u21 {
    const b = a.s.bytes();
    const n = std.unicode.utf8ByteSequenceLength(b[a.byte]) catch return b[a.byte];
    const cp = std.unicode.utf8Decode(b[a.byte .. a.byte + n]) catch return b[a.byte];
    if (cp < 0x10000) return cp;
    const c = cp - 0x10000;
    if (a.h.aux == 0) return @intCast(0xD800 + (c >> 10));
    return @intCast(0xDC00 + (c & 0x3FF));
}

fn chunkView(ch: *value.Chunk, off: u32) E!Value {
    std.debug.assert(off <= ch.end);
    const c = try heap.alloc(value.Chunk, 0);
    c.items = ch.items;
    c.off = off;
    c.end = ch.end;
    return Value.fromObj(c);
}

/// Is s a chunked seq (chunked-seq?): vector seqs, ranges, chunked conses.
pub fn isChunked(s: Value) bool {
    const t = s.tag() orelse return false;
    return t == .chunked_cons or t == .vec_seq or t == .range;
}

/// chunk-first of a chunked seq: up to 32 values from here to the end of
/// the current chunk.
pub fn chunkFirst(s: Value) E!Value {
    switch (s.obj().tag) {
        .chunked_cons => return s.as(value.ChunkedCons).chunk,
        .vec_seq => {
            const a = s.as(value.VecSeq);
            const leaf = coll.vecLeaf(a.vec, a.i);
            const start = a.i & 31;
            const end = @min(leaf.len, start + (a.end - a.i));
            return chunkOf(leaf[start..end]);
        },
        .range => {
            const r = s.as(value.Range);
            const n: usize = if (r.count < 0) chunk_size else @intCast(@min(r.count, chunk_size));
            var buf: [chunk_size]Value = undefined;
            var x = r.start;
            var i: usize = 0;
            while (i < n) : (i += 1) {
                buf[i] = try @import("num.zig").makeLong(x);
                x +%= r.step;
            }
            return chunkOf(buf[0..n]);
        },
        else => unreachable,
    }
}

/// chunk-rest: the seq after the current chunk (never nil).
pub fn chunkRest(s: Value) E!Value {
    switch (s.obj().tag) {
        .chunked_cons => {
            const m = s.as(value.ChunkedCons).more;
            return if (m == .nil) coll.empty_list else m;
        },
        .vec_seq => {
            const a = s.as(value.VecSeq);
            const leaf_end = (a.i | 31) + 1;
            if (leaf_end >= a.end) return coll.empty_list;
            const r = try heap.alloc(value.VecSeq, 0);
            r.* = .{ .h = .{ .tag = .vec_seq }, .vec = a.vec, .i = leaf_end, .end = a.end, .meta = .nil };
            return Value.fromObj(r);
        },
        .range => {
            const r = s.as(value.Range);
            if (r.count >= 0 and r.count <= chunk_size) return coll.empty_list;
            const st = std.math.add(i64, r.start, r.step * chunk_size) catch return coll.empty_list;
            return rangeOf(st, r.step, if (r.count < 0) -1 else r.count - chunk_size);
        },
        else => unreachable,
    }
}

/// Count by walking, for seqs that do not know their count. Bounded by
/// the heap: an infinite seq runs until OutOfMemoryError, as in Clojure.
pub fn countSeq(v: Value) E!u64 {
    var n: u64 = 0;
    var s = try seq(v);
    while (s != .nil) {
        switch (s.obj().tag) {
            .list => return n + s.as(value.List).count,
            .arr_seq => {
                const a = s.as(value.ArrSeq);
                return n + (a.n - a.i);
            },
            .vec_seq => {
                const a = s.as(value.VecSeq);
                return n + (a.end - a.i);
            },
            .range => {
                const r = s.as(value.Range);
                if (r.count >= 0) return n + @as(u64, @intCast(r.count));
            },
            .chunked_cons => {
                const ch = s.as(value.ChunkedCons).chunk.as(value.Chunk);
                n += ch.count();
                s = try seq(s.as(value.ChunkedCons).more);
                continue;
            },
            else => {},
        }
        n += 1;
        s = try next(s);
    }
    return n;
}

/// What is left of a vector's seq, its leaves copied whole.
fn vecSeqSlice(vs: *value.VecSeq) E![]Value {
    std.debug.assert(vs.i <= vs.end and vs.end <= vs.vec.count);
    const len: usize = vs.end - vs.i;
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(len * 8 + 8)));
    var i: u32 = vs.i;
    while (i < vs.end) {
        const leaf = coll.vecLeaf(vs.vec, i);
        const from = i & 31;
        const k = @min(leaf.len - from, vs.end - i);
        @memcpy(p[i - vs.i ..][0..k], leaf[from..][0..k]);
        i += @intCast(k);
    }
    return p[0..len];
}

/// Every element of a seqable, into a new array on the heap.
pub fn toSlice(v: Value) E![]Value {
    if (v.is(.vector)) {
        const vec = v.as(value.Vector);
        const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(@as(usize, vec.count) * 8 + 8)));
        var i: u32 = 0;
        while (i < vec.count) : (i += 32) {
            const leaf = coll.vecLeaf(vec, i);
            @memcpy(p[i .. i + leaf.len], leaf);
        }
        return p[0..vec.count];
    }
    if (v.is(.vec_seq)) return vecSeqSlice(v.as(value.VecSeq));
    var cap: usize = 16;
    var p: [*]Value = @ptrCast(@alignCast(try heap.bytes(cap * 8)));
    var n: usize = 0;
    var s = try seq(v);
    // A lazy seq that ends up a vector's seq (drop-while over a vector).
    if (s != .nil and s.is(.vec_seq)) return vecSeqSlice(s.as(value.VecSeq));
    while (s != .nil) {
        if (s.is(.chunked_cons)) {
            const ch = s.as(value.ChunkedCons).chunk.as(value.Chunk);
            const vals = ch.vals();
            if (n + vals.len > cap) {
                const ncap = @max(cap * 2, n + vals.len);
                const np: [*]Value = @ptrCast(@alignCast(try heap.bytes(ncap * 8)));
                @memcpy(np[0..n], p[0..n]);
                p = np;
                cap = ncap;
            }
            @memcpy(p[n .. n + vals.len], vals);
            @import("gc.zig").writeBarrier(@intFromPtr(p));
            n += vals.len;
            s = try seq(s.as(value.ChunkedCons).more);
            continue;
        }
        if (n == cap) {
            const np: [*]Value = @ptrCast(@alignCast(try heap.bytes(cap * 16)));
            @memcpy(np[0..n], p[0..n]);
            p = np;
            cap *= 2;
        }
        p[n] = try first(s);
        @import("gc.zig").writeBarrier(@intFromPtr(p));
        n += 1;
        s = try next(s);
    }
    return p[0..n];
}
