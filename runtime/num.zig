//! The numeric tower: long (fixnum or boxed), double, ratio, bigint and
//! bigdec, with Clojure's contagion (long < bigint < ratio < bigdec <
//! double), its = categories and overflow as ArithmeticException.
//! Estimate: fixnum + fixnum is decode, add with overflow branch, encode:
//! a few ns, no allocation unless the result leaves 61 bits.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const hash = @import("hash.zig");
const str = @import("str.zig");
const printer = @import("printer.zig");
const Value = value.Value;
const E = err.Error;

pub const Kind = enum(u8) { long, bigint, ratio, bigdec, double };

pub inline fn isNumber(v: Value) bool {
    if (v.isFix()) return true;
    const t = v.tag() orelse return false;
    return @backingInt(t) <= @backingInt(value.Tag.bigdec);
}

pub inline fn kind(v: Value) Kind {
    if (v.isFix()) return .long;
    return switch (v.obj().tag) {
        .long => .long,
        .double => .double,
        .ratio => .ratio,
        .bigint => .bigint,
        .bigdec => .bigdec,
        else => unreachable,
    };
}

pub fn makeLong(i: i64) E!Value {
    if (Value.fitsFix(i)) return Value.makeFix(i);
    const l = try heap.alloc(value.Long, 0);
    l.v = i;
    return Value.fromObj(l);
}

/// A boxed integer's Java class, in its header's aux: Long unless
/// (byte x), (short x) or a byte[] or short[] made it a Byte or Short.
pub const Width = enum(u8) { long = 0, int = 1, short = 2, byte = 3 };

pub fn widthOf(v: Value) Width {
    if (!v.is(.long)) return .long;
    return @fromBackingInt(@intCast(v.obj().aux));
}

/// Every Byte, made once as Java's Byte cache is: a byte[] element is one
/// of these, so reading bytes allocates nothing.
pub var byte_boxes: [256]Value = @splat(.nil);

pub fn makeByte(i: i8) E!Value {
    const k: u8 = @bitCast(i);
    if (byte_boxes[k] == .nil) {
        const l = try heap.alloc(value.Long, 0);
        l.v = i;
        l.h.aux = @backingInt(Width.byte);
        byte_boxes[k] = Value.fromObj(l);
    }
    return byte_boxes[k];
}

pub fn makeShort(i: i16) E!Value {
    if (i >= -128 and i <= 127) {
        const k: u8 = @bitCast(@as(i8, @intCast(i)));
        if (short_boxes[k] != .nil) return short_boxes[k];
    }
    const l = try heap.alloc(value.Long, 0);
    l.v = i;
    l.h.aux = @backingInt(Width.short);
    const v = Value.fromObj(l);
    if (i >= -128 and i <= 127) short_boxes[@as(u8, @bitCast(@as(i8, @intCast(i))))] = v;
    return v;
}

/// Shorts -128..127, cached as Java's Short.valueOf does.
pub var short_boxes: [256]Value = @splat(.nil);

pub fn makeDouble(d: f64) E!Value {
    const o = try heap.alloc(value.Double, 0);
    o.v = d;
    return Value.fromObj(o);
}

pub fn makeBig(i: i128) E!Value {
    const o = try heap.alloc(value.BigInt, 0);
    const u: u128 = @bitCast(i);
    o.lo = @truncate(u);
    o.hi = @intCast(i >> 64);
    return Value.fromObj(o);
}

/// n/d in lowest terms; a whole result is a long (or bigint).
pub fn makeRatio(n0: i128, d0: i128) E!Value {
    if (d0 == 0) return err.throwf(.ArithmeticException, "Divide by zero", .{});
    var n = n0;
    var d = d0;
    if (d < 0) {
        n = -n;
        d = -d;
    }
    const g = gcd(if (n < 0) -n else n, d);
    if (g > 1) {
        n = @divExact(n, g);
        d = @divExact(d, g);
    }
    if (d == 1) return fromI128(n, false);
    if (n < std.math.minInt(i64) or n > std.math.maxInt(i64) or d > std.math.maxInt(i64))
        return err.throwf(.ArithmeticException, "ratio overflow", .{});
    const o = try heap.alloc(value.Ratio, 0);
    o.n = @intCast(n);
    o.d = @intCast(d);
    return Value.fromObj(o);
}

fn gcd(a0: i128, b0: i128) i128 {
    var a = a0;
    var b = b0;
    while (b != 0) {
        const t = @rem(a, b);
        a = b;
        b = t;
    }
    return a;
}

fn fromI128(i: i128, big: bool) E!Value {
    if (big) return makeBig(i);
    if (i < std.math.minInt(i64) or i > std.math.maxInt(i64)) return makeBig(i);
    return makeLong(@intCast(i));
}

pub inline fn longOf(v: Value) i64 {
    if (v.isFix()) return v.fix();
    return v.as(value.Long).v;
}

pub fn isLong(v: Value) bool {
    return v.isFix() or v.is(.long);
}

pub fn toDouble(v: Value) E!f64 {
    return switch (kind(v)) {
        .long => @floatFromInt(longOf(v)),
        .double => v.as(value.Double).v,
        .ratio => @as(f64, @floatFromInt(v.as(value.Ratio).n)) / @as(f64, @floatFromInt(v.as(value.Ratio).d)),
        .bigint => @floatFromInt(v.as(value.BigInt).get()),
        .bigdec => v.as(value.BigDec).v,
    };
}

/// An integer's value, a long's or a BigInt's; null for any other number.
pub fn integerOf(v: Value) ?i128 {
    if (!isNumber(v)) return null;
    return switch (kind(v)) {
        .long, .bigint => toI128(v),
        else => null,
    };
}

fn toI128(v: Value) i128 {
    return switch (kind(v)) {
        .long => longOf(v),
        .bigint => v.as(value.BigInt).get(),
        else => unreachable,
    };
}

/// A long from any number, truncating as (long x) does.
pub fn toLong(v: Value) E!i64 {
    if (v.isFix()) return v.fix();
    if (!isNumber(v)) return notNumber(v);
    return switch (kind(v)) {
        .long => longOf(v),
        .double, .bigdec => blk: {
            const d = try toDouble(v);
            if (std.math.isNan(d)) break :blk 0;
            if (d >= 9.223372036854775807e18) break :blk std.math.maxInt(i64);
            if (d <= -9.223372036854775808e18) break :blk std.math.minInt(i64);
            break :blk @intFromFloat(d);
        },
        .ratio => @divTrunc(v.as(value.Ratio).n, v.as(value.Ratio).d),
        .bigint => @truncate(v.as(value.BigInt).get()),
    };
}

pub fn notNumber(v: Value) E {
    // nil is a NullPointerException with no message, as Clojure's Numbers
    // unboxing it is (corpus case core-arith-nil).
    if (v == .nil) return err.throwValue(try err.make(.NullPointerException, .nil, .nil, .nil));
    var b = str.Builder{};
    printer.className(&b, v) catch {};
    return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Number", .{b.slice()});
}

inline fn check2(a: Value, b: Value) E!Kind {
    if (!isNumber(a)) return notNumber(a);
    if (!isNumber(b)) return notNumber(b);
    return @fromBackingInt(@intCast(@max(@backingInt(kind(a)), @backingInt(kind(b)))));
}

const RatioParts = struct { n: i128, d: i128 };
fn ratioParts(v: Value) RatioParts {
    return switch (kind(v)) {
        .ratio => .{ .n = v.as(value.Ratio).n, .d = v.as(value.Ratio).d },
        else => .{ .n = toI128(v), .d = 1 },
    };
}

fn bigOverflow() E {
    return err.throwf(.ArithmeticException, "BigInteger would overflow supported range", .{});
}

fn overflow() E {
    return err.throwf(.ArithmeticException, "long overflow", .{});
}

pub const Op = enum { add, sub, mul };

/// + - * with Clojure's contagion; promote makes long overflow a bigint
/// (+' -' *').
pub fn arith(op: Op, a: Value, b: Value, promote: bool) E!Value {
    if (a.isFix() and b.isFix()) {
        const x = a.fix();
        const y = b.fix();
        // Fixnums are 61 bits, so add and sub cannot overflow i64.
        switch (op) {
            .add => return makeLong(x + y),
            .sub => return makeLong(x - y),
            .mul => {
                const r = @mulWithOverflow(x, y);
                if (r[1] == 0) return makeLong(r[0]);
                if (promote) return makeBig(@as(i128, x) * y);
                return overflow();
            },
        }
    }
    switch (try check2(a, b)) {
        .long => {
            const x = longOf(a);
            const y = longOf(b);
            const r = switch (op) {
                .add => @addWithOverflow(x, y),
                .sub => @subWithOverflow(x, y),
                .mul => @mulWithOverflow(x, y),
            };
            if (r[1] == 0) return makeLong(r[0]);
            if (!promote) return overflow();
            const wide: i128 = switch (op) {
                .add => @as(i128, x) + y,
                .sub => @as(i128, x) - y,
                .mul => @as(i128, x) * y,
            };
            return makeBig(wide);
        },
        .bigint => {
            const x = toI128(a);
            const y = toI128(b);
            const r = switch (op) {
                .add => @addWithOverflow(x, y),
                .sub => @subWithOverflow(x, y),
                .mul => @mulWithOverflow(x, y),
            };
            if (r[1] != 0) return bigOverflow();
            return makeBig(r[0]);
        },
        .ratio => {
            const p = ratioParts(a);
            const q = ratioParts(b);
            return switch (op) {
                .add => makeRatio(p.n * q.d + q.n * p.d, p.d * q.d),
                .sub => makeRatio(p.n * q.d - q.n * p.d, p.d * q.d),
                .mul => makeRatio(p.n * q.n, p.d * q.d),
            };
        },
        .double, .bigdec => |k| {
            const x = try toDouble(a);
            const y = try toDouble(b);
            const r = switch (op) {
                .add => x + y,
                .sub => x - y,
                .mul => x * y,
            };
            if (k == .bigdec) return makeBigDec(r);
            return makeDouble(r);
        },
    }
}

/// new BigDecimal(String) and (bigdec s): the text as Java accepts it, held
/// as the reader holds an M literal (its double and its text).
pub fn bigDecOfString(s: []const u8) E!Value {
    for (s, 0..) |c, i| {
        const ok = std.ascii.isDigit(c) or c == '.' or c == 'e' or c == 'E' or ((c == '-' or c == '+') and (i == 0 or s[i - 1] == 'e' or s[i - 1] == 'E'));
        if (!ok) return err.throwf(.NumberFormatException, "Character {c} is neither a decimal digit number, decimal point, nor \"e\" notation exponential mark.", .{c});
    }
    const d = std.fmt.parseFloat(f64, s) catch return err.throwf(.NumberFormatException, "No digits found.", .{});
    const text = try str.fromBytes(if (s.len > 0 and s[0] == '+') s[1..] else s);
    const o = try heap.alloc(value.BigDec, 0);
    o.v = d;
    o.text = text;
    return Value.fromObj(o);
}

pub fn makeBigDec(d: f64) E!Value {
    var buf: [64]u8 = undefined;
    const s = std.fmt.bufPrint(&buf, "{d}", .{d}) catch "0";
    const text = try str.fromBytes(s);
    const o = try heap.alloc(value.BigDec, 0);
    o.v = d;
    o.text = text;
    return Value.fromObj(o);
}

pub fn divide(a: Value, b: Value) E!Value {
    switch (try check2(a, b)) {
        .long, .bigint, .ratio => {
            const p = ratioParts(a);
            const q = ratioParts(b);
            if (q.n == 0) return err.throwf(.ArithmeticException, "Divide by zero", .{});
            const big = kind(a) == .bigint or kind(b) == .bigint;
            const r = try makeRatio(p.n * q.d, p.d * q.n);
            if (big and isLong(r)) return makeBig(longOf(r));
            return r;
        },
        .double => return makeDouble((try toDouble(a)) / (try toDouble(b))),
        .bigdec => {
            const y = try toDouble(b);
            if (y == 0) return err.throwf(.ArithmeticException, "Division by zero", .{});
            return makeBigDec((try toDouble(a)) / y);
        },
    }
}

pub const IntDiv = enum { quot, rem, mod };

pub fn intDiv(op: IntDiv, a: Value, b: Value) E!Value {
    const k = try check2(a, b);
    if (k == .double or k == .bigdec or k == .ratio) {
        const x = try toDouble(a);
        const y = try toDouble(b);
        if (y == 0 and k != .double) return err.throwf(.ArithmeticException, "Divide by zero", .{});
        if (y == 0) return err.throwf(.ArithmeticException, "Divide by zero", .{});
        const q = x / y;
        const tq = if (q < 0) @ceil(q) else @floor(q);
        return switch (op) {
            .quot => makeDouble(tq),
            .rem => makeDouble(x - tq * y),
            .mod => blk: {
                const m = x - tq * y;
                if (m != 0 and ((m < 0) != (y < 0))) break :blk makeDouble(m + y);
                break :blk makeDouble(m);
            },
        };
    }
    const x = toI128(a);
    const y = toI128(b);
    if (y == 0) return err.throwf(.ArithmeticException, "Divide by zero", .{});
    const big = k == .bigint;
    return switch (op) {
        .quot => fromI128(@divTrunc(x, y), big),
        .rem => fromI128(@rem(x, y), big),
        .mod => fromI128(@mod(x, y), big),
    };
}

pub fn negate(a: Value) E!Value {
    return arith(.sub, Value.makeFix(0), a, false);
}

pub fn compare(a: Value, b: Value) E!i32 {
    if (a.isFix() and b.isFix()) {
        const x = a.fix();
        const y = b.fix();
        return if (x < y) -1 else if (x > y) 1 else 0;
    }
    switch (try check2(a, b)) {
        .long, .bigint => {
            const x = toI128(a);
            const y = toI128(b);
            return if (x < y) -1 else if (x > y) 1 else 0;
        },
        .ratio => {
            const p = ratioParts(a);
            const q = ratioParts(b);
            const x = p.n * q.d;
            const y = q.n * p.d;
            return if (x < y) -1 else if (x > y) 1 else 0;
        },
        .double, .bigdec => {
            const x = try toDouble(a);
            const y = try toDouble(b);
            return if (x < y) -1 else if (x > y) 1 else 0;
        },
    }
}

/// Ordered comparison as < does: false whenever a NaN is involved.
pub fn lessThan(a: Value, b: Value) E!bool {
    if (a.isFix() and b.isFix()) return a.fix() < b.fix();
    const k = try check2(a, b);
    if (k == .double) return (try toDouble(a)) < (try toDouble(b));
    return (try compare(a, b)) < 0;
}

pub fn lessEq(a: Value, b: Value) E!bool {
    if (a.isFix() and b.isFix()) return a.fix() <= b.fix();
    const k = try check2(a, b);
    if (k == .double) return (try toDouble(a)) <= (try toDouble(b));
    return (try compare(a, b)) <= 0;
}

/// ==: numeric equality across categories.
pub fn numEq(a: Value, b: Value) E!bool {
    if (a.isFix() and b.isFix()) return a == b;
    const k = try check2(a, b);
    if (k == .double) return (try toDouble(a)) == (try toDouble(b));
    return (try compare(a, b)) == 0;
}

const Category = enum { integer, floating, ratio, decimal };
fn category(v: Value) Category {
    return switch (kind(v)) {
        .long, .bigint => .integer,
        .double => .floating,
        .ratio => .ratio,
        .bigdec => .decimal,
    };
}

/// = on numbers: equal only within one category, (= 1 1.0) is false.
pub fn equiv(a: Value, b: Value) E!bool {
    if (category(a) != category(b)) return false;
    if (category(a) == .floating) return (try toDouble(a)) == (try toDouble(b));
    return (try compare(a, b)) == 0;
}

fn bigHash(i: i128) u32 {
    // BigInteger.hashCode: 31-polynomial over 32-bit magnitude words, times signum.
    if (i == 0) return 0;
    var mag: u128 = if (i < 0) @intCast(-i) else @intCast(i);
    var words: [4]u32 = undefined;
    var n: usize = 0;
    while (mag != 0) : (mag >>= 32) {
        words[n] = @truncate(mag);
        n += 1;
    }
    var h: u32 = 0;
    var k = n;
    while (k > 0) {
        k -= 1;
        h = 31 *% h +% words[k];
    }
    return if (i < 0) 0 -% h else h;
}

pub fn hasheq(v: Value) u32 {
    switch (kind(v)) {
        .long => return hash.hashLong(longOf(v)),
        .bigint => {
            const i = v.as(value.BigInt).get();
            if (i >= std.math.minInt(i64) and i <= std.math.maxInt(i64)) return hash.hashLong(@intCast(i));
            return bigHash(i);
        },
        .double => {
            const d = v.as(value.Double).v;
            if (d == 0) return 0;
            const bits: u64 = if (std.math.isNan(d)) 0x7ff8000000000000 else @bitCast(d);
            return @truncate(bits ^ (bits >> 32));
        },
        .ratio => return bigHash(v.as(value.Ratio).n) ^ bigHash(v.as(value.Ratio).d),
        .bigdec => {
            const d = v.as(value.BigDec).v;
            const bits: u64 = @bitCast(d);
            return @truncate(bits ^ (bits >> 32));
        },
    }
}

pub fn isZero(v: Value) E!bool {
    if (v.isFix()) return v.fix() == 0;
    if (!isNumber(v)) return notNumber(v);
    return (try toDouble(v)) == 0;
}
