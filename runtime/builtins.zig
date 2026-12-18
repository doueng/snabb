//! Natives of clojure.core that are primitives or hot: arithmetic,
//! predicates, collections. The rest of clojure.core is Clojure in
//! core.clj. Every native checks its argument count with SCI's message.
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
const classes = @import("classes.zig");
const printer = @import("printer.zig");
const lib_seq = @import("lib_seq.zig");
const lib_str = @import("lib_str.zig");
const lib_ref = @import("lib_ref.zig");
const limits = @import("limits.zig");
const Value = value.Value;
const E = err.Error;

pub const Entry = struct { name: []const u8, f: *const value.NativeFn, internal: bool = false };

pub fn arity(args: []Value, min: usize, max: usize, name: []const u8) E!void {
    if (args.len < min or args.len > max) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.core/{s}", .{ args.len, name });
}

pub fn implArity(args: []Value, n: usize, name: []const u8) E!void {
    if (args.len != n) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: snabb.impl/{s}", .{ args.len, name });
}

pub fn strArg(v: Value, what: []const u8) E![]const u8 {
    if (!v.is(.string)) return err.throwf(.IllegalArgumentException, "{s} must be a string", .{what});
    return str.bytesOf(v);
}

pub fn makeNative(name: []const u8, f: *const value.NativeFn) E!Value {
    const name_v = try str.fromBytes(name);
    const n = try heap.alloc(value.Native, 0);
    n.fp = @ptrCast(f);
    n.name = name_v;
    n.meta = .nil;
    n.data = .nil;
    n.data2 = .nil;
    return Value.fromObj(n);
}

const all_tables = .{ &entries, &lib_seq.entries, &lib_str.entries, &lib_ref.entries, &@import("regex.zig").entries, &@import("lib_arr.zig").entries, &@import("lib_fiber.zig").entries, &@import("lib_ffi.zig").entries, &@import("lib_host.zig").entries, &@import("lib_io.zig").entries, &@import("lib_fs.zig").entries, &@import("lib_net.zig").entries, &@import("lib_proc.zig").entries, &@import("lib_zip.zig").entries, &@import("lib_time.zig").entries, &@import("lib_json.zig").entries, &@import("interop.zig").entries, &@import("lib_crypto.zig").entries, &@import("lib_flat.zig").entries, &@import("lib_facts.zig").entries, &@import("pool.zig").entries, &@import("lib_sim.zig").entries };

fn findEntry(name: []const u8) ?*const Entry {
    inline for (all_tables) |t| {
        for (t) |*e| if (std.mem.eql(u8, e.name, name)) return e;
    }
    return null;
}

pub var impl_ns: *value.Namespace = undefined;

/// Each table's effects (ns_image.zig): in all_tables' order.
const policies = [_]@import("ns_image.zig").Policy{ .pure, .pure, .pure, .listed, .pure, .pure, .all, .all, .listed, .pure, .all, .all, .all, .pure, .all, .pure, .pure, .pure, .all, .all, .all, .all };

pub fn init() !void {
    impl_ns = try ns.findOrCreateNs(try ns.intern(null, "snabb.impl"));
    comptime std.debug.assert(policies.len == all_tables.len);
    inline for (all_tables, 0..) |t, ti| {
        const fns = comptime @import("ns_image.zig").guarded(policies[ti], t.*);
        for (t, 0..) |*e, i| {
            const v = try makeNative(e.name, fns[i]);
            const slash_at = std.mem.indexOfScalar(u8, e.name, '/');
            if (slash_at != null and slash_at.? > 0 and slash_at.? + 1 < e.name.len) {
                const slash = slash_at.?;
                const home = try ns.findOrCreateNs(try ns.intern(null, e.name[0..slash]));
                _ = try ns.defNative(home, e.name[slash + 1 ..], v);
            } else {
                _ = try ns.defNative(if (e.internal) impl_ns else ns.core, e.name, v);
            }
        }
    }
}

pub fn nativeByNameOpt(name: []const u8) E!?Value {
    const d = ns.data(impl_ns);
    if (d.mappings.get(try ns.intern(null, name))) |v| return v.as(value.Var).root;
    if (ns.data(ns.core).mappings.get(try ns.intern(null, name))) |v| {
        if (findEntry(name) != null) return v.as(value.Var).root;
    }
    return null;
}

pub fn nativeByName(name: []const u8) E!Value {
    return (try nativeByNameOpt(name)) orelse err.throwf(.IllegalStateException, "missing native {s}", .{name});
}

pub fn callNative(name: []const u8, args: []const Value) E!Value {
    const e = findEntry(name) orelse return err.throwf(.IllegalStateException, "missing native {s}", .{name});
    var tmp: [8]Value = undefined;
    @memcpy(tmp[0..args.len], args);
    return e.f(tmp[0..args.len]);
}

pub fn builtinNs(name: []const u8) bool {
    const known = [_][]const u8{ "clojure.core", "clojure.string", "clojure.set", "clojure.walk", "clojure.edn", "clojure.pprint", "clojure.test", "clojure.java.io", "clojure.template", "clojure.zip", "clojure.data", "clojure.repl" };
    for (known) |k| if (std.mem.eql(u8, k, name)) return ns.findNs(ns.intern(null, name) catch return false) != null;
    return false;
}

// ---------------------------------------------------------------- numbers

fn add(args: []Value) E!Value {
    if (args.len == 2) return num.arith(.add, args[0], args[1], false);
    if (args.len == 0) return Value.makeFix(0);
    var acc = args[0];
    if (args.len == 1 and !num.isNumber(acc)) return num.notNumber(acc);
    for (args[1..]) |x| acc = try num.arith(.add, acc, x, false);
    return acc;
}

/// unchecked-add and friends: two longs wrap, as Java's long arithmetic
/// does; any other number is the checked operation.
fn unchecked(comptime op: num.Op, args: []Value, name: []const u8) E!Value {
    try arity(args, 2, 2, name);
    const a = args[0];
    const b = args[1];
    if (num.isNumber(a) and num.isNumber(b) and num.kind(a) == .long and num.kind(b) == .long) {
        const x = try num.toLong(a);
        const y = try num.toLong(b);
        return num.makeLong(switch (op) {
            .add => x +% y,
            .sub => x -% y,
            .mul => x *% y,
        });
    }
    return num.arith(op, a, b, false);
}
fn uncheckedAdd(args: []Value) E!Value {
    return unchecked(.add, args, "unchecked-add");
}
fn uncheckedSub(args: []Value) E!Value {
    return unchecked(.sub, args, "unchecked-subtract");
}
fn uncheckedMul(args: []Value) E!Value {
    return unchecked(.mul, args, "unchecked-multiply");
}
fn uncheckedInc(args: []Value) E!Value {
    try arity(args, 1, 1, "unchecked-inc");
    return unchecked(.add, @constCast(&[_]Value{ args[0], Value.makeFix(1) }), "unchecked-inc");
}
fn uncheckedDec(args: []Value) E!Value {
    try arity(args, 1, 1, "unchecked-dec");
    return unchecked(.sub, @constCast(&[_]Value{ args[0], Value.makeFix(1) }), "unchecked-dec");
}

fn addP(args: []Value) E!Value {
    var acc = Value.makeFix(0);
    for (args) |x| acc = try num.arith(.add, acc, x, true);
    return acc;
}

fn sub(args: []Value) E!Value {
    if (args.len == 2) return num.arith(.sub, args[0], args[1], false);
    try arity(args, 1, std.math.maxInt(usize), "-");
    if (args.len == 1) return num.negate(args[0]);
    var acc = args[0];
    for (args[1..]) |x| acc = try num.arith(.sub, acc, x, false);
    return acc;
}

fn subP(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "-'");
    if (args.len == 1) return num.arith(.sub, Value.makeFix(0), args[0], true);
    var acc = args[0];
    for (args[1..]) |x| acc = try num.arith(.sub, acc, x, true);
    return acc;
}

fn mul(args: []Value) E!Value {
    if (args.len == 2) return num.arith(.mul, args[0], args[1], false);
    var acc = Value.makeFix(1);
    if (args.len == 1 and !num.isNumber(args[0])) return num.notNumber(args[0]);
    for (args) |x| acc = try num.arith(.mul, acc, x, false);
    return acc;
}

fn mulP(args: []Value) E!Value {
    var acc = Value.makeFix(1);
    for (args) |x| acc = try num.arith(.mul, acc, x, true);
    return acc;
}

fn div(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "/");
    if (args.len == 1) return num.divide(Value.makeFix(1), args[0]);
    var acc = args[0];
    for (args[1..]) |x| acc = try num.divide(acc, x);
    return acc;
}

fn inc(args: []Value) E!Value {
    try arity(args, 1, 1, "inc");
    const x = args[0];
    if (x.isFix()) return num.makeLong(x.fix() + 1);
    return num.arith(.add, x, Value.makeFix(1), false);
}

fn incP(args: []Value) E!Value {
    try arity(args, 1, 1, "inc'");
    return num.arith(.add, args[0], Value.makeFix(1), true);
}

fn dec(args: []Value) E!Value {
    try arity(args, 1, 1, "dec");
    const x = args[0];
    if (x.isFix()) return num.makeLong(x.fix() - 1);
    return num.arith(.sub, x, Value.makeFix(1), false);
}

fn decP(args: []Value) E!Value {
    try arity(args, 1, 1, "dec'");
    return num.arith(.sub, args[0], Value.makeFix(1), true);
}

fn quot(args: []Value) E!Value {
    try arity(args, 2, 2, "quot");
    return num.intDiv(.quot, args[0], args[1]);
}
fn rem(args: []Value) E!Value {
    try arity(args, 2, 2, "rem");
    return num.intDiv(.rem, args[0], args[1]);
}
fn mod(args: []Value) E!Value {
    try arity(args, 2, 2, "mod");
    if (args[0].isFix() and args[1].isFix() and args[1].fix() != 0) return Value.makeFix(@mod(args[0].fix(), args[1].fix()));
    return num.intDiv(.mod, args[0], args[1]);
}

fn chain(args: []Value, name: []const u8, comptime f: fn (Value, Value) E!bool) E!Value {
    try arity(args, 1, std.math.maxInt(usize), name);
    if (args.len == 1) {
        if (!num.isNumber(args[0])) return num.notNumber(args[0]);
        return .true;
    }
    var i: usize = 0;
    while (i + 1 < args.len) : (i += 1) {
        if (!try f(args[i], args[i + 1])) return .false;
    }
    return .true;
}

fn ltF(a: Value, b: Value) E!bool {
    return num.lessThan(a, b);
}
fn gtF(a: Value, b: Value) E!bool {
    return num.lessThan(b, a);
}
fn leF(a: Value, b: Value) E!bool {
    return num.lessEq(a, b);
}
fn geF(a: Value, b: Value) E!bool {
    return num.lessEq(b, a);
}
fn numEqF(a: Value, b: Value) E!bool {
    return num.numEq(a, b);
}

fn lt(args: []Value) E!Value {
    if (args.len == 2 and args[0].isFix() and args[1].isFix()) return Value.bool_(args[0].fix() < args[1].fix());
    return chain(args, "<", ltF);
}
fn gt(args: []Value) E!Value {
    if (args.len == 2 and args[0].isFix() and args[1].isFix()) return Value.bool_(args[0].fix() > args[1].fix());
    return chain(args, ">", gtF);
}
fn le(args: []Value) E!Value {
    return chain(args, "<=", leF);
}
fn ge(args: []Value) E!Value {
    return chain(args, ">=", geF);
}
fn numEq(args: []Value) E!Value {
    return chain(args, "==", numEqF);
}

fn equals(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "=");
    var i: usize = 0;
    while (i + 1 < args.len) : (i += 1) {
        if (!try eq.equiv(args[i], args[i + 1])) return .false;
    }
    return .true;
}

fn notEquals(args: []Value) E!Value {
    const r = try equals(args);
    return Value.bool_(r == .false);
}

fn identical(args: []Value) E!Value {
    try arity(args, 2, 2, "identical?");
    const a = args[0];
    const b = args[1];
    if (a == b) return .true;
    // Small boxed longs are cached by the JVM (-128..127); fixnums cover them.
    return .false;
}

fn compareF(args: []Value) E!Value {
    try arity(args, 2, 2, "compare");
    return Value.makeFix(try eq.compare(args[0], args[1]));
}

fn hashF(args: []Value) E!Value {
    try arity(args, 1, 1, "hash");
    return Value.makeFix(@as(i32, @bitCast(try eq.hasheq(args[0]))));
}

fn numPred(args: []Value, name: []const u8) E!Value {
    try arity(args, 1, 1, name);
    if (!num.isNumber(args[0])) return num.notNumber(args[0]);
    return args[0];
}

fn zeroP(args: []Value) E!Value {
    const x = try numPred(args, "zero?");
    return Value.bool_(try num.isZero(x));
}
fn posP(args: []Value) E!Value {
    const x = try numPred(args, "pos?");
    if (x.isFix()) return Value.bool_(x.fix() > 0);
    return Value.bool_((try num.compare(x, Value.makeFix(0))) > 0 and !isNaN(x));
}
fn negP(args: []Value) E!Value {
    const x = try numPred(args, "neg?");
    if (x.isFix()) return Value.bool_(x.fix() < 0);
    return Value.bool_((try num.compare(x, Value.makeFix(0))) < 0 and !isNaN(x));
}
fn isNaN(x: Value) bool {
    return x.is(.double) and std.math.isNan(x.as(value.Double).v);
}
fn integerArg(args: []Value, name: []const u8) E!i64 {
    try arity(args, 1, 1, name);
    const x = args[0];
    if (num.isLong(x)) return num.longOf(x);
    if (x.is(.bigint)) return @truncate(x.as(value.BigInt).get());
    return err.throwf(.IllegalArgumentException, "Argument must be an integer: {s}", .{try showValue(x)});
}
fn evenP(args: []Value) E!Value {
    return Value.bool_(@mod(try integerArg(args, "even?"), 2) == 0);
}
fn oddP(args: []Value) E!Value {
    return Value.bool_(@mod(try integerArg(args, "odd?"), 2) != 0);
}

pub fn showValue(v: Value) E![]const u8 {
    var b = str.Builder{};
    try printer.prStr(&b, v, true);
    return b.slice();
}

fn maxF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "max");
    var m = args[0];
    if (!num.isNumber(m)) return num.notNumber(m);
    for (args[1..]) |x| {
        if (isNaN(x) or isNaN(m)) {
            m = try num.makeDouble(std.math.nan(f64));
            continue;
        }
        if (try num.lessThan(m, x)) m = x;
    }
    return m;
}
fn minF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "min");
    var m = args[0];
    if (!num.isNumber(m)) return num.notNumber(m);
    for (args[1..]) |x| {
        if (isNaN(x) or isNaN(m)) {
            m = try num.makeDouble(std.math.nan(f64));
            continue;
        }
        if (try num.lessThan(x, m)) m = x;
    }
    return m;
}
fn absF(args: []Value) E!Value {
    try arity(args, 1, 1, "abs");
    const x = args[0];
    if (!num.isNumber(x)) return num.notNumber(x);
    if (x.is(.double)) return num.makeDouble(@abs(x.as(value.Double).v));
    if ((try num.compare(x, Value.makeFix(0))) < 0) return num.negate(x);
    return x;
}

fn longArg(v: Value) E!i64 {
    if (num.isLong(v)) return num.longOf(v);
    if (!num.isNumber(v)) return num.notNumber(v);
    if (v.is(.double)) return err.throwf(.IllegalArgumentException, "bit operation not supported for: class java.lang.Double", .{});
    return num.toLong(v);
}

fn bitFold(args: []Value, name: []const u8, comptime op: enum { and_, or_, xor, andnot }) E!Value {
    try arity(args, 2, std.math.maxInt(usize), name);
    var acc = try longArg(args[0]);
    for (args[1..]) |x| {
        const y = try longArg(x);
        acc = switch (op) {
            .and_ => acc & y,
            .or_ => acc | y,
            .xor => acc ^ y,
            .andnot => acc & ~y,
        };
    }
    return num.makeLong(acc);
}
fn bitAnd(args: []Value) E!Value {
    if (args.len == 2 and args[0].isFix() and args[1].isFix()) return Value.makeFix(args[0].fix() & args[1].fix());
    return bitFold(args, "bit-and", .and_);
}
fn bitOr(args: []Value) E!Value {
    return bitFold(args, "bit-or", .or_);
}
fn bitXor(args: []Value) E!Value {
    return bitFold(args, "bit-xor", .xor);
}
fn bitAndNot(args: []Value) E!Value {
    return bitFold(args, "bit-and-not", .andnot);
}
fn bitNot(args: []Value) E!Value {
    try arity(args, 1, 1, "bit-not");
    return num.makeLong(~(try longArg(args[0])));
}
fn shiftArgs(args: []Value, name: []const u8) E!struct { i64, u6 } {
    try arity(args, 2, 2, name);
    const n = try longArg(args[1]);
    return .{ try longArg(args[0]), @intCast(@as(u64, @bitCast(n)) & 63) };
}
fn shl(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-shift-left");
    return num.makeLong(a[0] << a[1]);
}
fn shr(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-shift-right");
    return num.makeLong(a[0] >> a[1]);
}
fn ushr(args: []Value) E!Value {
    const a = try shiftArgs(args, "unsigned-bit-shift-right");
    return num.makeLong(@bitCast(@as(u64, @bitCast(a[0])) >> a[1]));
}
fn bitTest(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-test");
    return Value.bool_((a[0] >> a[1]) & 1 == 1);
}
fn bitSet(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-set");
    return num.makeLong(a[0] | (@as(i64, 1) << a[1]));
}
fn bitClear(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-clear");
    return num.makeLong(a[0] & ~(@as(i64, 1) << a[1]));
}
fn bitFlip(args: []Value) E!Value {
    const a = try shiftArgs(args, "bit-flip");
    return num.makeLong(a[0] ^ (@as(i64, 1) << a[1]));
}

fn longF(args: []Value) E!Value {
    try arity(args, 1, 1, "long");
    if (args[0].isChar()) return Value.makeFix(args[0].char());
    return num.makeLong(try num.toLong(args[0]));
}
fn intF(args: []Value) E!Value {
    try arity(args, 1, 1, "int");
    if (args[0].isChar()) return Value.makeFix(args[0].char());
    const l = try num.toLong(args[0]);
    if (l > std.math.maxInt(i32) or l < std.math.minInt(i32)) return err.throwf(.IllegalArgumentException, "Value out of range for int: {d}", .{l});
    return num.makeLong(l);
}
/// (byte x) and (short x): a Byte or Short, range-checked as Clojure's
/// RT.byteCast; the unchecked ones truncate.
fn byteF(args: []Value) E!Value {
    try arity(args, 1, 1, "byte");
    const l = if (args[0].isChar()) @as(i64, args[0].char()) else try num.toLong(args[0]);
    if (l > std.math.maxInt(i8) or l < std.math.minInt(i8)) return err.throwf(.IllegalArgumentException, "Value out of range for byte: {d}", .{l});
    return num.makeByte(@intCast(l));
}
fn shortF(args: []Value) E!Value {
    try arity(args, 1, 1, "short");
    const l = if (args[0].isChar()) @as(i64, args[0].char()) else try num.toLong(args[0]);
    if (l > std.math.maxInt(i16) or l < std.math.minInt(i16)) return err.throwf(.IllegalArgumentException, "Value out of range for short: {d}", .{l});
    return num.makeShort(@intCast(l));
}
fn uncheckedByteF(args: []Value) E!Value {
    try arity(args, 1, 1, "unchecked-byte");
    const l = if (args[0].isChar()) @as(i64, args[0].char()) else try num.toLong(args[0]);
    return num.makeByte(@truncate(l));
}
fn uncheckedIntF(args: []Value) E!Value {
    try arity(args, 1, 1, "unchecked-int");
    const l = if (args[0].isChar()) @as(i64, args[0].char()) else try num.toLong(args[0]);
    return num.makeLong(@as(i32, @truncate(l)));
}
fn uncheckedShortF(args: []Value) E!Value {
    try arity(args, 1, 1, "unchecked-short");
    const l = if (args[0].isChar()) @as(i64, args[0].char()) else try num.toLong(args[0]);
    return num.makeShort(@truncate(l));
}
fn doubleF(args: []Value) E!Value {
    try arity(args, 1, 1, "double");
    if (!num.isNumber(args[0])) return num.notNumber(args[0]);
    return num.makeDouble(try num.toDouble(args[0]));
}
fn bigintF(args: []Value) E!Value {
    try arity(args, 1, 1, "bigint");
    const x = args[0];
    if (x.is(.bigint)) return x;
    if (x.is(.string)) return num.makeBig(std.fmt.parseInt(i128, str.bytesOf(x), 10) catch return err.throwf(.NumberFormatException, "For input string: \"{s}\"", .{str.bytesOf(x)}));
    if (!num.isNumber(x)) return num.notNumber(x);
    if (x.is(.double)) return num.makeBig(@intFromFloat(x.as(value.Double).v));
    return num.makeBig(try num.toLong(x));
}
fn bigdecF(args: []Value) E!Value {
    try arity(args, 1, 1, "bigdec");
    const x = args[0];
    if (x.is(.bigdec)) return x;
    if (x.is(.string)) return num.bigDecOfString(str.bytesOf(x));
    if (num.isLong(x)) {
        var buf: [32]u8 = undefined;
        const text = try str.fromBytes(std.fmt.bufPrint(&buf, "{d}", .{num.longOf(x)}) catch unreachable);
        const o = try heap.alloc(value.BigDec, 0);
        o.v = @floatFromInt(num.longOf(x));
        o.text = text;
        return Value.fromObj(o);
    }
    return num.makeBigDec(try num.toDouble(x));
}
fn charF(args: []Value) E!Value {
    try arity(args, 1, 1, "char");
    if (args[0].isChar()) return args[0];
    const l = try num.toLong(args[0]);
    if (l < 0 or l > 0xFFFF) return err.throwf(.IllegalArgumentException, "Value out of range for char: {d}", .{l});
    return Value.makeChar(@intCast(l));
}
fn numerator(args: []Value) E!Value {
    try arity(args, 1, 1, "numerator");
    if (!args[0].is(.ratio)) return err.throwf(.ClassCastException, "not a Ratio", .{});
    return num.makeBig(args[0].as(value.Ratio).n);
}
fn denominator(args: []Value) E!Value {
    try arity(args, 1, 1, "denominator");
    if (!args[0].is(.ratio)) return err.throwf(.ClassCastException, "not a Ratio", .{});
    return num.makeBig(args[0].as(value.Ratio).d);
}

var rng = std.Random.DefaultPrng.init(0x5eed);
var rng_seeded = false;
fn random() std.Random {
    if (!rng_seeded) {
        rng_seeded = true;
        rng.seed(@truncate(@as(u128, @bitCast(sys.nanoTimestamp()))));
    }
    return rng.random();
}
const lib_sim = @import("lib_sim.zig");
fn randF(args: []Value) E!Value {
    try arity(args, 0, 1, "rand");
    const r = if (lib_sim.isActive()) lib_sim.randFloat() else random().float(f64);
    if (args.len == 1) return num.makeDouble(r * try num.toDouble(args[0]));
    return num.makeDouble(r);
}
fn randInt(args: []Value) E!Value {
    try arity(args, 1, 1, "rand-int");
    const n = try num.toDouble(args[0]);
    const r = if (lib_sim.isActive()) lib_sim.randFloat() else random().float(f64);
    return num.makeLong(@intFromFloat(@floor(r * n)));
}
pub fn shuffleSlice(items: []Value) void {
    random().shuffle(Value, items);
}

// ---------------------------------------------------------------- predicates

fn pred1(args: []Value, name: []const u8) E!Value {
    try arity(args, 1, 1, name);
    return args[0];
}

fn nilP(args: []Value) E!Value {
    return Value.bool_((try pred1(args, "nil?")) == .nil);
}
fn someP(args: []Value) E!Value {
    return Value.bool_((try pred1(args, "some?")) != .nil);
}
fn trueP(args: []Value) E!Value {
    return Value.bool_((try pred1(args, "true?")) == .true);
}
fn falseP(args: []Value) E!Value {
    return Value.bool_((try pred1(args, "false?")) == .false);
}
fn notF(args: []Value) E!Value {
    return Value.bool_(!(try pred1(args, "not")).truthy());
}
fn tagP(args: []Value, name: []const u8, t: value.Tag) E!Value {
    return Value.bool_((try pred1(args, name)).is(t));
}
fn stringP(args: []Value) E!Value {
    return tagP(args, "string?", .string);
}
fn symbolP(args: []Value) E!Value {
    return tagP(args, "symbol?", .symbol);
}
fn keywordP(args: []Value) E!Value {
    return tagP(args, "keyword?", .keyword);
}
fn charP(args: []Value) E!Value {
    return Value.bool_((try pred1(args, "char?")).isChar());
}
fn booleanP(args: []Value) E!Value {
    const x = try pred1(args, "boolean?");
    return Value.bool_(x == .true or x == .false);
}
fn numberP(args: []Value) E!Value {
    return Value.bool_(num.isNumber(try pred1(args, "number?")));
}
fn integerP(args: []Value) E!Value {
    const x = try pred1(args, "integer?");
    return Value.bool_(num.isLong(x) or x.is(.bigint));
}
fn intP(args: []Value) E!Value {
    return Value.bool_(num.isLong(try pred1(args, "int?")));
}
fn doubleP(args: []Value) E!Value {
    return tagP(args, "double?", .double);
}
fn ratioP(args: []Value) E!Value {
    return tagP(args, "ratio?", .ratio);
}
fn decimalP(args: []Value) E!Value {
    return tagP(args, "decimal?", .bigdec);
}
fn rationalP(args: []Value) E!Value {
    const x = try pred1(args, "rational?");
    return Value.bool_(num.isLong(x) or x.is(.bigint) or x.is(.ratio) or x.is(.bigdec));
}
/// A defrecord, or a deftype or Java class written in Clojure that has the
/// interface ID: as Clojure's map?, associative? and counted? see them.
fn recordWith(x: Value, id: classes.Id) bool {
    if (!x.is(.record)) return false;
    const c = x.as(value.Record).class;
    return c.record or classes.isa(c, classes.get(id));
}
fn mapP(args: []Value) E!Value {
    const x = try pred1(args, "map?");
    return Value.bool_(coll.isMap(x) or recordWith(x, .IPersistentMap));
}
fn vectorP(args: []Value) E!Value {
    const x = try pred1(args, "vector?");
    return Value.bool_(x.is(.vector) or x.is(.map_entry));
}
fn hashOrdered(args: []Value) E!Value {
    try arity(args, 1, 1, "hash-ordered-coll");
    return num.makeLong(@as(i32, @bitCast(try eq.orderedHash(if (args[0] == .nil) coll.empty_list else args[0]))));
}

fn hashUnordered(args: []Value) E!Value {
    try arity(args, 1, 1, "hash-unordered-coll");
    var h: u32 = 0;
    var n: u64 = 0;
    var s = try seq.seq(args[0]);
    while (s != .nil) : (n += 1) {
        h +%= try eq.hasheq(try seq.first(s));
        s = try seq.next(s);
    }
    return num.makeLong(@as(i32, @bitCast(@import("hash.zig").mixCollHash(h, n))));
}

/// Util.hashCombine: seed ^ (hash + 0x9e3779b9 + (seed << 6) + (seed >> 2)).
fn hashCombine(args: []Value) E!Value {
    try arity(args, 2, 2, "hash-combine");
    const seed: i32 = @truncate(try num.toLong(args[0]));
    const h: i32 = @truncate(try num.toLong(args[1]));
    const r = seed ^ (h +% @as(i32, @bitCast(@as(u32, 0x9e3779b9))) +% (seed << 6) +% (seed >> 2));
    return num.makeLong(r);
}

fn mapEntryNew(args: []Value) E!Value {
    try arity(args, 2, 2, "MapEntry/create");
    return coll.mapEntry(args[0], args[1]);
}

fn mapEntryP(args: []Value) E!Value {
    return tagP(args, "map-entry?", .map_entry);
}
fn listP(args: []Value) E!Value {
    return tagP(args, "list?", .list);
}
fn setP(args: []Value) E!Value {
    return Value.bool_(eq.isSet(try pred1(args, "set?")));
}
fn seqP(args: []Value) E!Value {
    const x = try pred1(args, "seq?");
    const t = x.tag() orelse return .false;
    return Value.bool_(switch (t) {
        .list, .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => true,
        else => false,
    });
}
fn collP(args: []Value) E!Value {
    const x = try pred1(args, "coll?");
    return Value.bool_(isColl(x));
}
pub fn isColl(x: Value) bool {
    const t = x.tag() orelse return false;
    return switch (t) {
        .list, .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .vector, .map_entry, .array_map, .shape_map, .hash_map, .sorted_map, .hash_set, .sorted_set, .iter_seq => true,
        // A defrecord, or a deftype that is a persistent collection; not a
        // Java class written in Clojure (clj/host.clj), such as FileTime.
        .record => recordWith(x, .IPersistentCollection),
        else => false,
    };
}
fn sequentialP(args: []Value) E!Value {
    return Value.bool_(eq.isSequential(try pred1(args, "sequential?")));
}
fn associativeP(args: []Value) E!Value {
    const x = try pred1(args, "associative?");
    return Value.bool_(coll.isMap(x) or x.is(.vector) or x.is(.map_entry) or recordWith(x, .Associative));
}
fn countedP(args: []Value) E!Value {
    const x = try pred1(args, "counted?");
    const t = x.tag() orelse return .false;
    return Value.bool_(switch (t) {
        .range => x.as(value.Range).count >= 0,
        .list, .vector, .map_entry, .array_map, .shape_map, .hash_map, .sorted_map, .hash_set, .sorted_set, .arr_seq, .vec_seq => true,
        .record => recordWith(x, .Counted),
        else => false,
    });
}
fn reversibleP(args: []Value) E!Value {
    const x = try pred1(args, "reversible?");
    if (x.is(.record)) return Value.bool_(classes.isa(x.as(value.Record).class, classes.get(.Reversible)));
    return Value.bool_(x.is(.vector) or x.is(.sorted_map) or x.is(.sorted_set) or x.is(.map_entry));
}
fn sortedP(args: []Value) E!Value {
    const x = try pred1(args, "sorted?");
    if (x.is(.record)) return Value.bool_(classes.isa(x.as(value.Record).class, classes.get(.Sorted)));
    return Value.bool_(x.is(.sorted_map) or x.is(.sorted_set));
}
/// (sorted-compare* sc a b): a and b compared as the sorted map or set sc
/// orders its keys, for subseq and rsubseq.
fn sortedCompare(args: []Value) E!Value {
    try arity(args, 3, 3, "sorted-compare*");
    const sc = args[0];
    const m = if (sc.is(.sorted_set)) sc.as(value.SortedSet).map else sc;
    if (!m.is(.sorted_map)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Sorted", .{try className(sc)});
    return Value.makeFix(try eq.compareWith(m.as(value.SortedMap).cmp, args[1], args[2]));
}
fn fnP(args: []Value) E!Value {
    const x = try pred1(args, "fn?");
    return Value.bool_(x.is(.fn_) or x.is(.native));
}
fn ifnP(args: []Value) E!Value {
    const x = try pred1(args, "ifn?");
    const t = x.tag() orelse return .false;
    return Value.bool_(switch (t) {
        .fn_, .native, .keyword, .symbol, .vector, .map_entry, .array_map, .shape_map, .hash_map, .sorted_map, .hash_set, .sorted_set, .var_ => true,
        .record => false,
        else => false,
    });
}
fn varP(args: []Value) E!Value {
    return tagP(args, "var?", .var_);
}
fn classP(args: []Value) E!Value {
    return tagP(args, "class?", .class);
}
fn recordP(args: []Value) E!Value {
    const x = try pred1(args, "record?");
    return Value.bool_(x.is(.record) and x.as(value.Record).class.record);
}
fn chunkedSeqP(args: []Value) E!Value {
    return Value.bool_(seq.isChunked(try pred1(args, "chunked-seq?")));
}
fn reducedP(args: []Value) E!Value {
    const x = try pred1(args, "reduced?");
    return Value.bool_(x.is(.reduced) and x.obj().aux == 0);
}
fn regexP(args: []Value) E!Value {
    return tagP(args, "regex?", .regex);
}
fn seqableP(args: []Value) E!Value {
    const x = try pred1(args, "seqable?");
    if (x == .nil or x.is(.string) or x.is(.array)) return .true;
    return Value.bool_(isColl(x));
}
fn indexedP(args: []Value) E!Value {
    const x = try pred1(args, "indexed?");
    return Value.bool_(x.is(.vector) or x.is(.map_entry));
}

fn symParts(v: Value) ?*value.Symbol {
    if (v.is(.symbol)) return v.as(value.Symbol);
    if (v.is(.keyword)) return v.as(value.Keyword).sym;
    return null;
}
fn identP(args: []Value, name: []const u8, sym: bool, kwd: bool, qual: ?bool) E!Value {
    const x = try pred1(args, name);
    if (!((sym and x.is(.symbol)) or (kwd and x.is(.keyword)))) return .false;
    const s = symParts(x).?;
    if (qual) |q| return Value.bool_((s.ns != .nil) == q);
    return .true;
}
fn simpleSymbolP(args: []Value) E!Value {
    return identP(args, "simple-symbol?", true, false, false);
}
fn qualifiedSymbolP(args: []Value) E!Value {
    return identP(args, "qualified-symbol?", true, false, true);
}
fn simpleKeywordP(args: []Value) E!Value {
    return identP(args, "simple-keyword?", false, true, false);
}
fn qualifiedKeywordP(args: []Value) E!Value {
    return identP(args, "qualified-keyword?", false, true, true);
}
fn identP_(args: []Value) E!Value {
    return identP(args, "ident?", true, true, null);
}
fn simpleIdentP(args: []Value) E!Value {
    return identP(args, "simple-ident?", true, true, false);
}
fn qualifiedIdentP(args: []Value) E!Value {
    return identP(args, "qualified-ident?", true, true, true);
}

fn instanceP(args: []Value) E!Value {
    try arity(args, 2, 2, "instance?");
    if (!args[0].is(.class)) {
        // A protocol: true for the types that implement it inline.
        if (coll.isMap(args[0])) {
            if (try coll.mapFind(args[0], try ns.kw("inline"))) |a| {
                if (!a.*.is(.atom)) return .false;
                const c = try rt.classOf(args[1]);
                return Value.bool_((try rt.get(a.*.as(value.Atom).val, c, .nil)) != .nil);
            }
        }
        return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Class", .{try className(args[0])});
    }
    const c = try rt.classOf(args[1]);
    if (c == .nil) return .false;
    return Value.bool_(classes.isa(c.as(value.Class), args[0].as(value.Class)));
}
fn classF(args: []Value) E!Value {
    try arity(args, 1, 1, "class");
    return rt.classOf(args[0]);
}
fn typeF(args: []Value) E!Value {
    try arity(args, 1, 1, "type");
    const m = try rt.meta(args[0]);
    if (coll.isMap(m)) {
        if (try coll.mapFind(m, try ns.kw("type"))) |p| return p.*;
    }
    return rt.classOf(args[0]);
}

// ---------------------------------------------------------------- collections

pub fn count(x: Value) E!u64 {
    if (x == .nil) return 0;
    if (!x.isObj()) return cantCount(x);
    return switch (x.obj().tag) {
        .list => x.as(value.List).count,
        .vector => x.as(value.Vector).count,
        .map_entry => 2,
        .array_map, .shape_map, .hash_map, .sorted_map => coll.mapCount(x),
        .hash_set => coll.mapCount(x.as(value.HashSet).map),
        .sorted_set => coll.mapCount(x.as(value.SortedSet).map),
        .string => x.as(value.Str).units,
        .record => blk: {
            const r = x.as(value.Record);
            if (try rt.objMethod(x, "count")) |f| return @intCast(try num.toLong(try rt.callObjMethod(f, x, &.{})));
            if (!r.class.record) return cantCount(x);
            break :blk r.len + (if (r.ext != .nil) coll.mapCount(r.ext) else 0);
        },
        .transient => transientCount(x),
        .array => x.as(value.Array).len,
        .string_builder => x.as(value.StringBuilder).len,
        .chunk => x.as(value.Chunk).count(),
        .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => seq.countSeq(x),
        else => cantCount(x),
    };
}

fn cantCount(x: Value) E {
    var b = str.Builder{};
    try printer.className(&b, x);
    return err.throwf(.UnsupportedOperationException, "count not supported on this type: {s}", .{shortClass(b.slice())});
}

pub fn shortClass(name: []const u8) []const u8 {
    const dot = std.mem.lastIndexOfScalar(u8, name, '.') orelse return name;
    return name[dot + 1 ..];
}

fn countF(args: []Value) E!Value {
    try arity(args, 1, 1, "count");
    return num.makeLong(@intCast(try count(args[0])));
}

pub fn conj1(c: Value, x: Value) E!Value {
    if (c == .nil) return coll.listFrom(&.{x});
    if (!c.isObj()) return cantConj(c);
    switch (c.obj().tag) {
        .vector, .map_entry => return coll.vecConj(c, x),
        .list => return withMetaKeep(c, try coll.cons(x, c)),
        .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => return coll.cons(x, c),
        .array_map, .shape_map, .hash_map, .sorted_map, .record => {
            if (c.is(.record) and c.as(value.Record).class.kind == 2) {
                if (try rt.objMethod(c, "cons")) |f| return rt.callObjMethod(f, c, &.{x});
            }
            if (x == .nil) return c;
            if (x.is(.vector) or x.is(.map_entry)) {
                if (coll.vecCount(x) != 2) return err.throwf(.IllegalArgumentException, "Vector arg to map conj must be a pair", .{});
                return assoc1(c, coll.vecNth(x, 0), coll.vecNth(x, 1));
            }
            var r = c;
            var s = try seq.seq(x);
            while (s != .nil) {
                const e = try seq.first(s);
                if (!(e.is(.vector) or e.is(.map_entry))) return err.throwf(.ClassCastException, "{s} cannot be cast to java.util.Map$Entry", .{try className(e)});
                r = try assoc1(r, coll.vecNth(e, 0), coll.vecNth(e, 1));
                s = try seq.next(s);
            }
            return r;
        },
        .hash_set => return coll.setConj(c, x),
        .sorted_set => return coll.sortedSetConj(c, x),
        else => return cantConj(c),
    }
}

fn withMetaKeep(old: Value, new: Value) E!Value {
    const m = old.as(value.List).meta;
    if (m == .nil) return new;
    return rt.withMeta(new, m);
}

pub fn className(v: Value) E![]const u8 {
    var b = str.Builder{};
    try printer.className(&b, v);
    return b.slice();
}

fn cantConj(c: Value) E {
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentCollection", .{try className(c)});
}

fn conjF(args: []Value) E!Value {
    if (args.len == 0) return coll.empty_vector;
    var c = args[0];
    for (args[1..]) |x| c = try conj1(c, x);
    return c;
}

pub fn assoc1(c: Value, k: Value, x: Value) E!Value {
    if (c == .nil) return coll.mapFromKvs(&.{ k, x }, false);
    if (!c.isObj()) return cantAssoc(c);
    switch (c.obj().tag) {
        .array_map, .shape_map, .hash_map, .sorted_map => return coll.mapAssoc(c, k, x),
        .vector, .map_entry => {
            if (!num.isLong(k)) return err.throwf(.IllegalArgumentException, "Key must be integer", .{});
            const i = num.longOf(k);
            if (i < 0 or i > coll.vecCount(c)) return err.throwf(.IndexOutOfBoundsException, "", .{});
            return coll.vecAssoc(c, @intCast(i), x);
        },
        .record => return recordAssoc(c, k, x),
        else => return cantAssoc(c),
    }
}

fn cantAssoc(c: Value) E {
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Associative", .{try className(c)});
}

/// (update-in m ks f & args), natively: the path's maps read down with get,
/// f called on the leaf, the results assoc'd back up, as clojure.core's
/// recursion does; an empty path is the nil key, as there.
fn updateInF(args: []Value) E!Value {
    try arity(args, 3, std.math.maxInt(usize), "update-in");
    // A path of up to 8 keys, nearly all of them, works in a small frame:
    // ReleaseSafe fills an undefined array with 0xAA, and two arrays of
    // update_in_depth_max cost a 4 KB memset per call (T412). A longer path
    // goes on from where it stopped, so the path is walked once.
    var keys: [8]Value = undefined;
    var n: usize = 0;
    var s = try seq.seq(args[1]);
    while (s != .nil and n < keys.len) : (n += 1) {
        keys[n] = try seq.first(s);
        s = try seq.next(s);
    }
    if (s == .nil) return updateInKeys(keys.len, args, keys[0..n]);
    return updateInLong(args, keys[0..n], s);
}

/// update-in past 8 keys: the keys read so far, then the rest of the path.
noinline fn updateInLong(args: []Value, head: []const Value, rest: Value) E!Value {
    var keys: [limits.update_in_depth_max]Value = undefined;
    @memcpy(keys[0..head.len], head);
    var n = head.len;
    var s = rest;
    while (s != .nil) : (n += 1) {
        if (n == keys.len) return err.throwf(.IllegalArgumentException, "update-in path longer than {d} keys (limits.update_in_depth_max)", .{keys.len});
        keys[n] = try seq.first(s);
        s = try seq.next(s);
    }
    return updateInKeys(keys.len, args, keys[0..n]);
}

/// update-in over the path's keys, with room for cap maps.
inline fn updateInKeys(comptime cap: usize, args: []Value, path: []const Value) E!Value {
    var keys: []const Value = path;
    const nil_path = [1]Value{.nil};
    if (keys.len == 0) keys = &nil_path;
    const n = keys.len;
    var maps: [cap]Value = undefined;
    maps[0] = args[0];
    for (1..n) |i| maps[i] = try rt.get(maps[i - 1], keys[i - 1], .nil);
    const extra = args[3..];
    const cur_val = try rt.get(maps[n - 1], keys[n - 1], .nil);
    var buf: [17]Value = undefined;
    const call_args: []Value = if (extra.len + 1 <= buf.len) buf[0 .. extra.len + 1] else blk: {
        const p: [*]Value = @ptrCast(@alignCast(try heap.bytes((extra.len + 1) * 8)));
        break :blk p[0 .. extra.len + 1];
    };
    call_args[0] = cur_val;
    @memcpy(call_args[1..], extra);
    var r = try eval.call(args[2], call_args);
    var i = n;
    while (i > 0) {
        i -= 1;
        r = try assoc1(maps[i], keys[i], r);
    }
    return r;
}

fn assocF(args: []Value) E!Value {
    if (args.len < 3 or args.len % 2 == 0) {
        if (args.len >= 3) return err.throwf(.IllegalArgumentException, "assoc expects even number of arguments after map/vector, found odd number", .{});
        try arity(args, 3, 3, "assoc");
    }
    var c = args[0];
    var i: usize = 1;
    while (i < args.len) : (i += 2) c = try assoc1(c, args[i], args[i + 1]);
    return c;
}

fn dissocF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "dissoc");
    var c = args[0];
    if (c == .nil) return .nil;
    for (args[1..]) |k| {
        if (c.is(.record)) {
            c = try recordDissoc(c, k);
        } else if (coll.isMap(c)) {
            c = try coll.mapDissoc(c, k);
        } else return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentMap", .{try className(c)});
    }
    return c;
}

fn disjF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "disj");
    var c = args[0];
    if (c == .nil) return .nil;
    for (args[1..]) |k| {
        if (c.is(.hash_set)) {
            c = try coll.setDisj(c, k);
        } else if (c.is(.sorted_set)) {
            c = try coll.sortedSetDisj(c, k);
        } else return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentSet", .{try className(c)});
    }
    return c;
}

fn getF(args: []Value) E!Value {
    try arity(args, 2, 3, "get");
    return rt.get(args[0], args[1], if (args.len == 3) args[2] else .nil);
}

pub fn contains(c: Value, k: Value) E!bool {
    if (c == .nil) return false;
    if (!c.isObj()) return cantContains(c);
    switch (c.obj().tag) {
        .array_map, .shape_map, .hash_map, .sorted_map => return (try coll.mapFind(c, k)) != null,
        .hash_set, .sorted_set => return (try coll.mapFind(eq.setMap(c), k)) != null,
        .vector, .map_entry, .string, .array => {
            if (!num.isLong(k)) return false;
            const i = num.longOf(k);
            return i >= 0 and i < try count(c);
        },
        .record => {
            // A java.util.Map or Set answers through its own method, as
            // Clojure's contains? asks containsKey and contains.
            if (try rt.objMethod(c, "containsKey")) |m| return (try rt.callObjMethod(m, c, &.{k})).truthy();
            if (try rt.objMethod(c, "contains")) |m| return (try rt.callObjMethod(m, c, &.{k})).truthy();
            return (try rt.get(c, k, .unbound)) != .unbound;
        },
        .transient => return (try transientGet(c, k, .unbound)) != .unbound,
        else => return cantContains(c),
    }
}

fn cantContains(c: Value) E {
    return err.throwf(.IllegalArgumentException, "contains? not supported on type: {s}", .{try className(c)});
}

fn containsF(args: []Value) E!Value {
    try arity(args, 2, 2, "contains?");
    return Value.bool_(try contains(args[0], args[1]));
}

fn findF(args: []Value) E!Value {
    try arity(args, 2, 2, "find");
    const c = args[0];
    const k = args[1];
    if (c == .nil) return .nil;
    if (coll.isMap(c)) {
        if (try coll.mapFind(c, k)) |p| {
            // The stored key, not the probe.
            const kvs_base = p;
            _ = kvs_base;
            return coll.mapEntry(k, p.*);
        }
        return .nil;
    }
    if (c.is(.vector) or c.is(.record)) {
        const v = try rt.get(c, k, .unbound);
        if (v == .unbound) return .nil;
        return coll.mapEntry(k, v);
    }
    return .nil;
}

pub fn nth(c: Value, i: i64, nf: ?Value) E!Value {
    if (c == .nil) return nf orelse .nil;
    if (!c.isObj()) return nthUnsupported(c);
    switch (c.obj().tag) {
        .vector, .map_entry => {
            if (i >= 0 and i < coll.vecCount(c)) return coll.vecNth(c, @intCast(i));
        },
        .string => {
            const s = c.as(value.Str);
            if (i >= 0 and i < s.units) return Value.makeChar(str.charAt(s, @intCast(i)));
            if (nf == null) return err.throwf(.StringIndexOutOfBoundsException, "index {d}, length {d}", .{ i, s.units });
        },
        .array => {
            const a = c.as(value.Array);
            if (i >= 0 and i < a.len) return @import("lib_arr.zig").getElem(a, @intCast(i));
        },
        .list, .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => {
            if (i >= 0) {
                var s = try seq.seq(c);
                var k: i64 = 0;
                while (s != .nil) : (k += 1) {
                    if (k == i) return seq.first(s);
                    s = try seq.next(s);
                }
            }
        },
        .chunk => {
            const ch = c.as(value.Chunk);
            if (i >= 0 and i < ch.count()) return ch.vals()[@intCast(i)];
        },
        // A java.util.List written in Clojure (clj/jdk.clj): its get, as
        // Clojure's nth on a RandomAccess list.
        .record => {
            if (try rt.objMethod(c, "subList") == null) return nthUnsupported(c);
            const size = try rt.callObjMethod((try rt.objMethod(c, "size")) orelse return nthUnsupported(c), c, &.{});
            const n = try num.toLong(size);
            if (i >= 0 and i < n) return rt.callObjMethod((try rt.objMethod(c, "get")) orelse return nthUnsupported(c), c, &.{try num.makeLong(i)});
            if (nf == null) return err.throwf(.IndexOutOfBoundsException, "Index {d} out of bounds for length {d}", .{ i, n });
        },
        else => return nthUnsupported(c),
    }
    if (nf) |x| return x;
    return err.throwf(.IndexOutOfBoundsException, "", .{});
}

fn nthUnsupported(c: Value) E {
    return err.throwf(.UnsupportedOperationException, "nth not supported on this type: {s}", .{shortClass(try className(c))});
}

fn nthF(args: []Value) E!Value {
    try arity(args, 2, 3, "nth");
    if (!num.isNumber(args[1])) return num.notNumber(args[1]);
    return nth(args[0], try num.toLong(args[1]), if (args.len == 3) args[2] else null);
}

fn firstF(args: []Value) E!Value {
    try arity(args, 1, 1, "first");
    return seq.first(args[0]);
}
fn nextF(args: []Value) E!Value {
    try arity(args, 1, 1, "next");
    return seq.next(args[0]);
}
fn restF(args: []Value) E!Value {
    try arity(args, 1, 1, "rest");
    return seq.rest(args[0]);
}
fn seqF(args: []Value) E!Value {
    try arity(args, 1, 1, "seq");
    return seq.seq(args[0]);
}
fn secondF(args: []Value) E!Value {
    try arity(args, 1, 1, "second");
    return seq.first(try seq.next(args[0]));
}
fn consF(args: []Value) E!Value {
    try arity(args, 2, 2, "cons");
    const s = args[1];
    if (s == .nil) return coll.listFrom(&.{args[0]});
    if (s.is(.list) or seq.isSeq(s) or s.is(.lazy_seq)) {
        const c = try heap.alloc(value.Cons, 0);
        c.* = .{ .h = .{ .tag = .cons }, .first = args[0], .more = s, .meta = .nil };
        return Value.fromObj(c);
    }
    const more = try seq.seq(s);
    const c = try heap.alloc(value.Cons, 0);
    c.* = .{ .h = .{ .tag = .cons }, .first = args[0], .more = more, .meta = .nil };
    return Value.fromObj(c);
}
fn listF(args: []Value) E!Value {
    return coll.listFrom(args);
}
fn listStar(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "list*");
    var r = try seq.seq(args[args.len - 1]);
    var i = args.len - 1;
    while (i > 0) {
        i -= 1;
        r = try coll.cons(args[i], r);
    }
    return r;
}
fn vectorF(args: []Value) E!Value {
    return coll.vectorFrom(args);
}
fn vecF(args: []Value) E!Value {
    try arity(args, 1, 1, "vec");
    const x = args[0];
    if (x.is(.vector)) return rt.withMeta(x, .nil) catch x;
    if (x == .nil) return coll.empty_vector;
    if (coll.isMap(x)) return coll.vectorFrom(try seq.toSlice(x));
    return coll.vectorFrom(try seq.toSlice(x));
}
fn hashMapF(args: []Value) E!Value {
    if (args.len % 2 != 0) return err.throwf(.IllegalArgumentException, "No value supplied for key: {s}", .{try showValue(args[args.len - 1])});
    return coll.mapFromKvs(args, true);
}
fn arrayMapF(args: []Value) E!Value {
    if (args.len % 2 != 0) return err.throwf(.IllegalArgumentException, "No value supplied for key: {s}", .{try showValue(args[args.len - 1])});
    var m = coll.empty_map;
    var i: usize = 0;
    while (i < args.len) : (i += 2) m = try coll.mapAssoc(m, args[i], args[i + 1]);
    return m;
}
fn hashSetF(args: []Value) E!Value {
    return coll.setFrom(args);
}
fn setF(args: []Value) E!Value {
    try arity(args, 1, 1, "set");
    const x = args[0];
    if (x.is(.hash_set)) return rt.withMeta(x, .nil);
    return coll.setFrom(try seq.toSlice(x));
}
fn sortedMapF(args: []Value) E!Value {
    var m = try coll.sortedMap(.nil);
    var i: usize = 0;
    while (i + 1 < args.len) : (i += 2) m = try coll.mapAssoc(m, args[i], args[i + 1]);
    return m;
}
fn sortedMapByF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "sorted-map-by");
    var m = try coll.sortedMap(args[0]);
    var i: usize = 1;
    while (i + 1 < args.len) : (i += 2) m = try coll.mapAssoc(m, args[i], args[i + 1]);
    return m;
}
fn sortedSetF(args: []Value) E!Value {
    var s = try coll.sortedSet(try coll.sortedMap(.nil), .nil);
    for (args) |x| s = try coll.sortedSetConj(s, x);
    return s;
}
fn sortedSetByF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "sorted-set-by");
    var s = try coll.sortedSet(try coll.sortedMap(args[0]), .nil);
    for (args[1..]) |x| s = try coll.sortedSetConj(s, x);
    return s;
}
fn keysF(args: []Value) E!Value {
    try arity(args, 1, 1, "keys");
    return keysOrVals(args[0], 0);
}
fn valsF(args: []Value) E!Value {
    try arity(args, 1, 1, "vals");
    return keysOrVals(args[0], 1);
}
fn keysOrVals(m: Value, which: usize) E!Value {
    if (m == .nil) return .nil;
    if (m.is(.record)) {
        const items = try seq.toSlice(m);
        if (items.len == 0) return .nil;
        for (items) |*e| e.* = coll.vecNth(e.*, @intCast(which));
        @import("gc.zig").writeBarrier(@intFromPtr(items.ptr));
        return seq.arrSeq(items, .nil);
    }
    if (!coll.isMap(m)) {
        const s = try seq.seq(m);
        if (s == .nil) return .nil;
        const items = try seq.toSlice(s);
        for (items) |*e| e.* = coll.vecNth(e.*, @intCast(which));
        @import("gc.zig").writeBarrier(@intFromPtr(items.ptr));
        return seq.arrSeq(items, .nil);
    }
    const kvs = try coll.mapKvs(m);
    if (kvs.len == 0) return .nil;
    const n = kvs.len / 2;
    const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(n * 8)));
    for (0..n) |i| p[i] = kvs[2 * i + which];
    return seq.arrSeq(p[0..n], .nil);
}
fn keyF(args: []Value) E!Value {
    try arity(args, 1, 1, "key");
    if (!(args[0].is(.map_entry) or args[0].is(.vector))) return err.throwf(.ClassCastException, "{s} cannot be cast to java.util.Map$Entry", .{try className(args[0])});
    return coll.vecNth(args[0], 0);
}
fn valF(args: []Value) E!Value {
    try arity(args, 1, 1, "val");
    if (!(args[0].is(.map_entry) or args[0].is(.vector))) return err.throwf(.ClassCastException, "{s} cannot be cast to java.util.Map$Entry", .{try className(args[0])});
    return coll.vecNth(args[0], 1);
}
fn peekF(args: []Value) E!Value {
    try arity(args, 1, 1, "peek");
    const c = args[0];
    if (c == .nil) return .nil;
    if (c.is(.vector)) {
        const n = coll.vecCount(c);
        return if (n == 0) .nil else coll.vecNth(c, n - 1);
    }
    if (c.is(.list)) return if (c.as(value.List).count == 0) .nil else c.as(value.List).first;
    return seq.first(c);
}
fn popF(args: []Value) E!Value {
    try arity(args, 1, 1, "pop");
    const c = args[0];
    if (c == .nil) return .nil;
    if (c.is(.vector)) {
        if (coll.vecCount(c) == 0) return err.throwf(.IllegalStateException, "Can't pop empty vector", .{});
        return coll.vecPop(c);
    }
    if (c.is(.list)) {
        if (c.as(value.List).count == 0) return err.throwf(.IllegalStateException, "Can't pop empty list", .{});
        return seq.rest(c);
    }
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentStack", .{try className(c)});
}
pub fn emptyOf(c: Value) E!Value {
    if (!c.isObj()) return .nil;
    const m = try rt.meta(c);
    const r: Value = switch (c.obj().tag) {
        .vector, .map_entry => coll.empty_vector,
        .array_map, .shape_map => coll.empty_map,
        .hash_map => coll.empty_hash_map,
        .sorted_map => try coll.sortedMap(c.as(value.SortedMap).cmp),
        .hash_set => coll.empty_set,
        .sorted_set => try coll.sortedSet(try coll.sortedMap(c.as(value.SortedSet).map.as(value.SortedMap).cmp), .nil),
        .list, .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq => coll.empty_list,
        .record => return err.throwf(.UnsupportedOperationException, "Can't create empty: {s}", .{try className(c)}),
        else => return .nil,
    };
    if (m != .nil and !c.is(.map_entry)) return rt.withMeta(r, m);
    return r;
}
fn emptyF(args: []Value) E!Value {
    try arity(args, 1, 1, "empty");
    return emptyOf(args[0]);
}
fn emptyP(args: []Value) E!Value {
    try arity(args, 1, 1, "empty?");
    const c = args[0];
    if (c == .nil) return .true;
    if (c.is(.transient)) return Value.bool_(transientCount(c) == 0);
    if (c.isObj()) switch (c.obj().tag) {
        .vector, .map_entry, .array_map, .shape_map, .hash_map, .sorted_map, .hash_set, .sorted_set, .string, .list, .array => return Value.bool_((try count(c)) == 0),
        else => {},
    };
    return Value.bool_((try seq.seq(c)) == .nil);
}
fn subvecF(args: []Value) E!Value {
    try arity(args, 2, 3, "subvec");
    const v = args[0];
    const n: i64 = coll.vecCount(v);
    const start = try num.toLong(args[1]);
    const end = if (args.len == 3) try num.toLong(args[2]) else n;
    if (start < 0 or end > n or start > end) return err.throwf(.IndexOutOfBoundsException, "", .{});
    const items = try seq.toSlice(v);
    return coll.vectorFrom(items[@intCast(start)..@intCast(end)]);
}
fn rseqF(args: []Value) E!Value {
    try arity(args, 1, 1, "rseq");
    const c = args[0];
    const items = try seq.toSlice(c);
    if (items.len == 0) return .nil;
    std.mem.reverse(Value, items);
    return seq.arrSeq(items, .nil);
}

// ---------------------------------------------------------------- records

pub fn newRecord(class: Value, args: []Value) E!Value {
    const c = class.as(value.Class);
    const n = coll.vecCount(c.fields);
    if (args.len != n and !(args.len == n + 2)) return err.throwf(.IllegalArgumentException, "No matching ctor found for class {s}", .{c.name.as(value.Str).bytes()});
    const r = try heap.alloc(value.Record, @as(usize, n) * 8);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = n;
    @memcpy(r.fields(), args[0..n]);
    return Value.fromObj(r);
}

fn fieldIndex(r: *value.Record, k: Value) ?usize {
    if (!k.is(.keyword)) return null;
    const ks = k.as(value.Keyword).sym;
    if (ks.ns != .nil) return null;
    const names = r.class.fields;
    const n = coll.vecCount(names);
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        if (std.mem.eql(u8, ns.symName(coll.vecNth(names, i)), ks.name.as(value.Str).bytes())) return i;
    }
    return null;
}

fn recordAssoc(c: Value, k: Value, x: Value) E!Value {
    const r = c.as(value.Record);
    const fi = fieldIndex(r, k);
    const new_ext = if (fi == null) try coll.mapAssoc(if (r.ext == .nil) coll.empty_map else r.ext, k, x) else r.ext;
    const out = try heap.alloc(value.Record, @as(usize, r.len) * 8);
    out.class = r.class;
    out.ext = new_ext;
    out.meta = r.meta;
    out.len = r.len;
    @memcpy(out.fields(), r.fields());
    if (fi) |i| out.fields()[i] = x;
    return Value.fromObj(out);
}

fn recordDissoc(c: Value, k: Value) E!Value {
    const r = c.as(value.Record);
    if (fieldIndex(r, k) != null) {
        // Dissoc of a field turns the record into a plain map.
        var m = coll.empty_map;
        var s = try seq.seq(c);
        while (s != .nil) {
            const e = try seq.first(s);
            if (!try eq.equiv(coll.vecNth(e, 0), k)) m = try coll.mapAssoc(m, coll.vecNth(e, 0), coll.vecNth(e, 1));
            s = try seq.next(s);
        }
        return m;
    }
    if (r.ext == .nil) return c;
    const new_ext = try coll.mapDissoc(r.ext, k);
    const out = try heap.alloc(value.Record, @as(usize, r.len) * 8);
    out.class = r.class;
    out.ext = new_ext;
    out.meta = r.meta;
    out.len = r.len;
    @memcpy(out.fields(), r.fields());
    return Value.fromObj(out);
}

/// (make-record-class* 'ns.Name [fields] record?) -> class
fn makeRecordClass(args: []Value) E!Value {
    try arity(args, 3, 4, "make-record-class*");
    const name = if (args[0].is(.symbol)) ns.symName(args[0]) else str.bytesOf(args[0]);
    const name_v = try str.fromBytes(name);
    const rec = args[2].truthy();
    var ifs = [_]Value{ classes.val(.IRecord), classes.val(.IPersistentMap), classes.val(.Associative), classes.val(.ILookup), classes.val(.IPersistentCollection), classes.val(.Seqable), classes.val(.Counted), classes.val(.IObj), classes.val(.IMeta), classes.val(.Map), classes.val(.IHashEq) };
    var tifs = [_]Value{classes.val(.IType)};
    var ifaces = if (rec) try coll.vectorFrom(&ifs) else try coll.vectorFrom(&tifs);
    // The interfaces the deftype or defrecord form names (IDeref, IAtom...).
    if (args.len == 4 and args[3] != .nil) {
        for (try seq.toSlice(args[3])) |i| ifaces = try coll.vecConj(ifaces, i);
    }
    const c = try heap.alloc(value.Class, 0);
    c.name = name_v;
    c.super = classes.val(.Object);
    c.ifaces = ifaces;
    c.fields = args[1];
    c.methods = .nil;
    c.record = rec;
    c.kind = 1;
    const v = Value.fromObj(c);
    try rt.registerClass(v);
    return v;
}

/// (host-class* "java.io.File" super [iface ...] [field ...] {kw fn}): a
/// Java class written in Clojure (clj/host.clj). The method map may hold
/// :snabb/new, the constructor, which takes the call's arguments and makes
/// the instance with host-new*, and :snabb/statics, a map of member name
/// to value for Class/member.
fn hostClassF(args: []Value) E!Value {
    try arity(args, 5, 5, "host-class*");
    const name_v = try str.fromBytes(str.bytesOf(args[0]));
    const c = try heap.alloc(value.Class, 0);
    c.name = name_v;
    c.super = if (args[1].is(.class)) args[1] else classes.val(.Object);
    c.ifaces = if (args[2] == .nil or coll.vecCount(args[2]) == 0) .nil else args[2];
    c.fields = args[3];
    c.methods = args[4];
    c.record = false;
    c.kind = 1;
    classes.addHost(c) catch return err.throwf(.IllegalStateException, "more than {d} host classes (limits.host_classes_max)", .{limits.host_classes_max});
    return Value.fromObj(c);
}

/// (host-new* class field ...): an instance with its fields, no constructor.
fn hostNewF(args: []Value) E!Value {
    if (args.len < 1 or !args[0].is(.class)) return err.throwf(.IllegalArgumentException, "host-new* needs a class", .{});
    return newRecord(args[0], args[1..]);
}

/// A host class's :snabb/... entry (new, statics), or null. A built-in
/// class (kind 0) has one once host-statics!* gives it statics.
pub fn hostEntry(c: *value.Class, key: []const u8) E!?Value {
    if (c.kind > 1 or c.methods == .nil) return null;
    const k = try ns.keyword(try str.fromBytes("snabb"), try str.fromBytes(key));
    const f = try coll.mapGet(c.methods, k, .unbound);
    return if (f == .unbound) null else f;
}

/// (host-statics!* class {name value}): add statics to a host class after
/// it exists, for statics that are its own instances (enum constants).
fn hostStaticsF(args: []Value) E!Value {
    try arity(args, 2, 2, "host-statics!*");
    if (!args[0].is(.class)) return err.throwf(.IllegalArgumentException, "host-statics!* needs a class", .{});
    const c = args[0].as(value.Class);
    const k = try ns.keyword(try str.fromBytes("snabb"), try str.fromBytes("statics"));
    const m = if (c.methods == .nil) coll.empty_map else c.methods;
    const old = try coll.mapGet(m, k, .nil);
    var merged = if (old == .nil) coll.empty_map else old;
    var s = try seq.seq(args[1]);
    var guard: u32 = 0;
    while (s != .nil) : (guard += 1) {
        std.debug.assert(guard < 1 << 20);
        const e = try seq.first(s);
        merged = try coll.mapAssoc(merged, try seq.first(e), try seq.first(try seq.rest(e)));
        s = try seq.next(s);
    }
    c.methods = try coll.mapAssoc(m, k, merged);
    @import("gc.zig").writeBarrier(@intFromPtr(c));
    return args[0];
}

/// (host-methods!* class {kw fn}): merge methods into a host class.
fn hostMethodsF(args: []Value) E!Value {
    try arity(args, 2, 2, "host-methods!*");
    if (!args[0].is(.class)) return err.throwf(.IllegalArgumentException, "host-methods!* needs a class", .{});
    const c = args[0].as(value.Class);
    var m = if (c.methods == .nil) coll.empty_map else c.methods;
    var s = try seq.seq(args[1]);
    var guard: u32 = 0;
    while (s != .nil) : (guard += 1) {
        std.debug.assert(guard < 1 << 20);
        const e = try seq.first(s);
        m = try coll.mapAssoc(m, try seq.first(e), try seq.first(try seq.rest(e)));
        s = try seq.next(s);
    }
    c.methods = m;
    eval.host_ic_gen +%= 1;
    @import("gc.zig").writeBarrier(@intFromPtr(c));
    return args[0];
}

/// (set-methods* class {kw fn}): the interface methods of a deftype or defrecord.
fn setMethods(args: []Value) E!Value {
    try arity(args, 2, 2, "set-methods*");
    if (!args[0].is(.class)) return err.throwf(.IllegalArgumentException, "set-methods* needs a class", .{});
    const cls = args[0].as(value.Class);
    cls.methods = args[1];
    eval.host_ic_gen +%= 1;
    @import("gc.zig").writeBarrier(@intFromPtr(cls));
    return args[0];
}

/// (make-reify-class* 'name [iface-class ...]): the class of one reify site.
/// Its instances hold their method map in field 0 (kind 2).
fn makeReifyClass(args: []Value) E!Value {
    try arity(args, 2, 2, "make-reify-class*");
    const name = if (args[0].is(.symbol)) ns.symName(args[0]) else str.bytesOf(args[0]);
    const name_v = try str.fromBytes(name);
    const fields_v = try coll.vectorFrom(&.{try ns.sym("__methods")});
    const c = try heap.alloc(value.Class, 0);
    c.name = name_v;
    c.super = classes.val(.Object);
    c.ifaces = if (args[1] == .nil or coll.vecCount(args[1]) == 0) .nil else args[1];
    c.fields = fields_v;
    c.methods = .nil;
    c.record = false;
    c.kind = 2;
    return Value.fromObj(c);
}

/// (reify* class {kw fn}): a reify instance.
fn reifyInstance(args: []Value) E!Value {
    try arity(args, 2, 2, "reify*");
    const c = args[0].as(value.Class);
    std.debug.assert(c.kind == 2);
    const r = try heap.alloc(value.Record, 8);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = 1;
    r.fields()[0] = args[1];
    return Value.fromObj(r);
}

/// (set-field!* x i v): a deftype's mutable field i set to v, which it returns.
fn setFieldOf(args: []Value) E!Value {
    try arity(args, 3, 3, "set-field!*");
    if (!args[0].is(.record)) return err.throwf(.IllegalArgumentException, "set-field!* of a {s}", .{try showValue(args[0])});
    const r = args[0].as(value.Record);
    const i = num.longOf(args[1]);
    if (i < 0 or i >= r.len) return err.throwf(.IndexOutOfBoundsException, "field {d} of {d}", .{ i, r.len });
    r.fields()[@intCast(i)] = args[2];
    @import("gc.zig").writeBarrier(@intFromPtr(r));
    return args[2];
}

/// (field* x i): field i of a deftype or record instance, bypassing valAt.
fn fieldOf(args: []Value) E!Value {
    try arity(args, 2, 2, "field*");
    if (!args[0].is(.record)) return err.throwf(.IllegalArgumentException, "field* of a {s}", .{try showValue(args[0])});
    const r = args[0].as(value.Record);
    const i = num.longOf(args[1]);
    if (i < 0 or i >= r.len) return err.throwf(.IndexOutOfBoundsException, "field {d} of {d}", .{ i, r.len });
    return r.fields()[@intCast(i)];
}

/// (protocol-hit* proto mk x): the implementation of protocol method mk
/// for x, when x has it as a method or protocol-cached* (core.clj) cached it
/// for x's class under the protocol's current impls; else nil, and the
/// protocol's Clojure path decides. Here, so a protocol call costs one
/// native call when it hits.
/// (multi-hit* state cache dv): the method a multimethod's lookup cached
/// for dispatch value dv, while its state and hierarchy are the values it
/// was cached under; else nil, and the lookup in core.clj decides.
fn multiHit(args: []Value) E!Value {
    try arity(args, 3, 3, "multi-hit*");
    if (!args[0].is(.atom) or !args[1].is(.volatile_)) return .nil;
    const s = args[0].as(value.Atom).val;
    const c = args[1].as(value.Volatile).val;
    if (!c.is(.vector) or coll.vecCount(c) != 3) return .nil;
    if (coll.vecNth(c, 0) != s) return .nil;
    if (multi_kw == .nil) multi_kw = try ns.kw("hierarchy");
    var h = try coll.mapGet(s, multi_kw, .nil);
    if (h.is(.var_)) h = try eval.deref(h.as(value.Var));
    if (h.is(.atom)) h = h.as(value.Atom).val;
    if (coll.vecNth(c, 1) != h) return .nil;
    return coll.mapGet(coll.vecNth(c, 2), args[2], .nil);
}

var multi_kw: Value = .nil;

var proto_kws: [3]Value = .{ .nil, .nil, .nil };

fn protocolHit(args: []Value) E!Value {
    try arity(args, 3, 3, "protocol-hit*");
    const proto = args[0];
    const mk = args[1];
    if (!mk.is(.keyword) or !coll.isMap(proto)) return .nil;
    if (try rt.objMethodKw(args[2], mk)) |f| return f;
    if (proto_kws[0] == .nil) proto_kws = .{ try ns.kw("cache"), try ns.kw("impls"), try ns.kw("inline") };
    const cache = try coll.mapGet(proto, proto_kws[0], .nil);
    if (!cache.is(.volatile_)) return .nil;
    const k = cache.as(value.Volatile).val;
    if (!k.is(.vector) or coll.vecCount(k) != 3) return .nil;
    const impls = try coll.mapGet(proto, proto_kws[1], .nil);
    const inline_ = try coll.mapGet(proto, proto_kws[2], .nil);
    if (!impls.is(.atom) or !inline_.is(.atom)) return .nil;
    if (coll.vecNth(k, 0) != impls.as(value.Atom).val or coll.vecNth(k, 1) != inline_.as(value.Atom).val) return .nil;
    const by_mk = try coll.mapGet(coll.vecNth(k, 2), mk, .nil);
    if (by_mk == .nil) return .nil;
    return coll.mapGet(by_mk, try rt.classOf(args[2]), .nil);
}

/// (method* x :name): the fn of an interface or reify method of x, or nil.
fn methodOf(args: []Value) E!Value {
    try arity(args, 2, 2, "method*");
    if (!args[1].is(.keyword)) return .nil;
    return (try rt.objMethodKw(args[0], args[1])) orelse .nil;
}

fn recordFromMap(args: []Value) E!Value {
    try arity(args, 2, 2, "record-from-map*");
    const c = args[0].as(value.Class);
    const n = coll.vecCount(c.fields);
    const r = try heap.alloc(value.Record, @as(usize, n) * 8);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = n;
    var m = args[1];
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        const k = try ns.keyword(.nil, coll.vecNth(c.fields, i).as(value.Symbol).name);
        r.fields()[i] = try rt.get(m, k, .nil);
        @import("gc.zig").writeBarrier(@intFromPtr(r));
        if (m != .nil) m = try coll.mapDissoc(m, k);
    }
    if (m != .nil and coll.mapCount(m) > 0) {
        r.ext = m;
        @import("gc.zig").writeBarrier(@intFromPtr(r));
    }
    return Value.fromObj(r);
}

/// (all-classes*): the built-in classes, then the host classes, for
/// babashka.classes/all-classes.
fn allClasses(args: []Value) E!Value {
    try arity(args, 0, 0, "all-classes*");
    var out = coll.empty_vector;
    for (classes.table) |c| out = try coll.vecConj(out, Value.fromObj(c));
    for (classes.hosts[0..classes.host_count]) |c| out = try coll.vecConj(out, Value.fromObj(c));
    return out;
}

fn superClasses(args: []Value) E!Value {
    try arity(args, 1, 1, "class-supers*");
    // The class, its superclasses, then interfaces: protocol dispatch order.
    var out = coll.empty_vector;
    var c: Value = args[0];
    var guard: u32 = 0;
    while (c.is(.class)) : (guard += 1) {
        std.debug.assert(guard < 64);
        out = try coll.vecConj(out, c);
        c = c.as(value.Class).super;
    }
    c = args[0];
    guard = 0;
    while (c.is(.class)) : (guard += 1) {
        const k = c.as(value.Class);
        if (k.ifaces.is(.vector)) {
            const n = coll.vecCount(k.ifaces);
            var i: u32 = 0;
            while (i < n) : (i += 1) out = try coll.vecConj(out, coll.vecNth(k.ifaces, i));
        }
        c = k.super;
    }
    return out;
}

// ---------------------------------------------------------------- exceptions

pub fn exInfo(args: []Value) E!Value {
    try arity(args, 2, 3, "ex-info");
    const data = args[1];
    if (!(coll.isMap(data) or data.is(.record) or data == .nil)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IPersistentMap", .{try className(data)});
    return err.make(.ExceptionInfo, args[0], if (data == .nil) coll.empty_map else data, if (args.len == 3) args[2] else .nil);
}
fn exData(args: []Value) E!Value {
    try arity(args, 1, 1, "ex-data");
    if (!args[0].is(.exception)) return .nil;
    return args[0].as(value.Exception).data;
}
fn exMessage(args: []Value) E!Value {
    try arity(args, 1, 1, "ex-message");
    if (!args[0].is(.exception)) return .nil;
    return args[0].as(value.Exception).msg;
}
fn exCause(args: []Value) E!Value {
    try arity(args, 1, 1, "ex-cause");
    if (!args[0].is(.exception)) return .nil;
    return args[0].as(value.Exception).cause;
}

// ---------------------------------------------------------------- transients

pub fn transientCount(t: Value) u64 {
    const x = t.as(value.Transient);
    if (x.kind == 0) return x.len;
    if (x.kind == 1) return coll.mapCount(x.coll);
    return coll.mapCount(eq.setMap(x.coll));
}

pub fn transientGet(t: Value, k: Value, nf: Value) E!Value {
    const x = t.as(value.Transient);
    if (x.kind == 0) {
        if (!num.isLong(k)) return nf;
        const i = num.longOf(k);
        if (i < 0 or i >= x.len) return nf;
        return x.buf.?[@intCast(i)];
    }
    return rt.get(x.coll, k, nf);
}

fn transientF(args: []Value) E!Value {
    try arity(args, 1, 1, "transient");
    const c = args[0];
    if (c.is(.vector)) {
        const items = try seq.toSlice(c);
        const cap: u32 = @intCast(@max(32, items.len * 2));
        const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(@as(usize, cap) * 8)));
        @memcpy(p[0..items.len], items);
        const t = try heap.alloc(value.Transient, 0);
        t.* = .{ .h = .{ .tag = .transient }, .kind = 0, .live = true, .edit = 0, .coll = c, .buf = p, .len = @intCast(items.len), .cap = cap };
        return Value.fromObj(t);
    } else if (coll.isMap(c)) {
        const t = try heap.alloc(value.Transient, 0);
        t.* = .{ .h = .{ .tag = .transient }, .kind = 1, .live = true, .edit = coll.newEdit(), .coll = c, .buf = null, .len = 0, .cap = 0 };
        return Value.fromObj(t);
    } else if (eq.isSet(c)) {
        const t = try heap.alloc(value.Transient, 0);
        t.* = .{ .h = .{ .tag = .transient }, .kind = 2, .live = true, .edit = coll.newEdit(), .coll = c, .buf = null, .len = 0, .cap = 0 };
        return Value.fromObj(t);
    } else return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.IEditableCollection", .{try className(c)});
}

fn liveTransient(v: Value, name: []const u8) E!*value.Transient {
    if (!v.is(.transient)) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.ITransientCollection", .{try className(v)});
    const t = v.as(value.Transient);
    if (!t.live) return err.throwf(.IllegalStateException, "Transient used after persistent! call", .{});
    _ = name;
    return t;
}

fn tvecPush(t: *value.Transient, x: Value) E!void {
    if (t.len == t.cap) {
        const cap = t.cap * 2;
        const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(@as(usize, cap) * 8)));
        @memcpy(p[0..t.len], t.buf.?[0..t.len]);
        t.buf = p;
        t.cap = cap;
    }
    t.buf.?[t.len] = x;
    @import("gc.zig").writeBarrier(@intFromPtr(t.buf.?));
    @import("gc.zig").writeBarrier(@intFromPtr(t));
    t.len += 1;
}

fn conjBang(args: []Value) E!Value {
    if (args.len == 0) return transientF(@constCast(&[_]Value{coll.empty_vector}));
    if (args.len == 1) return args[0];
    const t = try liveTransient(args[0], "conj!");
    for (args[1..]) |x| {
        switch (t.kind) {
            0 => try tvecPush(t, x),
            1 => {
                if (x == .nil) continue;
                if (x.is(.map_entry)) {
                    const e = x.as(value.MapEntry);
                    t.coll = try coll.mapAssocEdit(t.coll, e.key, e.val, t.edit);
                } else if (x.is(.vector) and coll.vecCount(x) == 2) {
                    t.coll = try coll.mapAssocEdit(t.coll, coll.vecNth(x, 0), coll.vecNth(x, 1), t.edit);
                } else if (coll.isMap(x)) {
                    const kvs = try coll.mapKvs(x);
                    var k: usize = 0;
                    while (k < kvs.len) : (k += 2) {
                        t.coll = try coll.mapAssocEdit(t.coll, kvs[k], kvs[k + 1], t.edit);
                        @import("gc.zig").writeBarrier(@intFromPtr(t));
                    }
                } else t.coll = try conj1(t.coll, x);
                @import("gc.zig").writeBarrier(@intFromPtr(t));
            },
            else => {
                if (t.coll.is(.hash_set)) {
                    t.coll = try coll.setConjEdit(t.coll, x, t.edit);
                } else {
                    t.coll = try conj1(t.coll, x);
                }
                @import("gc.zig").writeBarrier(@intFromPtr(t));
            },
        }
    }
    return args[0];
}
fn assocBang(args: []Value) E!Value {
    try arity(args, 3, std.math.maxInt(usize), "assoc!");
    const t = try liveTransient(args[0], "assoc!");
    if (t.kind != 0 and t.kind != 1) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.ITransientAssociative", .{try className(args[0])});
    var i: usize = 1;
    while (i + 1 < args.len) : (i += 2) {
        if (t.kind == 0) {
            const k = try num.toLong(args[i]);
            if (k == t.len) {
                try tvecPush(t, args[i + 1]);
            } else if (k >= 0 and k < t.len) {
                t.buf.?[@intCast(k)] = args[i + 1];
                @import("gc.zig").writeBarrier(@intFromPtr(t.buf.?));
            } else return err.throwf(.IndexOutOfBoundsException, "", .{});
        } else {
            t.coll = try coll.mapAssocEdit(t.coll, args[i], args[i + 1], t.edit);
            @import("gc.zig").writeBarrier(@intFromPtr(t));
        }
    }
    return args[0];
}
fn dissocBang(args: []Value) E!Value {
    const t = try liveTransient(args[0], "dissoc!");
    if (t.kind != 1) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.ITransientMap", .{try className(args[0])});
    for (args[1..]) |k| {
        t.coll = try coll.mapDissocEdit(t.coll, k, t.edit);
        @import("gc.zig").writeBarrier(@intFromPtr(t));
    }
    return args[0];
}
fn disjBang(args: []Value) E!Value {
    const t = try liveTransient(args[0], "disj!");
    if (t.kind != 2) return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.ITransientSet", .{try className(args[0])});
    for (args[1..]) |k| {
        t.coll = if (t.coll.is(.hash_set)) try coll.setDisjEdit(t.coll, k, t.edit) else try coll.sortedSetDisj(t.coll, k);
        @import("gc.zig").writeBarrier(@intFromPtr(t));
    }
    return args[0];
}
fn popBang(args: []Value) E!Value {
    const t = try liveTransient(args[0], "pop!");
    if (t.len == 0) return err.throwf(.IllegalStateException, "Can't pop empty vector", .{});
    t.len -= 1;
    return args[0];
}
fn persistentBang(args: []Value) E!Value {
    try arity(args, 1, 1, "persistent!");
    const t = try liveTransient(args[0], "persistent!");
    t.live = false;
    if (t.kind == 0) return coll.vectorFrom(t.buf.?[0..t.len]);
    coll.sealEdit(t.coll);
    return t.coll;
}

fn stackTraceF(args: []Value) E!Value {
    try arity(args, 1, 1, "stack-trace*");
    if (!args[0].is(.exception)) return coll.empty_vector;
    const t = args[0].as(value.Exception).trace;
    return if (t == .nil) coll.empty_vector else t;
}

pub const entries = [_]Entry{
    .{ .name = "stack-trace*", .f = stackTraceF, .internal = true },
    .{ .name = "+", .f = add },
    .{ .name = "+'", .f = addP },
    .{ .name = "-", .f = sub },
    .{ .name = "-'", .f = subP },
    .{ .name = "*", .f = mul },
    .{ .name = "*'", .f = mulP },
    .{ .name = "/", .f = div },
    .{ .name = "inc", .f = inc },
    .{ .name = "inc'", .f = incP },
    .{ .name = "dec", .f = dec },
    .{ .name = "dec'", .f = decP },
    .{ .name = "unchecked-inc", .f = uncheckedInc },
    .{ .name = "unchecked-dec", .f = uncheckedDec },
    .{ .name = "unchecked-add", .f = uncheckedAdd },
    .{ .name = "unchecked-subtract", .f = uncheckedSub },
    .{ .name = "unchecked-multiply", .f = uncheckedMul },
    .{ .name = "quot", .f = quot },
    .{ .name = "rem", .f = rem },
    .{ .name = "mod", .f = mod },
    .{ .name = "<", .f = lt },
    .{ .name = ">", .f = gt },
    .{ .name = "<=", .f = le },
    .{ .name = ">=", .f = ge },
    .{ .name = "==", .f = numEq },
    .{ .name = "=", .f = equals },
    .{ .name = "not=", .f = notEquals },
    .{ .name = "identical?", .f = identical },
    .{ .name = "compare", .f = compareF },
    .{ .name = "hash", .f = hashF },
    .{ .name = "zero?", .f = zeroP },
    .{ .name = "pos?", .f = posP },
    .{ .name = "neg?", .f = negP },
    .{ .name = "even?", .f = evenP },
    .{ .name = "odd?", .f = oddP },
    .{ .name = "max", .f = maxF },
    .{ .name = "min", .f = minF },
    .{ .name = "abs", .f = absF },
    .{ .name = "math-abs", .f = absF, .internal = true },
    .{ .name = "bit-and", .f = bitAnd },
    .{ .name = "bit-or", .f = bitOr },
    .{ .name = "bit-xor", .f = bitXor },
    .{ .name = "bit-and-not", .f = bitAndNot },
    .{ .name = "bit-not", .f = bitNot },
    .{ .name = "bit-shift-left", .f = shl },
    .{ .name = "bit-shift-right", .f = shr },
    .{ .name = "unsigned-bit-shift-right", .f = ushr },
    .{ .name = "bit-test", .f = bitTest },
    .{ .name = "bit-set", .f = bitSet },
    .{ .name = "bit-clear", .f = bitClear },
    .{ .name = "bit-flip", .f = bitFlip },
    .{ .name = "long", .f = longF },
    .{ .name = "int", .f = intF },
    .{ .name = "short", .f = shortF },
    .{ .name = "byte", .f = byteF },
    .{ .name = "unchecked-byte", .f = uncheckedByteF },
    .{ .name = "unchecked-short", .f = uncheckedShortF },
    .{ .name = "unchecked-int", .f = uncheckedIntF },
    .{ .name = "unchecked-long", .f = longF },
    .{ .name = "double", .f = doubleF },
    .{ .name = "float", .f = doubleF },
    .{ .name = "num", .f = doubleF },
    .{ .name = "bigint", .f = bigintF },
    .{ .name = "biginteger", .f = bigintF },
    .{ .name = "bigdec", .f = bigdecF },
    .{ .name = "char", .f = charF },
    .{ .name = "numerator", .f = numerator },
    .{ .name = "denominator", .f = denominator },
    .{ .name = "rand", .f = randF },
    .{ .name = "rand-int", .f = randInt },
    .{ .name = "nil?", .f = nilP },
    .{ .name = "some?", .f = someP },
    .{ .name = "true?", .f = trueP },
    .{ .name = "false?", .f = falseP },
    .{ .name = "not", .f = notF },
    .{ .name = "string?", .f = stringP },
    .{ .name = "symbol?", .f = symbolP },
    .{ .name = "keyword?", .f = keywordP },
    .{ .name = "char?", .f = charP },
    .{ .name = "boolean?", .f = booleanP },
    .{ .name = "number?", .f = numberP },
    .{ .name = "integer?", .f = integerP },
    .{ .name = "int?", .f = intP },
    .{ .name = "double?", .f = doubleP },
    .{ .name = "float?", .f = doubleP },
    .{ .name = "ratio?", .f = ratioP },
    .{ .name = "decimal?", .f = decimalP },
    .{ .name = "rational?", .f = rationalP },
    .{ .name = "map?", .f = mapP },
    .{ .name = "vector?", .f = vectorP },
    .{ .name = "map-entry?", .f = mapEntryP },
    .{ .name = "map-entry-new*", .f = mapEntryNew, .internal = true },
    .{ .name = "hash-ordered*", .f = hashOrdered, .internal = true },
    .{ .name = "hash-unordered*", .f = hashUnordered, .internal = true },
    .{ .name = "hash-combine*", .f = hashCombine, .internal = true },
    .{ .name = "list?", .f = listP },
    .{ .name = "set?", .f = setP },
    .{ .name = "seq?", .f = seqP },
    .{ .name = "coll?", .f = collP },
    .{ .name = "sequential?", .f = sequentialP },
    .{ .name = "associative?", .f = associativeP },
    .{ .name = "counted?", .f = countedP },
    .{ .name = "reversible?", .f = reversibleP },
    .{ .name = "sorted?", .f = sortedP },
    .{ .name = "sorted-compare*", .f = sortedCompare, .internal = true },
    .{ .name = "fn?", .f = fnP },
    .{ .name = "ifn?", .f = ifnP },
    .{ .name = "var?", .f = varP },
    .{ .name = "class?", .f = classP },
    .{ .name = "record?", .f = recordP },
    .{ .name = "chunked-seq?", .f = chunkedSeqP },
    .{ .name = "reduced?", .f = reducedP },
    .{ .name = "regex?", .f = regexP, .internal = true },
    .{ .name = "seqable?", .f = seqableP },
    .{ .name = "indexed?", .f = indexedP },
    .{ .name = "simple-symbol?", .f = simpleSymbolP },
    .{ .name = "qualified-symbol?", .f = qualifiedSymbolP },
    .{ .name = "simple-keyword?", .f = simpleKeywordP },
    .{ .name = "qualified-keyword?", .f = qualifiedKeywordP },
    .{ .name = "ident?", .f = identP_ },
    .{ .name = "simple-ident?", .f = simpleIdentP },
    .{ .name = "qualified-ident?", .f = qualifiedIdentP },
    .{ .name = "instance?", .f = instanceP },
    .{ .name = "class", .f = classF },
    .{ .name = "type", .f = typeF },
    .{ .name = "count", .f = countF },
    .{ .name = "conj", .f = conjF },
    .{ .name = "assoc", .f = assocF },
    .{ .name = "update-in", .f = updateInF },
    .{ .name = "dissoc", .f = dissocF },
    .{ .name = "disj", .f = disjF },
    .{ .name = "get", .f = getF },
    .{ .name = "contains?", .f = containsF },
    .{ .name = "find", .f = findF },
    .{ .name = "nth", .f = nthF },
    .{ .name = "first", .f = firstF },
    .{ .name = "next", .f = nextF },
    .{ .name = "rest", .f = restF },
    .{ .name = "seq", .f = seqF },
    .{ .name = "second", .f = secondF },
    .{ .name = "cons", .f = consF },
    .{ .name = "list", .f = listF },
    .{ .name = "list*", .f = listStar },
    .{ .name = "vector", .f = vectorF },
    .{ .name = "vec", .f = vecF },
    .{ .name = "hash-map", .f = hashMapF },
    .{ .name = "array-map", .f = arrayMapF },
    .{ .name = "hash-set", .f = hashSetF },
    .{ .name = "set", .f = setF },
    .{ .name = "sorted-map", .f = sortedMapF },
    .{ .name = "sorted-map-by", .f = sortedMapByF },
    .{ .name = "sorted-set", .f = sortedSetF },
    .{ .name = "sorted-set-by", .f = sortedSetByF },
    .{ .name = "keys", .f = keysF },
    .{ .name = "vals", .f = valsF },
    .{ .name = "key", .f = keyF },
    .{ .name = "val", .f = valF },
    .{ .name = "peek", .f = peekF },
    .{ .name = "pop", .f = popF },
    .{ .name = "empty", .f = emptyF },
    .{ .name = "empty?", .f = emptyP },
    .{ .name = "subvec", .f = subvecF },
    .{ .name = "rseq", .f = rseqF },
    .{ .name = "make-record-class*", .f = makeRecordClass, .internal = true },
    .{ .name = "host-class*", .f = hostClassF, .internal = true },
    .{ .name = "host-new*", .f = hostNewF, .internal = true },
    .{ .name = "record-from-map*", .f = recordFromMap, .internal = true },
    .{ .name = "set-methods*", .f = setMethods, .internal = true },
    .{ .name = "host-statics!*", .f = hostStaticsF, .internal = true },
    .{ .name = "host-methods!*", .f = hostMethodsF, .internal = true },
    .{ .name = "make-reify-class*", .f = makeReifyClass, .internal = true },
    .{ .name = "reify*", .f = reifyInstance, .internal = true },
    .{ .name = "method*", .f = methodOf, .internal = true },
    .{ .name = "protocol-hit*", .f = protocolHit, .internal = true },
    .{ .name = "multi-hit*", .f = multiHit, .internal = true },
    .{ .name = "field*", .f = fieldOf, .internal = true },
    .{ .name = "set-field!*", .f = setFieldOf, .internal = true },
    .{ .name = "class-supers*", .f = superClasses, .internal = true },
    .{ .name = "all-classes*", .f = allClasses, .internal = true },
    .{ .name = "ex-info", .f = exInfo },
    .{ .name = "ex-data", .f = exData },
    .{ .name = "ex-message", .f = exMessage },
    .{ .name = "ex-cause", .f = exCause },
    .{ .name = "transient", .f = transientF },
    .{ .name = "conj!", .f = conjBang },
    .{ .name = "assoc!", .f = assocBang },
    .{ .name = "dissoc!", .f = dissocBang },
    .{ .name = "disj!", .f = disjBang },
    .{ .name = "pop!", .f = popBang },
    .{ .name = "persistent!", .f = persistentBang },
};

pub fn newStringBuilder(init_: Value) E!Value {
    return lib_str.newStringBuilder(init_);
}

pub fn stringMethod(target: Value, method: []const u8, args: []Value) E!?Value {
    return lib_str.stringMethod(target, method, args);
}
