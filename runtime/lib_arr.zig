//! Java arrays: make-array, the typed constructors, aget and aset, and the
//! class names Java prints for them. An array is a fixed run of values
//! with an element kind; aset coerces to the kind as Java would.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const printer = @import("printer.zig");
const limits = @import("limits.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const Array = value.Array;
const E = err.Error;

pub const Kind = enum(u8) { object = 0, long = 1, byte = 2, char = 3, double = 4, int = 5, boolean = 6, short = 7, float = 8, string = 9 };

/// The JVM class name of an array of kind.
pub fn className(kind: u8) []const u8 {
    return switch (@as(Kind, @enumFromInt(kind))) {
        .object => "[Ljava.lang.Object;",
        .long => "[J",
        .byte => "[B",
        .char => "[C",
        .double => "[D",
        .int => "[I",
        .boolean => "[Z",
        .short => "[S",
        .float => "[F",
        .string => "[Ljava.lang.String;",
    };
}

fn arity(args: []Value, min: usize, max: usize, name: []const u8) E!void {
    if (args.len < min or args.len > max) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.core/{s}", .{ args.len, name });
}

pub fn alloc(kind: Kind, n: usize) E!*Array {
    if (n > limits.array_len_max) return err.throwf(.OutOfMemoryError, "array of {d} elements is over limits.array_len_max", .{n});
    const k = @intFromEnum(kind);
    const a = try heap.alloc(Array, n * Array.elemSize(k));
    a.kind = k;
    a.len = @intCast(n);
    if (kind == .object or kind == .string) {
        for (a.items()) |*x| x.* = .nil;
    }
    return a;
}

pub fn getElem(a: *Array, i: usize) E!Value {
    return switch (@as(Kind, @enumFromInt(a.kind))) {
        .object, .string => a.items()[i],
        .long => num.makeLong(a.longs()[i]),
        .int => num.makeLong(a.ints()[i]),
        .short => num.makeShort(a.shorts()[i]),
        .byte => num.makeByte(a.i8s()[i]),
        .char => Value.makeChar(a.chars()[i]),
        .double => num.makeDouble(a.doubles()[i]),
        .float => num.makeDouble(@floatCast(a.floats()[i])),
        .boolean => Value.bool_(a.bools()[i] != 0),
    };
}

pub fn setElem(a: *Array, i: usize, x: Value) E!Value {
    const kind: Kind = @enumFromInt(a.kind);
    return switch (kind) {
        .object => blk: {
            a.items()[i] = x;
            @import("gc.zig").writeBarrier(@intFromPtr(a));
            break :blk x;
        },
        .string => blk: {
            if (x != .nil and !x.is(.string)) return err.throwf(.ArrayStoreException, "{s}", .{try typeName(x)});
            a.items()[i] = x;
            @import("gc.zig").writeBarrier(@intFromPtr(a));
            break :blk x;
        },
        .long, .int, .short, .byte => blk: {
            const v: i64 = if (x.isChar()) x.char() else if (num.isNumber(x)) try num.toLong(x) else return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Number", .{try typeName(x)});
            break :blk switch (kind) {
                .long => b: {
                    a.longs()[i] = v;
                    break :b try num.makeLong(v);
                },
                .int => b: {
                    const iv: i32 = @truncate(v);
                    a.ints()[i] = iv;
                    break :b try num.makeLong(iv);
                },
                .short => b: {
                    const sv: i16 = @truncate(v);
                    a.shorts()[i] = sv;
                    break :b try num.makeShort(sv);
                },
                .byte => b: {
                    const bv: i8 = @truncate(v);
                    a.i8s()[i] = bv;
                    break :b try num.makeByte(bv);
                },
                else => unreachable,
            };
        },
        .double, .float => blk: {
            if (!num.isNumber(x)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Number", .{try typeName(x)});
            const d = try num.toDouble(x);
            if (kind == .float) {
                const fv: f32 = @floatCast(d);
                a.floats()[i] = fv;
                break :blk try num.makeDouble(@floatCast(fv));
            }
            a.doubles()[i] = d;
            break :blk try num.makeDouble(d);
        },
        .char => blk: {
            const c: u16 = if (x.isChar()) @truncate(x.char()) else if (num.isLong(x)) @truncate(@as(u64, @bitCast(num.longOf(x)))) else return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Character", .{try typeName(x)});
            a.chars()[i] = c;
            break :blk Value.makeChar(c);
        },
        .boolean => blk: {
            if (x != .true and x != .false) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Boolean", .{try typeName(x)});
            a.bools()[i] = if (x == .true) 1 else 0;
            break :blk x;
        },
    };
}

/// Fill all elements of a with a single coerced value x.
fn fillElem(a: *Array, x: Value) E!void {
    if (a.len == 0) return;
    _ = try setElem(a, 0, x);
    switch (@as(Kind, @enumFromInt(a.kind))) {
        .object, .string => @memset(a.items()[1..], a.items()[0]),
        .long => @memset(a.longs()[1..], a.longs()[0]),
        .int => @memset(a.ints()[1..], a.ints()[0]),
        .short => @memset(a.shorts()[1..], a.shorts()[0]),
        .byte => @memset(a.i8s()[1..], a.i8s()[0]),
        .char => @memset(a.chars()[1..], a.chars()[0]),
        .double => @memset(a.doubles()[1..], a.doubles()[0]),
        .float => @memset(a.floats()[1..], a.floats()[0]),
        .boolean => @memset(a.bools()[1..], a.bools()[0]),
    }
}

/// x as an element of an array of kind, as Java's store would take it.
fn coerce(kind: Kind, x: Value) E!Value {
    switch (kind) {
        .object => return x,
        .string => {
            if (x != .nil and !x.is(.string)) return err.throwf(.ArrayStoreException, "{s}", .{try typeName(x)});
            return x;
        },
        .long, .int, .short, .byte => {
            if (x.isChar()) return coerce(kind, Value.makeFix(x.char()));
            if (!num.isNumber(x)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Number", .{try typeName(x)});
            const v = try num.toLong(x);
            return switch (kind) {
                .int => num.makeLong(@as(i32, @truncate(v))),
                .short => num.makeShort(@truncate(v)),
                .byte => num.makeByte(@truncate(v)),
                else => num.makeLong(v),
            };
        },
        .double, .float => {
            if (!num.isNumber(x)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Number", .{try typeName(x)});
            const d = try num.toDouble(x);
            return num.makeDouble(if (kind == .float) @as(f64, @as(f32, @floatCast(d))) else d);
        },
        .char => {
            if (x.isChar()) return x;
            if (num.isLong(x)) return Value.makeChar(@intCast(@as(u16, @truncate(@as(u64, @bitCast(num.longOf(x)))))));
            return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Character", .{try typeName(x)});
        },
        .boolean => {
            if (x == .true or x == .false) return x;
            return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.Boolean", .{try typeName(x)});
        },
    }
}

fn typeName(x: Value) E![]const u8 {
    var b = str.Builder{};
    try printer.className(&b, x);
    return b.slice();
}

fn arrayArg(v: Value) E!*Array {
    if (v.is(.array)) return v.as(Array);
    return err.throwf(.IllegalArgumentException, "Argument is not an array: {s}", .{try typeName(v)});
}

fn index(a: *Array, i: Value) E!usize {
    const k = try num.toLong(i);
    if (k < 0 or k >= a.len) return err.throwf(.ArrayIndexOutOfBoundsException, "Index {d} out of bounds for length {d}", .{ k, a.len });
    return @intCast(k);
}

/// An array of kind from a size, a seq, or a size and an init value or seq.
fn typed(kind: Kind, args: []Value, name: []const u8) E!Value {
    try arity(args, 1, 2, name);
    if (args.len == 1 and !num.isNumber(args[0])) {
        const items = try seq.toSlice(args[0]);
        const a = try alloc(kind, items.len);
        for (items, 0..) |x, i| _ = try setElem(a, i, x);
        return Value.fromObj(a);
    }
    const n = try num.toLong(args[0]);
    if (n < 0) return err.throwf(.NegativeArraySizeException, "{d}", .{n});
    const a = try alloc(kind, @intCast(n));
    if (args.len == 2) {
        if (num.isNumber(args[1]) or args[1].isChar() or args[1] == .true or args[1] == .false) {
            try fillElem(a, args[1]);
        } else {
            var s = try seq.seq(args[1]);
            var i: usize = 0;
            while (s != .nil and i < a.len) : (i += 1) {
                _ = try setElem(a, i, try seq.first(s));
                s = try seq.next(s);
            }
        }
    }
    return Value.fromObj(a);
}

fn objectArray(args: []Value) E!Value {
    return typed(.object, args, "object-array");
}
fn longArray(args: []Value) E!Value {
    return typed(.long, args, "long-array");
}
fn intArray(args: []Value) E!Value {
    return typed(.int, args, "int-array");
}
fn doubleArray(args: []Value) E!Value {
    return typed(.double, args, "double-array");
}
fn floatArray(args: []Value) E!Value {
    return typed(.float, args, "float-array");
}
fn byteArray(args: []Value) E!Value {
    return typed(.byte, args, "byte-array");
}
fn charArray(args: []Value) E!Value {
    return typed(.char, args, "char-array");
}
fn shortArray(args: []Value) E!Value {
    return typed(.short, args, "short-array");
}
fn booleanArray(args: []Value) E!Value {
    return typed(.boolean, args, "boolean-array");
}

/// The array kind for a class given to make-array or into-array.
fn kindOfClass(c: Value) Kind {
    const name: []const u8 = if (c.is(.class)) c.as(value.Class).name.as(value.Str).bytes() else if (c.is(.string)) str.bytesOf(c) else return .object;
    const table = [_]struct { n: []const u8, k: Kind }{
        .{ .n = "long", .k = .long },     .{ .n = "int", .k = .int },         .{ .n = "double", .k = .double },
        .{ .n = "float", .k = .float },   .{ .n = "byte", .k = .byte },       .{ .n = "char", .k = .char },
        .{ .n = "short", .k = .short },   .{ .n = "boolean", .k = .boolean }, .{ .n = "java.lang.String", .k = .string },
    };
    for (table) |t| if (std.mem.eql(u8, t.n, name)) return t.k;
    return .object;
}

fn makeArray(args: []Value) E!Value {
    try arity(args, 2, 2 + limits.array_dims_max, "make-array");
    const kind = kindOfClass(args[0]);
    return makeDims(kind, args[1..]);
}

fn makeDims(kind: Kind, dims: []Value) E!Value {
    const n = try num.toLong(dims[0]);
    if (n < 0) return err.throwf(.NegativeArraySizeException, "{d}", .{n});
    if (dims.len == 1) return Value.fromObj(try alloc(kind, @intCast(n)));
    const a = try alloc(.object, @intCast(n));
    for (a.items()) |*x| {
        x.* = try makeDims(kind, dims[1..]);
        @import("gc.zig").writeBarrier(@intFromPtr(a));
    }
    return Value.fromObj(a);
}

fn intoArray(args: []Value) E!Value {
    try arity(args, 1, 2, "into-array");
    const kind: Kind = if (args.len == 2) kindOfClass(args[0]) else .object;
    const items = try seq.toSlice(args[args.len - 1]);
    const a = try alloc(kind, items.len);
    for (items, 0..) |x, i| _ = try setElem(a, i, x);
    return Value.fromObj(a);
}

fn toArray(args: []Value) E!Value {
    try arity(args, 1, 1, "to-array");
    var a = [_]Value{if (args[0] == .nil) coll.empty_vector else args[0]};
    return typed(.object, &a, "to-array");
}

fn toArray2d(args: []Value) E!Value {
    try arity(args, 1, 1, "to-array-2d");
    const rows = try seq.toSlice(args[0]);
    const a = try alloc(.object, rows.len);
    for (rows, 0..) |r, i| {
        var one = [_]Value{r};
        a.items()[i] = try toArray(&one);
        @import("gc.zig").writeBarrier(@intFromPtr(a));
    }
    return Value.fromObj(a);
}

fn aget(args: []Value) E!Value {
    try arity(args, 2, 2 + limits.array_dims_max, "aget");
    var x = args[0];
    for (args[1..]) |i| {
        const a = try arrayArg(x);
        x = try getElem(a, try index(a, i));
    }
    return x;
}

fn asetKind(args: []Value, kind: ?Kind, name: []const u8) E!Value {
    try arity(args, 3, 3 + limits.array_dims_max, name);
    var a = try arrayArg(args[0]);
    for (args[1 .. args.len - 2]) |i| a = try arrayArg(try getElem(a, try index(a, i)));
    const k = try index(a, args[args.len - 2]);
    const ek: Kind = kind orelse @enumFromInt(a.kind);
    const v = args[args.len - 1];
    // aset range-checks as Clojure's RT.aset does; the constructors truncate.
    if (num.isLong(v)) {
        const l = num.longOf(v);
        switch (ek) {
            .byte => if (l < -128 or l > 127) return err.throwf(.IllegalArgumentException, "Value out of range for byte: {d}", .{l}),
            .short => if (l < -32768 or l > 32767) return err.throwf(.IllegalArgumentException, "Value out of range for short: {d}", .{l}),
            .int => if (l < std.math.minInt(i32) or l > std.math.maxInt(i32)) return err.throwf(.ArithmeticException, "integer overflow", .{}),
            else => {},
        }
    }
    const x = try coerce(ek, v);
    return setElem(a, k, x);
}

fn aset(args: []Value) E!Value {
    return asetKind(args, null, "aset");
}
fn asetInt(args: []Value) E!Value {
    return asetKind(args, .int, "aset-int");
}
fn asetLong(args: []Value) E!Value {
    return asetKind(args, .long, "aset-long");
}
fn asetDouble(args: []Value) E!Value {
    return asetKind(args, .double, "aset-double");
}
fn asetFloat(args: []Value) E!Value {
    return asetKind(args, .float, "aset-float");
}
fn asetShort(args: []Value) E!Value {
    return asetKind(args, .short, "aset-short");
}
fn asetByte(args: []Value) E!Value {
    return asetKind(args, .byte, "aset-byte");
}
fn asetChar(args: []Value) E!Value {
    return asetKind(args, .char, "aset-char");
}
fn asetBoolean(args: []Value) E!Value {
    return asetKind(args, .boolean, "aset-boolean");
}

fn alength(args: []Value) E!Value {
    try arity(args, 1, 1, "alength");
    return Value.makeFix((try arrayArg(args[0])).len);
}

fn aclone(args: []Value) E!Value {
    try arity(args, 1, 1, "aclone");
    const a = try arrayArg(args[0]);
    const b = try alloc(@enumFromInt(a.kind), a.len);
    const n = a.byteLen();
    if (n > 0) @memcpy(b.rawBytes()[0..n], a.rawBytes()[0..n]);
    return Value.fromObj(b);
}

/// ints, longs, doubles ...: casts that are the identity here.
fn castArray(args: []Value) E!Value {
    try arity(args, 1, 1, "longs");
    _ = try arrayArg(args[0]);
    return args[0];
}

pub const entries = [_]Entry{
    .{ .name = "object-array", .f = objectArray },
    .{ .name = "long-array", .f = longArray },
    .{ .name = "int-array", .f = intArray },
    .{ .name = "double-array", .f = doubleArray },
    .{ .name = "float-array", .f = floatArray },
    .{ .name = "byte-array", .f = byteArray },
    .{ .name = "char-array", .f = charArray },
    .{ .name = "short-array", .f = shortArray },
    .{ .name = "boolean-array", .f = booleanArray },
    .{ .name = "make-array", .f = makeArray },
    .{ .name = "into-array", .f = intoArray },
    .{ .name = "to-array", .f = toArray },
    .{ .name = "to-array-2d", .f = toArray2d },
    .{ .name = "aget", .f = aget },
    .{ .name = "aset", .f = aset },
    .{ .name = "aset-int", .f = asetInt },
    .{ .name = "aset-long", .f = asetLong },
    .{ .name = "aset-double", .f = asetDouble },
    .{ .name = "aset-float", .f = asetFloat },
    .{ .name = "aset-short", .f = asetShort },
    .{ .name = "aset-byte", .f = asetByte },
    .{ .name = "aset-char", .f = asetChar },
    .{ .name = "aset-boolean", .f = asetBoolean },
    .{ .name = "alength", .f = alength },
    .{ .name = "aclone", .f = aclone },
    .{ .name = "ints", .f = castArray },
    .{ .name = "longs", .f = castArray },
    .{ .name = "doubles", .f = castArray },
    .{ .name = "floats", .f = castArray },
    .{ .name = "bytes", .f = castArray },
    .{ .name = "chars", .f = castArray },
    .{ .name = "shorts", .f = castArray },
    .{ .name = "booleans", .f = castArray },
};
