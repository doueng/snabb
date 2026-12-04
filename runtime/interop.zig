//! The Java shim: the methods, static members and constructors scripts
//! call (usage/usage.edn lists them). Stage 2 covers the core's needs;
//! stage 3 grows it to the hundred methods the user's code uses.
const std = @import("std");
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
const builtins = @import("builtins.zig");
const Value = value.Value;
const E = err.Error;

fn is(a: []const u8, b: []const u8) bool {
    return std.mem.eql(u8, a, b);
}

fn shortName(name: []const u8) []const u8 {
    const dot = std.mem.lastIndexOfScalar(u8, name, '.') orelse return name;
    return name[dot + 1 ..];
}

pub fn knownClassName(name: []const u8) bool {
    const s = shortName(name);
    const known = [_][]const u8{ "StringBuilder", "Object", "File", "StringWriter", "Date", "UUID", "PersistentQueue" };
    for (known) |k| if (is(s, k)) return true;
    return false;
}

/// Class/member: a constant field or a native fn, or null if unknown.
pub fn staticMember(class_name: []const u8, member: []const u8) E!?Value {
    if (classes.byName(class_name)) |hc| {
        if (try builtins.hostEntry(hc, "statics")) |m| {
            const x = try coll.mapGet(m, try str.fromBytes(member), .unbound);
            if (x != .unbound) return x;
        }
    }
    const c = shortName(class_name);
    if (is(member, "TYPE")) {
        // The primitive classes, which make-array and into-array take.
        const prims = [_][2][]const u8{ .{ "Long", "long" }, .{ "Integer", "int" }, .{ "Double", "double" }, .{ "Float", "float" }, .{ "Byte", "byte" }, .{ "Character", "char" }, .{ "Short", "short" }, .{ "Boolean", "boolean" }, .{ "Void", "void" } };
        for (prims) |p| if (is(c, p[0])) return try str.fromBytes(p[1]);
    }
    if (is(c, "Long")) {
        if (is(member, "MAX_VALUE")) return try num.makeLong(std.math.maxInt(i64));
        if (is(member, "MIN_VALUE")) return try num.makeLong(std.math.minInt(i64));
        if (is(member, "SIZE")) return Value.makeFix(64);
        if (is(member, "BYTES")) return Value.makeFix(8);
        if (is(member, "parseLong") or is(member, "valueOf")) return try builtins.nativeByName("parse-long*");
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "long-{s}", .{member}) catch return null;
        if (try builtins.nativeByNameOpt(n)) |f| return f;
    }
    if (is(c, "Integer")) {
        if (is(member, "MAX_VALUE")) return try num.makeLong(std.math.maxInt(i32));
        if (is(member, "MIN_VALUE")) return try num.makeLong(std.math.minInt(i32));
        if (is(member, "parseInt") or is(member, "valueOf")) return try builtins.nativeByName("parse-long*");
        if (is(member, "SIZE")) return Value.makeFix(32);
        if (is(member, "BYTES")) return Value.makeFix(4);
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "int-{s}", .{member}) catch return null;
        if (try builtins.nativeByNameOpt(n)) |f| return f;
    }
    if (is(c, "Double")) {
        if (is(member, "MAX_VALUE")) return try num.makeDouble(std.math.floatMax(f64));
        if (is(member, "MIN_VALUE")) return try num.makeDouble(std.math.floatTrueMin(f64));
        if (is(member, "POSITIVE_INFINITY")) return try num.makeDouble(std.math.inf(f64));
        if (is(member, "NEGATIVE_INFINITY")) return try num.makeDouble(-std.math.inf(f64));
        if (is(member, "NaN")) return try num.makeDouble(std.math.nan(f64));
        if (is(member, "parseDouble") or is(member, "valueOf")) return try builtins.nativeByName("parse-double*");
        if (is(member, "isNaN")) return try builtins.nativeByName("NaN?");
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "double-{s}", .{member}) catch return null;
        if (try builtins.nativeByNameOpt(n)) |f| return f;
    }
    if (is(c, "Byte") or is(c, "Short")) {
        const byte = is(c, "Byte");
        if (is(member, "MAX_VALUE")) return Value.makeFix(if (byte) std.math.maxInt(i8) else std.math.maxInt(i16));
        if (is(member, "MIN_VALUE")) return Value.makeFix(if (byte) std.math.minInt(i8) else std.math.minInt(i16));
        if (is(member, "SIZE")) return Value.makeFix(if (byte) 8 else 16);
        if (is(member, "BYTES")) return Value.makeFix(if (byte) 1 else 2);
    }
    if (is(c, "Float")) {
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "float-{s}", .{member}) catch return null;
        if (try builtins.nativeByNameOpt(n)) |f| return f;
    }
    if (is(c, "Math") or is(c, "StrictMath")) {
        if (is(member, "PI")) return try num.makeDouble(std.math.pi);
        if (is(member, "E")) return try num.makeDouble(std.math.e);
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "math-{s}", .{member}) catch return null;
        return builtins.nativeByNameOpt(n);
    }
    if (is(c, "System")) {
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "system-{s}", .{member}) catch return null;
        return builtins.nativeByNameOpt(n);
    }
    if (is(c, "Thread") and is(member, "sleep")) return try builtins.nativeByName("system-sleep");
    if (is(c, "String")) {
        if (is(member, "valueOf")) return try builtins.nativeByName("str");
        if (is(member, "join")) return try builtins.nativeByName("string-join*");
        if (is(member, "format")) return try builtins.nativeByName("format");
    }
    if (is(c, "Character")) {
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "char-{s}", .{member}) catch return null;
        return builtins.nativeByNameOpt(n);
    }
    if (is(c, "Boolean")) {
        if (is(member, "TRUE")) return .true;
        if (is(member, "FALSE")) return .false;
        if (is(member, "parseBoolean")) return try builtins.nativeByName("parse-boolean*");
    }
    if (is(c, "Numbers") or is(c, "RT") or is(c, "Util")) {
        var buf: [64]u8 = undefined;
        const n = std.fmt.bufPrint(&buf, "rt-{s}", .{member}) catch return null;
        return builtins.nativeByNameOpt(n);
    }
    if (is(c, "BigInt") and (is(member, "fromBigInteger") or is(member, "valueOf"))) return try builtins.nativeByName("bigint-of*");
    if (is(c, "PersistentQueue") and is(member, "EMPTY")) return coll.empty_list;
    if (is(c, "Var") and is(member, "pushThreadBindings")) return try builtins.nativeByName("push-thread-bindings");
    if (is(c, "Var") and is(member, "popThreadBindings")) return try builtins.nativeByName("pop-thread-bindings");
    if (is(c, "UUID") and is(member, "randomUUID")) return try builtins.nativeByName("random-uuid");
    if (is(c, "UUID") and is(member, "fromString")) return try builtins.nativeByName("uuid-from-string*");
    if (is(c, "MapEntry") and is(member, "create")) return try builtins.nativeByName("map-entry-new*");
    if (is(c, "Pattern")) return @import("regex.zig").staticMember(member);
    if (is(c, "Keyword") and is(member, "intern")) return try builtins.nativeByName("keyword");
    if (is(c, "Symbol") and is(member, "intern")) return try builtins.nativeByName("symbol");
    return null;
}

/// A path from a string or a java.io.File (clj/host.clj).
pub fn pathArg(v: Value) E![]const u8 {
    if (v.is(.string)) return str.bytesOf(v);
    if (try rt.objMethod(v, "getPath")) |f| {
        const p = try rt.callObjMethod(f, v, &.{});
        if (p.is(.string)) return str.bytesOf(p);
    }
    return err.throwf(.IllegalArgumentException, "Cannot open <{s}> as a Reader.", .{try builtins.showValue(v)});
}

/// new String of nothing, a string, a StringBuilder, or a byte or char
/// array (bytes as UTF-8).
pub fn newString(args: []Value) E!Value {
    if (args.len == 0) return str.fromBytes("");
    // (bytes), (bytes cs), (bytes off len), (bytes off len cs) and (chars),
    // (chars off len).
    if (args[0].is(.array) and args.len <= 4) {
        const lib_str = @import("lib_str.zig");
        const lib_arr = @import("lib_arr.zig");
        const a = args[0].as(value.Array);
        const has_range = args.len >= 3;
        const cs: lib_str.Charset = if (args.len == 2 or args.len == 4) try lib_str.charsetOf(args[args.len - 1]) else .utf8;
        var off_u: usize = 0;
        var len_u: usize = a.len;
        if (has_range) {
            const off = try num.toLong(args[1]);
            const len = try num.toLong(args[2]);
            if (off < 0 or len < 0 or off + len > a.len)
                return err.throwf(.IndexOutOfBoundsException, "offset {d}, count {d}, length {d}", .{ off, len, a.len });
            off_u = @intCast(off);
            len_u = @intCast(len);
        }
        if (a.kind == 3) {
            if (args.len == 2 or args.len == 4) return err.throwf(.IllegalArgumentException, "No matching ctor found for class java.lang.String", .{});
            const chars = a.chars()[off_u .. off_u + len_u];
            var b = str.Builder{};
            // A surrogate pair joins into its code point; a lone one stays
            // a WTF-8 surrogate.
            var i: usize = 0;
            while (i < chars.len) : (i += 1) {
                const c: u21 = chars[i];
                if (c >= 0xD800 and c <= 0xDBFF and i + 1 < chars.len) {
                    const lo: u21 = chars[i + 1];
                    if (lo >= 0xDC00 and lo <= 0xDFFF) {
                        try b.char(0x10000 + ((c - 0xD800) << 10) + (lo - 0xDC00));
                        i += 1;
                        continue;
                    }
                }
                try b.char(c);
            }
            return str.fromBytes(b.slice());
        }
        if (a.kind == 2) {
            return lib_str.decode(a.bytes()[off_u .. off_u + len_u], cs);
        }
        var b = str.Builder{};
        for (off_u .. off_u + len_u) |k| try b.append(&.{@as(u8, @bitCast(@as(i8, @truncate(try num.toLong(try lib_arr.getElem(a, k))))))});
        return lib_str.decode(b.slice(), cs);
    }
    if (args.len == 1 and (args[0].is(.string) or (try rt.classOf(args[0])) == classes.val(.StringBuilder)))
        return builtins.callNative("str", &.{args[0]});
    return err.throwf(.IllegalArgumentException, "No matching ctor found for class java.lang.String", .{});
}

pub fn construct(class: Value, args: []Value) E!Value {
    if (class.is(.class)) {
        const c = class.as(value.Class);
        if (try builtins.hostEntry(c, "new")) |f| return eval.call(f, args);
        if (c.record or c.kind == 1) return builtins.newRecord(class, args);
        if (c == classes.get(.Date)) return @import("lib_host.zig").newDate(args);
        if (c == classes.get(.UUID)) return @import("lib_host.zig").newUuid(args);
        const io = @import("lib_io.zig");
        if (c == classes.get(.StringReader) and args.len == 1 and args[0].is(.string)) return io.source(.StringReader, args[0]);
        if (c == classes.get(.FileReader) and args.len >= 1) {
            const p = try pathArg(args[0]);
            const text = rt.readFile(p) orelse return err.throwf(.FileNotFoundException, "{s} (No such file or directory)", .{p});
            return io.source(.FileReader, if (std.unicode.utf8ValidateSlice(text)) try str.fromBytes(text) else try @import("lib_str.zig").decode(text, .utf8));
        }
        inline for (.{ classes.Id.BufferedReader, classes.Id.PushbackReader, classes.Id.LineNumberingPushbackReader, classes.Id.InputStreamReader, classes.Id.LineNumberReader }) |id| {
            if (c == classes.get(id) and args.len >= 1) return io.wrap(id, args[0]);
        }
        if (classes.isa(c, classes.get(.Throwable))) {
            const msg: Value = if (args.len > 0 and args[0].is(.string)) args[0] else if (args.len > 0 and args[0].is(.exception)) try exceptionToString(args[0]) else .nil;
            var cause: Value = .nil;
            if (args.len > 1 and args[1].is(.exception)) cause = args[1];
            if (args.len == 1 and args[0].is(.exception)) cause = args[0];
            if (c == classes.get(.ExceptionInfo)) {
                if (args.len < 2) return err.throwf(.IllegalArgumentException, "No matching ctor found for class clojure.lang.ExceptionInfo", .{});
                return builtins.exInfo(args);
            }
            const trace = eval.captureTrace() catch .nil;
            const e = try heap.alloc(value.Exception, 0);
            e.class = c;
            e.msg = msg;
            e.data = .nil;
            e.cause = cause;
            e.trace = trace;
            return Value.fromObj(e);
        }
        if (c == classes.get(.String)) return newString(args);
        if (c == classes.get(.BigInteger) and args.len >= 1 and args.len <= 2 and args[0].is(.string)) {
            // BigInteger(String[, radix]), as a BigInt; within 127 bits.
            const s = str.bytesOf(args[0]);
            const radix: u8 = if (args.len == 2) @intCast(std.math.clamp(try num.toLong(args[1]), 2, 36)) else 10;
            const i = std.fmt.parseInt(i128, s, radix) catch return err.throwf(.NumberFormatException, "For input string: \"{s}\"", .{s});
            return num.makeBig(i);
        }
        if (c == classes.get(.BigInteger) and args.len == 2 and num.isLong(args[0]) and !args[1].is(.string)) {
            // BigInteger(signum, byte[]): fastbb.jdk/big-integer-of-bytes, a
            // BigInt or, past 127 bits, a wide one (clj/jdk.clj).
            const n = ns.findNs(try ns.intern(null, "fastbb.jdk")).?;
            const v = ns.lookup(n, try ns.intern(null, "big-integer-of-bytes")).?;
            return eval.call(try eval.deref(v.as(value.Var)), args);
        }
        if (c == classes.get(.BigDecimal) and args.len == 1 and (args[0].is(.string) or num.isNumber(args[0]))) {
            return builtins.callNative("bigdec", args);
        }
        if (c == classes.get(.MapEntry)) {
            if (args.len != 2) return err.throwf(.IllegalArgumentException, "No matching ctor found for class clojure.lang.MapEntry", .{});
            return builtins.callNative("map-entry-new*", args);
        }
        if (c == classes.get(.StringWriter)) return builtins.newStringBuilder(.nil);
        if (c == classes.get(.StringBuilder)) return builtins.newStringBuilder(if (args.len > 0 and args[0].is(.string)) args[0] else .nil);
        if (c == classes.get(.Object)) {
            const a = try heap.alloc(value.Atom, 0);
            a.* = .{ .h = .{ .tag = .atom }, .val = .nil, .meta = .nil, .validator = .nil, .watches = .nil };
            a.h.aux = 1;
            return Value.fromObj(a);
        }
        var b = str.Builder{};
        try printer.prStr(&b, class, false);
        return err.throwf(.IllegalArgumentException, "No matching ctor found for class {s}", .{b.slice()});
    }
    const name = shortName(class.as(value.Str).bytes());
    if (is(name, "StringBuilder")) return builtins.newStringBuilder(if (args.len > 0 and args[0].is(.string)) args[0] else .nil);
    if (is(name, "Object")) return construct(classes.val(.Object), args);
    if (is(name, "StringWriter") and args.len == 0) return builtins.newStringBuilder(.nil);
    return err.throwf(.IllegalArgumentException, "No matching ctor found for class {s}", .{name});
}

fn exceptionToString(e: Value) E!Value {
    var b = str.Builder{};
    const ex = e.as(value.Exception);
    try b.append(ex.class.name.as(value.Str).bytes());
    if (ex.msg != .nil) {
        try b.append(": ");
        try b.append(ex.msg.as(value.Str).bytes());
    }
    return b.toValue();
}

fn noMethod(target: Value, method: []const u8) E {
    var b = str.Builder{};
    printer.className(&b, target) catch {};
    return err.throwf(.IllegalArgumentException, "No matching method {s} found taking {d} args for class {s}", .{ method, 0, b.slice() });
}

fn isSequential(v: Value) bool {
    return v.is(.vector) or v.is(.list) or v.is(.cons) or v.is(.lazy_seq) or v.is(.chunked_cons) or v.is(.arr_seq) or v.is(.vec_seq) or v.is(.range);
}

/// (.method target args): dispatch on the target's type, then the name.
pub fn callMethod(target: Value, method: []const u8, args: []Value) E!Value {
    if (target == .nil) return err.throwValue(try err.make(.NullPointerException, .nil, .nil, .nil));
    if (try rt.objMethod(target, method)) |f| return rt.callObjMethod(f, target, args);
    if (try @import("regex.zig").method(target, method, args)) |r| return r;
    if (try @import("lib_io.zig").method(target, method, args)) |r| return r;
    if (@import("lib_host.zig").isHost(target, .Date) and is(method, "getTime")) return @import("lib_host.zig").payload(target);
    // Methods every object has.
    if (is(method, "toString") and args.len == 0) {
        if (target.is(.exception)) return exceptionToString(target);
        return builtins.callNative("str", &.{target});
    }
    if (is(method, "equals") and args.len == 1) return Value.bool_(try eq.equiv(target, args[0]));
    if (is(method, "hashCode") and args.len == 0) return num.makeLong(@as(i32, @bitCast(try eq.hasheq(target))));
    if (is(method, "getClass") and args.len == 0) return rt.classOf(target);
    if (target.is(.class)) {
        const c = target.as(value.Class);
        if (is(method, "getName") or is(method, "getCanonicalName") or is(method, "getTypeName")) return c.name;
        if (is(method, "getSimpleName")) return str.fromBytes(shortName(c.name.as(value.Str).bytes()));
        if (is(method, "isInstance") and args.len == 1) return builtins.callNative("instance?", &.{ target, args[0] });
        if (is(method, "isArray") and args.len == 0) {
            const n = c.name.as(value.Str).bytes();
            return Value.bool_(n.len > 0 and n[0] == '[');
        }
        // An array class's element type: the primitive's name, as Byte/TYPE
        // is here, or the element class; nil for a class that is no array.
        if (is(method, "getComponentType") and args.len == 0) {
            const n = c.name.as(value.Str).bytes();
            if (n.len < 2 or n[0] != '[') return .nil;
            const prims = [_][2][]const u8{ .{ "J", "long" }, .{ "I", "int" }, .{ "D", "double" }, .{ "F", "float" }, .{ "B", "byte" }, .{ "C", "char" }, .{ "S", "short" }, .{ "Z", "boolean" } };
            for (prims) |p| if (is(n[1..], p[0])) return try str.fromBytes(p[1]);
            if (n[1] == 'L' and n[n.len - 1] == ';') return if (classes.byName(n[2 .. n.len - 1])) |e| Value.fromObj(e) else .nil;
            return if (classes.byName(n[1..])) |e| Value.fromObj(e) else .nil;
        }
        if (is(method, "isInterface") and args.len == 0) return Value.bool_(c.super == .nil and c != classes.get(.Object));
        if (is(method, "getSuperclass") and args.len == 0) return c.super;
        if (is(method, "getInterfaces") and args.len == 0) return if (c.ifaces == .nil) coll.empty_vector else c.ifaces;
        if (is(method, "isAssignableFrom") and args.len == 1 and args[0].is(.class)) return Value.bool_(classes.isa(args[0].as(value.Class), c));
    }
    if (target.is(.exception)) {
        const e = target.as(value.Exception);
        if (is(method, "getMessage") or is(method, "getLocalizedMessage")) return e.msg;
        if (is(method, "getCause")) return e.cause;
        // FileSystemException(file): the message is the file.
        if (is(method, "getFile") and classes.isa(e.class, classes.get(.FileSystemException))) return e.msg;
        if (is(method, "getData")) return e.data;
        if (is(method, "getStackTrace")) {
            if (e.trace != .nil and e.trace.is(.vector)) {
                const n = coll.vecCount(e.trace);
                const arr = try @import("lib_arr.zig").alloc(.object, n);
                const items = arr.items();
                for (0..n) |i| items[i] = coll.vecNth(e.trace, @intCast(i));
                return Value.fromObj(arr);
            }
            return Value.fromObj(try @import("lib_arr.zig").alloc(.object, 0));
        }
        if (is(method, "printStackTrace")) return .nil;
    }
    if (target.is(.shape_map)) {
        // StackTraceElement methods on captured trace frame maps {:ns :name :file :line :col}.
        if (is(method, "getClassName") and args.len == 0) {
            if (try coll.mapFind(target, try ns.kw("ns"))) |v| return v.*;
        }
        if (is(method, "getMethodName") and args.len == 0) {
            if (try coll.mapFind(target, try ns.kw("name"))) |v| return v.*;
        }
        if (is(method, "getFileName") and args.len == 0) {
            if (try coll.mapFind(target, try ns.kw("file"))) |v| return v.*;
        }
        if (is(method, "getLineNumber") and args.len == 0) {
            if (try coll.mapFind(target, try ns.kw("line"))) |v| return v.*;
        }
    }
    if (target.is(.string) or target.is(.string_builder)) {
        if (try builtins.stringMethod(target, method, args)) |r| return r;
    }
    if (num.isNumber(target)) {
        if (is(method, "longValue") or is(method, "intValue")) return num.makeLong(try num.toLong(target));
        if (is(method, "doubleValue") or is(method, "floatValue")) return num.makeDouble(try num.toDouble(target));
        if (is(method, "compareTo") and args.len == 1) return num.makeLong(try num.compare(target, args[0]));
        if (target.is(.double) and args.len == 0) {
            const d = target.as(value.Double).v;
            if (is(method, "isNaN")) return Value.bool_(std.math.isNan(d));
            if (is(method, "isInfinite")) return Value.bool_(std.math.isInf(d));
            if (is(method, "isFinite")) return Value.bool_(std.math.isFinite(d));
        }
        if (is(method, "shortValue")) return num.makeLong(@as(i16, @truncate(try num.toLong(target))));
        if (is(method, "byteValue")) return num.makeLong(@as(i8, @truncate(try num.toLong(target))));
        // BigInteger's, on fbb's BigInt that stands for it
        if (target.is(.bigint) and args.len == 0) if (num.integerOf(target)) |i| {
            if (is(method, "bitLength")) return num.makeLong(128 - @as(i64, @clz(if (i < 0) ~i else i)));
            if (is(method, "negate")) return num.makeBig(-i);
            if (is(method, "signum")) return num.makeLong(@intCast(std.math.sign(i)));
        };
        if (is(method, "testBit") and args.len == 1) {
            if (target.is(.bigint)) if (num.integerOf(target)) |i| {
                const b = try num.toLong(args[0]);
                if (b < 0) return err.throwf(.ArithmeticException, "Negative bit address", .{});
                return Value.bool_(if (b >= 127) i < 0 else ((i >> @intCast(b)) & 1) == 1);
            };
        }
    }
    if (is(method, "deref") and args.len == 0) return builtins.callNative("deref", &.{target});
    if (is(method, "invoke")) return eval.call(target, args);
    if (is(method, "applyTo") and args.len == 1) return eval.apply(target, &.{}, args[0]);
    if (is(method, "get") and args.len == 1) return rt.get(target, args[0], .nil);
    if (is(method, "nth") and args.len >= 1) return builtins.callNative("nth", if (args.len == 1) &.{ target, args[0] } else &.{ target, args[0], args[1] });
    if ((is(method, "count") or is(method, "size") or is(method, "length")) and args.len == 0) return builtins.callNative("count", &.{target});
    if (is(method, "containsKey") and args.len == 1) return builtins.callNative("contains?", &.{ target, args[0] });
    if (isSequential(target) and args.len == 1 and (is(method, "contains") or is(method, "indexOf") or is(method, "lastIndexOf"))) {
        // java.util.List: by value, not by index as contains? is.
        var s = try seq.seq(target);
        var i: i64 = 0;
        var found: i64 = -1;
        while (s != .nil) : (i += 1) {
            std.debug.assert(i < 1 << 40);
            if (try eq.equiv(try seq.first(s), args[0])) {
                found = i;
                if (!is(method, "lastIndexOf")) break;
            }
            s = try seq.next(s);
        }
        if (is(method, "contains")) return Value.bool_(found >= 0);
        return num.makeLong(found);
    }
    if (is(method, "contains") and args.len == 1) return builtins.callNative("contains?", &.{ target, args[0] });
    if (is(method, "isEmpty") and args.len == 0) return builtins.callNative("empty?", &.{target});
    if (is(method, "seq") and args.len == 0) return seq.seq(target);
    if (is(method, "first") and args.len == 0) return seq.first(target);
    if (is(method, "next") and args.len == 0) return seq.next(target);
    if (is(method, "more") and args.len == 0) return seq.rest(target);
    if (is(method, "cons") and args.len == 1) return builtins.callNative("cons", &.{ args[0], target });
    if (is(method, "meta") and args.len == 0) return rt.meta(target);
    if (is(method, "withMeta") and args.len == 1) return rt.withMeta(target, args[0]);
    if (is(method, "getName") and target.is(.namespace)) return Value.fromObj(target.as(value.Namespace).name);
    if (is(method, "getName") and (target.is(.symbol) or target.is(.keyword))) return builtins.callNative("name", &.{target});
    if (is(method, "getNamespace") and (target.is(.symbol) or target.is(.keyword))) return builtins.callNative("namespace", &.{target});
    if (is(method, "sym") and target.is(.keyword)) return Value.fromObj(target.as(value.Keyword).sym);
    if (is(method, "reset") and args.len == 1) return builtins.callNative("reset!", &.{ target, args[0] });
    if (is(method, "bindRoot") and args.len == 1 and target.is(.var_)) {
        eval.varChanged(target.as(value.Var));
        target.as(value.Var).root = args[0];
        @import("gc.zig").writeBarrier(@intFromPtr(target.as(value.Var)));
        return .nil;
    }
    if (is(method, "isMacro") and target.is(.var_)) return Value.bool_(target.as(value.Var).macro);
    if (is(method, "setMacro") and target.is(.var_)) {
        target.as(value.Var).macro = true;
        return .nil;
    }
    if (is(method, "isBound") and target.is(.var_)) return Value.bool_(target.as(value.Var).root != .unbound);
    if (is(method, "hasRoot") and target.is(.var_)) return Value.bool_(target.as(value.Var).root != .unbound);
    if (is(method, "getRawRoot") and target.is(.var_)) return target.as(value.Var).root;
    if (is(method, "isDynamic") and target.is(.var_)) return Value.bool_(target.as(value.Var).dynamic);
    if (is(method, "setDynamic") and target.is(.var_)) {
        eval.varChanged(target.as(value.Var));
        target.as(value.Var).dynamic = true;
        return target;
    }
    if (target.is(.record) and target.as(value.Record).class.kind == 2 and std.mem.indexOf(u8, target.as(value.Record).class.name.as(value.Str).bytes(), ".proxy$") != null) {
        return err.throwf(.UnsupportedOperationException, "Method not implemented: {s}", .{method});
    }
    if (target.is(.record) and args.len == 0) {
        // A record field by name: (.field rec) or (.-field rec), read in
        // place, since a deftype's valAt may answer differently.
        const r = target.as(value.Record);
        const fname = if (method.len > 1 and method[0] == '-') method[1..] else method;
        if (r.class.fields.is(.vector)) {
            const n = coll.vecCount(r.class.fields);
            var i: u32 = 0;
            while (i < n and i < r.len) : (i += 1) {
                if (std.mem.eql(u8, ns.symName(coll.vecNth(r.class.fields, i)), fname)) return r.fields()[i];
            }
        }
        const k = try ns.keyword(.nil, try str.fromBytes(method));
        return rt.get(target, k, .nil);
    }
    if (try builtinMethod(target, method)) |f| {
        var tmp: [16]Value = undefined;
        if (args.len + 1 > tmp.len) return noMethod(target, method);
        tmp[0] = target;
        @memcpy(tmp[1 .. args.len + 1], args);
        return eval.call(f, tmp[0 .. args.len + 1]);
    }
    return noMethod(target, method);
}

/// Methods of built-in classes written in Clojure (clj/jdk.clj):
/// {class {"name" (fn [this & args])}}, set by builtin-methods!*.
pub var builtin_methods: Value = .nil;

fn builtinMethod(target: Value, method: []const u8) E!?Value {
    if (builtin_methods == .nil) return null;
    const c = try rt.classOf(target);
    if (!c.is(.class)) return null;
    const name = try str.fromBytes(method);
    var s = try seq.seq(builtin_methods);
    while (s != .nil) : (s = try seq.next(s)) {
        const e = try seq.first(s);
        const k = coll.vecNth(e, 0);
        if (k.is(.class) and classes.isa(c.as(value.Class), k.as(value.Class))) {
            const f = try coll.mapGet(coll.vecNth(e, 1), name, .unbound);
            if (f != .unbound) return f;
        }
    }
    return null;
}

fn builtinMethodsSet(args: []Value) E!Value {
    try builtins.arity(args, 1, 1, "builtin-methods!*");
    builtin_methods = args[0];
    return .nil;
}

pub const entries = [_]builtins.Entry{
    .{ .name = "builtin-methods!*", .f = builtinMethodsSet, .internal = true },
};
