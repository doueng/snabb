//! Strings and printing: str, subs, format, the print family over *out*,
//! clojure.string, and String and StringBuilder methods. Output to stdout
//! goes through one buffer flushed when full, on flush and at exit
//! (docs/style.md: the printer writes into one buffer and flushes once).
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
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const builtins = @import("builtins.zig");
const Value = value.Value;
const E = err.Error;
const arity = builtins.arity;
const Entry = builtins.Entry;
const B = str.Builder;

// ---------------------------------------------------------------- output

/// bb's *out* over stdout holds 8 KB, written out when full, by flush, by
/// println and prn under *flush-on-newline*, and at exit.
var out_buf: [8192]u8 = undefined;
var out_len: usize = 0;

/// Writes buffered stdout up to its last newline, keeping the rest: what
/// bb would have flushed already, since its println flushes and print does
/// not. Before a child that shares stdout starts (lib_proc.zig).
pub fn flushStdoutLines() void {
    const nl = std.mem.lastIndexOfScalar(u8, out_buf[0..out_len], '\n') orelse return;
    const keep = out_len - (nl + 1);
    var off: usize = 0;
    while (off <= nl) {
        const n = sys.write(1, out_buf[off .. nl + 1]) catch break;
        if (n == 0) break;
        off += n;
    }
    std.mem.copyForwards(u8, out_buf[0..keep], out_buf[nl + 1 .. out_len]);
    out_len = keep;
}

pub fn flushStdout() void {
    var off: usize = 0;
    while (off < out_len) {
        const n = sys.write(1, out_buf[off..out_len]) catch break;
        if (n == 0) break;
        off += n;
    }
    out_len = 0;
}

fn writeFd(fd: i32, b: []const u8) void {
    @import("ns_image.zig").effect();
    if (fd == 1) {
        var rest = b;
        while (rest.len > 0) {
            const n = @min(rest.len, out_buf.len - out_len);
            @memcpy(out_buf[out_len .. out_len + n], rest[0..n]);
            out_len += n;
            rest = rest[n..];
            if (out_len == out_buf.len) flushStdout();
        }
        return;
    }
    flushStdout();
    _ = sys.write(fd, b) catch {};
}

/// A writer value: a StringBuilder whose aux is 1 for stdout, 2 for
/// stderr, 0 for an in-memory writer (with-out-str, StringWriter), and a
/// file's descriptor (3 and up) for a file writer (io/writer), unbuffered;
/// closed_writer once closed.
pub fn makeWriter(fd: u16) E!Value {
    const sb = try heap.alloc(value.StringBuilder, 0);
    sb.buf = null;
    sb.len = 0;
    sb.cap = 0;
    sb.h.aux = fd;
    return Value.fromObj(sb);
}

pub const closed_writer: u16 = 0xffff;

pub fn writeTo(w: Value, b: []const u8) E!void {
    if (w.is(.record)) {
        // A proxy or reify of java.io.Writer (clojure.pprint's writers).
        if (try rt.objMethod(w, "write")) |f| {
            _ = try rt.callObjMethod(f, w, &.{try str.fromBytes(b)});
            return;
        }
    }
    if (!w.is(.string_builder)) return err.throwf(.ClassCastException, "*out* is not a writer", .{});
    const sb = w.as(value.StringBuilder);
    switch (sb.h.aux) {
        0 => try sbAppend(sb, b),
        1 => writeFd(1, b),
        2 => writeFd(2, b),
        closed_writer => return err.throwf(.IOException, "Stream closed", .{}),
        else => |fd| {
            @import("ns_image.zig").effect();
            var off: usize = 0;
            while (off < b.len) {
                const n = sys.write(fd, b[off..]) catch |e| return err.throwf(.IOException, "{s}", .{@errorName(e)});
                if (n == 0) return err.throwf(.IOException, "write returned 0", .{});
                off += n;
            }
        },
    }
}

fn out() E!Value {
    return eval.deref(rt.out_var);
}

fn sbAppend(sb: *value.StringBuilder, b: []const u8) E!void {
    // A fresh builder has no buffer yet: appending nothing leaves it so.
    if (b.len == 0) return;
    if (sb.len >= 3) if (str.joinSurrogates(sb.buf.?[0..sb.len], b)) |pair| {
        sb.len -= 3;
        try sbAppend(sb, &pair);
        return sbAppend(sb, b[3..]);
    };
    if (sb.len + b.len > sb.cap) {
        var cap: usize = @max(64, @as(usize, sb.cap) * 2);
        while (cap < sb.len + b.len) cap *= 2;
        const p = try heap.bytes(cap);
        if (sb.len > 0) @memcpy(p[0..sb.len], sb.buf.?[0..sb.len]);
        sb.buf = p;
        sb.cap = @intCast(cap);
        @import("gc.zig").writeBarrier(@intFromPtr(sb));
    }
    @memcpy(sb.buf.?[sb.len .. sb.len + b.len], b);
    sb.len += @intCast(b.len);
}

pub fn newStringBuilder(init_: Value) E!Value {
    const w = try makeWriter(0);
    if (init_ != .nil) try sbAppend(w.as(value.StringBuilder), str.bytesOf(init_));
    return w;
}

fn sbString(v: Value) []const u8 {
    const sb = v.as(value.StringBuilder);
    return if (sb.buf) |p| p[0..sb.len] else &[_]u8{};
}

// ---------------------------------------------------------------- print family

fn printArgs(b: *B, args: []Value, readably: bool) E!void {
    for (args, 0..) |x, i| {
        if (i > 0) try b.byte(' ');
        try printer.prStr(b, x, readably);
    }
}

fn emit(args: []Value, readably: bool, newline: bool) E!Value {
    var b = B{};
    try printArgs(&b, args, readably);
    if (newline) try b.byte('\n');
    try writeTo(try out(), b.slice());
    return .nil;
}

fn printF(args: []Value) E!Value {
    return emit(args, false, false);
}
/// println and prn flush *out* when *flush-on-newline* is true, as
/// Clojure's prn does; print, pr and newline leave it buffered.
fn printlnF(args: []Value) E!Value {
    _ = try emit(args, false, true);
    return flushOnNewline();
}
fn prF(args: []Value) E!Value {
    return emit(args, true, false);
}
fn prnF(args: []Value) E!Value {
    _ = try emit(args, true, true);
    return flushOnNewline();
}
fn flushOnNewline() E!Value {
    if ((try eval.deref(rt.flush_on_newline_var)).truthy()) return flushF(&.{});
    return .nil;
}
fn newlineF(args: []Value) E!Value {
    try arity(args, 0, 0, "newline");
    try writeTo(try out(), "\n");
    return .nil;
}
fn flushF(args: []Value) E!Value {
    _ = args;
    const w = try out();
    if (w.is(.record)) {
        if (try rt.objMethod(w, "flush")) |f| _ = try rt.callObjMethod(f, w, &.{});
        return .nil;
    }
    if (w.is(.string_builder) and w.obj().aux == 1) flushStdout();
    return .nil;
}
fn toStr(args: []Value, readably: bool, newline: bool) E!Value {
    var b = B{};
    try printArgs(&b, args, readably);
    if (newline) try b.byte('\n');
    return b.toValue();
}
fn prStrF(args: []Value) E!Value {
    return toStr(args, true, false);
}
fn prnStrF(args: []Value) E!Value {
    return toStr(args, true, true);
}
fn printStrF(args: []Value) E!Value {
    return toStr(args, false, false);
}
fn printlnStrF(args: []Value) E!Value {
    return toStr(args, false, true);
}
fn writeOut(args: []Value) E!Value {
    try arity(args, 2, 2, "write*");
    var b = B{};
    try printer.strOf(&b, args[1]);
    try writeTo(args[0], b.slice());
    return .nil;
}
/// (print-default* x w): print-method's default, pr of x onto writer w.
fn printDefault(args: []Value) E!Value {
    try arity(args, 2, 2, "print-default*");
    var b = B{};
    try printer.prMethod(&b, args[0]);
    try writeTo(args[1], b.slice());
    return .nil;
}

/// (set-print-hook* f-or-nil classes): printer.print_hook, asked for every
/// value, or only for records of CLASSES (a vector) when that is not nil.
fn setPrintHook(args: []Value) E!Value {
    try arity(args, 2, 2, "set-print-hook*");
    printer.print_hook = args[0];
    printer.print_hook_classes = args[1];
    return .nil;
}

fn writerString(args: []Value) E!Value {
    try arity(args, 1, 1, "writer-string*");
    return str.fromBytes(sbString(args[0]));
}
fn newWriter(args: []Value) E!Value {
    _ = args;
    return makeWriter(0);
}

// ---------------------------------------------------------------- str and friends

fn strF(args: []Value) E!Value {
    if (args.len == 1 and args[0].is(.string)) return args[0];
    var b = B{};
    for (args) |x| try printer.strOf(&b, x);
    return b.toValue();
}

fn subsF(args: []Value) E!Value {
    try arity(args, 2, 3, "subs");
    if (args[0] == .nil) return err.throwValue(try err.make(.NullPointerException, .nil, .nil, .nil));
    if (!args[0].is(.string)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.String", .{try className(args[0])});
    const s = args[0].as(value.Str);
    const start = try num.toLong(args[1]);
    const end = if (args.len == 3) try num.toLong(args[2]) else s.units;
    if (start < 0 or end > s.units or start > end) return err.throwf(.StringIndexOutOfBoundsException, "Range [{d}, {d}) out of bounds for length {d}", .{ start, end, s.units });
    const a = str.byteOffset(s, @intCast(start));
    const z = str.byteOffset(s, @intCast(end));
    return str.fromBytes(s.bytes()[a..z]);
}

fn className(v: Value) E![]const u8 {
    var b = B{};
    try printer.className(&b, v);
    return b.slice();
}

fn nameF(args: []Value) E!Value {
    try arity(args, 1, 1, "name");
    const x = args[0];
    if (x.is(.string)) return x;
    if (x.is(.symbol)) return x.as(value.Symbol).name;
    if (x.is(.keyword)) return x.as(value.Keyword).sym.name;
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Named", .{try className(x)});
}

fn namespaceF(args: []Value) E!Value {
    try arity(args, 1, 1, "namespace");
    const x = args[0];
    if (x.is(.symbol)) return x.as(value.Symbol).ns;
    if (x.is(.keyword)) return x.as(value.Keyword).sym.ns;
    return err.throwf(.ClassCastException, "{s} cannot be cast to clojure.lang.Named", .{try className(x)});
}

fn keywordF(args: []Value) E!Value {
    try arity(args, 1, 2, "keyword");
    if (args.len == 2) {
        if (args[1] == .nil) return .nil;
        return ns.keyword(args[0], args[1]);
    }
    const x = args[0];
    if (x.is(.keyword)) return x;
    if (x.is(.symbol)) return ns.keywordSym(x.as(value.Symbol));
    if (x.is(.string)) return ns.keywordSym(try ns.internText(str.bytesOf(x)));
    return .nil;
}

fn symbolF(args: []Value) E!Value {
    try arity(args, 1, 2, "symbol");
    if (args.len == 2) {
        if (args[0] != .nil and !args[0].is(.string)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.String", .{try className(args[0])});
        return Value.fromObj(try ns.internV(args[0], args[1]));
    }
    const x = args[0];
    if (x.is(.symbol)) return x;
    if (x.is(.string)) return ns.symbolFromText(str.bytesOf(x));
    if (x.is(.keyword)) return Value.fromObj(x.as(value.Keyword).sym);
    if (x.is(.var_)) {
        const v = x.as(value.Var);
        return Value.fromObj(try ns.intern(ns.nsName(v.ns), ns.symName(Value.fromObj(v.sym))));
    }
    return err.throwf(.IllegalArgumentException, "no conversion to symbol", .{});
}

fn gensymF(args: []Value) E!Value {
    try arity(args, 0, 1, "gensym");
    const reader = @import("reader.zig");
    reader.gensym_counter += 1;
    var buf: [256]u8 = undefined;
    const prefix = if (args.len == 1) str.bytesOf(try strF(args[0..1])) else "G__";
    const s = std.fmt.bufPrint(&buf, "{s}{d}", .{ prefix, reader.gensym_counter }) catch return err.throwf(.IllegalArgumentException, "gensym prefix too long", .{});
    return ns.sym(s);
}

// ---------------------------------------------------------------- format

/// java.util.Formatter for the conversions scripts use: s d f x o c b e n
/// and %%, with an argument index (%2$s, which leaves the ordinary index
/// where it was, as Java's does), flags - 0 + , and width and precision.
pub fn format(b: *B, fmt: []const u8, args: []Value) E!void {
    var i: usize = 0;
    var argi: usize = 0;
    while (i < fmt.len) {
        const c = fmt[i];
        if (c != '%') {
            try b.byte(c);
            i += 1;
            continue;
        }
        i += 1;
        if (i >= fmt.len) return err.throwf(.IllegalArgumentException, "UnknownFormatConversionException: Conversion = '%'", .{});
        var explicit: ?usize = null;
        {
            var j = i;
            var n: usize = 0;
            while (j < fmt.len and std.ascii.isDigit(fmt[j])) : (j += 1) n = n * 10 + (fmt[j] - '0');
            if (j > i and j < fmt.len and fmt[j] == '$' and n > 0) {
                explicit = n - 1;
                i = j + 1;
            }
        }
        var left = false;
        var zero = false;
        var plus = false;
        var comma = false;
        while (i < fmt.len) : (i += 1) {
            switch (fmt[i]) {
                '-' => left = true,
                '0' => zero = true,
                '+' => plus = true,
                ',' => comma = true,
                else => break,
            }
        }
        var width: usize = 0;
        while (i < fmt.len and std.ascii.isDigit(fmt[i])) : (i += 1) width = width * 10 + (fmt[i] - '0');
        var prec: ?usize = null;
        if (i < fmt.len and fmt[i] == '.') {
            i += 1;
            var p: usize = 0;
            while (i < fmt.len and std.ascii.isDigit(fmt[i])) : (i += 1) p = p * 10 + (fmt[i] - '0');
            prec = p;
        }
        if (i >= fmt.len) return err.throwf(.IllegalArgumentException, "bad format", .{});
        const conv = fmt[i];
        i += 1;
        if (conv == '%') {
            try b.byte('%');
            continue;
        }
        if (conv == 'n') {
            try b.byte('\n');
            continue;
        }
        const ai = explicit orelse argi;
        if (ai >= args.len) return err.throwf(.IllegalArgumentException, "MissingFormatArgumentException: Format specifier '%{c}'", .{conv});
        const a = args[ai];
        if (explicit == null) argi += 1;
        var tmp = B{};
        // A BigInteger past 127 bits (clj/jdk.clj): its toString(radix).
        const wide = switch (conv) {
            'x', 'X', 'o', 'd' => std.mem.eql(u8, try className(a), "java.math.BigInteger$Wide"),
            else => false,
        };
        if (wide) {
            var radix = [_]Value{Value.makeFix(switch (conv) {
                'x', 'X' => 16,
                'o' => 8,
                else => 10,
            })};
            const s = str.bytesOf(try @import("interop.zig").callMethod(a, "toString", radix[0..]));
            if (plus and s[0] != '-') try tmp.byte('+');
            if (conv == 'X') {
                for (s) |ch| try tmp.byte(std.ascii.toUpper(ch));
            } else try tmp.append(s);
        } else switch (conv) {
            's', 'S' => {
                try printer.strOf(&tmp, a);
                if (a == .nil) try tmp.append("null");
                if (prec) |p| {
                    if (tmp.len > p) tmp.len = p;
                }
            },
            'd' => {
                if (!(num.isLong(a) or a.is(.bigint))) return err.throwf(.IllegalArgumentException, "IllegalFormatConversionException: d != {s}", .{try className(a)});
                const v: i128 = if (a.is(.bigint)) a.as(value.BigInt).get() else num.longOf(a);
                if (plus and v >= 0) try tmp.byte('+');
                if (comma) {
                    var digits: [64]u8 = undefined;
                    const ds = std.fmt.bufPrint(&digits, "{d}", .{if (v < 0) -v else v}) catch unreachable;
                    if (v < 0) try tmp.byte('-');
                    for (ds, 0..) |d, k| {
                        if (k > 0 and (ds.len - k) % 3 == 0) try tmp.byte(',');
                        try tmp.byte(d);
                    }
                } else try tmp.print("{d}", .{v});
            },
            'x', 'X', 'o' => if (a.is(.bigint)) {
                // A BigInteger is signed in any radix, as Java's.
                const v = a.as(value.BigInt).get();
                if (v < 0) try tmp.byte('-') else if (plus) try tmp.byte('+');
                const u: u128 = @abs(v);
                switch (conv) {
                    'x' => try tmp.print("{x}", .{u}),
                    'X' => try tmp.print("{X}", .{u}),
                    else => try tmp.print("{o}", .{u}),
                }
            } else {
                // A negative Byte or Short is its two's complement at its
                // own width, as Java's Formatter writes it.
                const v: u64 = @bitCast(try num.toLong(a));
                const u = switch (num.widthOf(a)) {
                    .byte => v & 0xff,
                    .short => v & 0xffff,
                    .int => v & 0xffff_ffff,
                    .long => v,
                };
                switch (conv) {
                    'x' => try tmp.print("{x}", .{u}),
                    'X' => try tmp.print("{X}", .{u}),
                    else => try tmp.print("{o}", .{u}),
                }
            },
            'f' => {
                if (!num.isNumber(a) or num.isLong(a)) return err.throwf(.IllegalArgumentException, "IllegalFormatConversionException: f != {s}", .{try className(a)});
                const d = try num.toDouble(a);
                if (plus and d >= 0) try tmp.byte('+');
                try fixed(&tmp, d, prec orelse 6, comma);
            },
            'e', 'E' => {
                const d = try num.toDouble(a);
                var buf: [64]u8 = undefined;
                const s = std.fmt.bufPrint(&buf, "{e:.[1]}", .{ d, prec orelse 6 }) catch unreachable;
                try javaExp(&tmp, s);
            },
            'c' => {
                if (a.isChar()) try tmp.char(a.char()) else try tmp.char(@intCast(try num.toLong(a)));
            },
            'b', 'B' => try tmp.append(if (a == .nil or a == .false) "false" else "true"),
            else => return err.throwf(.IllegalArgumentException, "UnknownFormatConversionException: Conversion = '{c}'", .{conv}),
        }
        const body = tmp.slice();
        const units = str.countUnits(body);
        if (units < width) {
            const pad = width - units;
            if (left) {
                try b.append(body);
                for (0..pad) |_| try b.byte(' ');
            } else if (zero) {
                var rest = body;
                if (rest.len > 0 and (rest[0] == '-' or rest[0] == '+')) {
                    try b.byte(rest[0]);
                    rest = rest[1..];
                }
                for (0..pad) |_| try b.byte('0');
                try b.append(rest);
            } else {
                for (0..pad) |_| try b.byte(' ');
                try b.append(body);
            }
        } else try b.append(body);
    }
}

/// %.Nf with Java's HALF_UP rounding of the decimal expansion.
fn fixed(b: *B, d: f64, prec: usize, comma: bool) E!void {
    if (std.math.isNan(d)) return b.append("NaN");
    if (std.math.isInf(d)) return b.append(if (d > 0) "Infinity" else "-Infinity");
    var buf: [512]u8 = undefined;
    // Java's Formatter rounds the exact decimal value half-up.
    const s = std.fmt.bufPrint(&buf, "{d:.[1]}", .{ d, prec }) catch return b.append("?");
    if (!comma) return b.append(s);
    var start: usize = 0;
    if (s[0] == '-') {
        try b.byte('-');
        start = 1;
    }
    const dot = std.mem.indexOfScalar(u8, s, '.') orelse s.len;
    const ip = s[start..dot];
    for (ip, 0..) |c, k| {
        if (k > 0 and (ip.len - k) % 3 == 0) try b.byte(',');
        try b.byte(c);
    }
    try b.append(s[dot..]);
}

fn javaExp(b: *B, s: []const u8) E!void {
    const e = std.mem.indexOfScalar(u8, s, 'e') orelse return b.append(s);
    try b.append(s[0..e]);
    try b.byte('e');
    var exp = std.fmt.parseInt(i32, s[e + 1 ..], 10) catch 0;
    if (exp < 0) {
        try b.byte('-');
        exp = -exp;
    } else try b.byte('+');
    if (exp < 10) try b.byte('0');
    try b.print("{d}", .{exp});
}

fn formatF(args: []Value) E!Value {
    try arity(args, 1, std.math.maxInt(usize), "format");
    if (!args[0].is(.string)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.String", .{try className(args[0])});
    var b = B{};
    try format(&b, str.bytesOf(args[0]), args[1..]);
    return b.toValue();
}

fn printfF(args: []Value) E!Value {
    const s = try formatF(args);
    try writeTo(try out(), str.bytesOf(s));
    return .nil;
}

// ---------------------------------------------------------------- clojure.string

fn strArg(v: Value, name: []const u8) E![]const u8 {
    _ = name;
    if (v.is(.string)) return str.bytesOf(v);
    if (v.is(.string_builder)) return sbString(v);
    if (v == .nil) return err.throwf(.NullPointerException, "", .{});
    var b = B{};
    try printer.strOf(&b, v);
    return b.slice();
}

fn upperCase(args: []Value) E!Value {
    try arity(args, 1, 1, "upper-case");
    const s = try strArg(args[0], "upper-case");
    return mapCase(s, true);
}
fn lowerCase(args: []Value) E!Value {
    try arity(args, 1, 1, "lower-case");
    const s = try strArg(args[0], "lower-case");
    return mapCase(s, false);
}
fn mapCase(s: []const u8, upper: bool) E!Value {
    const o = try str.alloc(s.len);
    for (s, 0..) |c, i| o.bytes()[i] = if (upper) std.ascii.toUpper(c) else std.ascii.toLower(c);
    return str.finish(o);
}
fn capitalize(args: []Value) E!Value {
    try arity(args, 1, 1, "capitalize");
    const s = try strArg(args[0], "capitalize");
    if (s.len == 0) return str.fromBytes(s);
    const o = try str.alloc(s.len);
    o.bytes()[0] = std.ascii.toUpper(s[0]);
    for (s[1..], 1..) |c, i| o.bytes()[i] = std.ascii.toLower(c);
    return str.finish(o);
}
fn isWs(c: u8) bool {
    return c == ' ' or c == '\t' or c == '\n' or c == '\r' or c == 0x0b or c == 0x0c or (c >= 0x1c and c <= 0x1f);
}
fn trimF(args: []Value) E!Value {
    try arity(args, 1, 1, "trim");
    const s = try strArg(args[0], "trim");
    return str.fromBytes(std.mem.trim(u8, s, " \t\n\r\x0b\x0c"));
}
fn trimlF(args: []Value) E!Value {
    try arity(args, 1, 1, "triml");
    return str.fromBytes(std.mem.trimStart(u8, try strArg(args[0], "triml"), " \t\n\r\x0b\x0c"));
}
fn trimrF(args: []Value) E!Value {
    try arity(args, 1, 1, "trimr");
    return str.fromBytes(std.mem.trimEnd(u8, try strArg(args[0], "trimr"), " \t\n\r\x0b\x0c"));
}
fn trimNewline(args: []Value) E!Value {
    try arity(args, 1, 1, "trim-newline");
    return str.fromBytes(std.mem.trimEnd(u8, try strArg(args[0], "trim-newline"), "\r\n"));
}
fn blankP(args: []Value) E!Value {
    try arity(args, 1, 1, "blank?");
    if (args[0] == .nil) return .true;
    const s = try strArg(args[0], "blank?");
    for (s) |c| if (!isWs(c)) return .false;
    return .true;
}
fn startsWith(args: []Value) E!Value {
    try arity(args, 2, 2, "starts-with?");
    return Value.bool_(std.mem.startsWith(u8, try strArg(args[0], ""), try strArg(args[1], "")));
}
fn endsWith(args: []Value) E!Value {
    try arity(args, 2, 2, "ends-with?");
    return Value.bool_(std.mem.endsWith(u8, try strArg(args[0], ""), try strArg(args[1], "")));
}
fn includesP(args: []Value) E!Value {
    try arity(args, 2, 2, "includes?");
    return Value.bool_(std.mem.indexOf(u8, try strArg(args[0], ""), try strArg(args[1], "")) != null);
}
fn unitIndex(s: []const u8, byte_index: usize) i64 {
    return str.countUnits(s[0..byte_index]);
}
fn indexOf(args: []Value) E!Value {
    try arity(args, 2, 3, "index-of");
    const s = try strArg(args[0], "");
    var from: usize = 0;
    if (args.len == 3) {
        const f = try num.toLong(args[2]);
        if (f > 0) from = str.byteOffset(args[0].as(value.Str), @intCast(@min(f, args[0].as(value.Str).units)));
    }
    const needle = if (args[1].isChar()) blk: {
        var cb: [4]u8 = undefined;
        const n = str.encodeChar(args[1].char(), &cb);
        break :blk str.bytesOf(try str.fromBytes(cb[0..n]));
    } else try strArg(args[1], "");
    const i = std.mem.indexOfPos(u8, s, from, needle) orelse return .nil;
    return num.makeLong(unitIndex(s, i));
}
fn lastIndexOf(args: []Value) E!Value {
    try arity(args, 2, 3, "last-index-of");
    const s = try strArg(args[0], "");
    const needle = if (args[1].isChar()) blk: {
        var cb: [4]u8 = undefined;
        const n = str.encodeChar(args[1].char(), &cb);
        break :blk str.bytesOf(try str.fromBytes(cb[0..n]));
    } else try strArg(args[1], "");
    // A match starts at or before from, as Java's lastIndexOf(s, from).
    var end = s.len;
    if (args.len == 3) {
        const f = try num.toLong(args[2]);
        if (f < 0) return .nil;
        const b = str.byteOffset(args[0].as(value.Str), @intCast(@min(f, args[0].as(value.Str).units)));
        end = @min(s.len, b + needle.len);
    }
    const i = std.mem.lastIndexOf(u8, s[0..end], needle) orelse return .nil;
    return num.makeLong(unitIndex(s, i));
}
fn reverseStr(args: []Value) E!Value {
    try arity(args, 1, 1, "reverse");
    const s = try strArg(args[0], "reverse");
    var b = B{};
    var cps: [*]u21 = @ptrCast(@alignCast(try heap.bytes(s.len * 4 + 4)));
    var n: usize = 0;
    var it = std.unicode.Utf8View.initUnchecked(s).iterator();
    while (it.nextCodepoint()) |cp| {
        cps[n] = cp;
        n += 1;
    }
    while (n > 0) {
        n -= 1;
        try b.char(cps[n]);
    }
    return b.toValue();
}
fn joinF(args: []Value) E!Value {
    try arity(args, 1, 2, "join");
    const sep = if (args.len == 2) try strArg(args[0], "join") else "";
    var b = B{};
    var s = try seq.seq(args[args.len - 1]);
    var first = true;
    while (s != .nil) {
        if (!first) try b.append(sep);
        first = false;
        try printer.strOf(&b, try seq.first(s));
        s = try seq.next(s);
    }
    return b.toValue();
}
fn stringJoin(args: []Value) E!Value {
    return joinF(args);
}
fn splitLines(args: []Value) E!Value {
    try arity(args, 1, 1, "split-lines");
    const s = try strArg(args[0], "split-lines");
    var it = std.mem.splitScalar(u8, s, '\n');
    var parts = @import("reader.zig").Buf{};
    while (it.next()) |line| {
        const l = if (line.len > 0 and line[line.len - 1] == '\r') line[0 .. line.len - 1] else line;
        try parts.push(try str.fromBytes(l));
    }
    // Java's split drops trailing empty strings.
    var n = parts.len;
    while (n > 0 and parts.items[n - 1].as(value.Str).len == 0) n -= 1;
    return coll.vectorFrom(parts.items[0..n]);
}
fn escapeF(args: []Value) E!Value {
    try arity(args, 2, 2, "escape");
    const s = try strArg(args[0], "escape");
    var b = B{};
    var it = std.unicode.Utf8View.initUnchecked(s).iterator();
    while (it.nextCodepoint()) |cp| {
        const r = try eval.call(args[1], &.{Value.makeChar(cp)});
        if (r == .nil) try b.char(cp) else try printer.strOf(&b, r);
    }
    return b.toValue();
}
/// clojure.string/replace and replace-first with a string or char match;
/// regex matches go through regex.zig.
fn replaceImpl(args: []Value, first_only: bool) E!Value {
    try arity(args, 3, 3, "replace");
    const s = try strArg(args[0], "replace");
    if (args[1].is(.regex)) return @import("regex.zig").replaceImpl(args, first_only);
    var mb: [4]u8 = undefined;
    var rb: [4]u8 = undefined;
    const match = if (args[1].isChar()) mb[0..str.encodeChar(args[1].char(), &mb)] else try strArg(args[1], "");
    const repl = if (args[2].isChar()) rb[0..str.encodeChar(args[2].char(), &rb)] else try strArg(args[2], "");
    if (match.len == 0) return str.fromBytes(s);
    var b = B{};
    var i: usize = 0;
    var done = false;
    while (i < s.len) {
        if (!done and std.mem.startsWith(u8, s[i..], match)) {
            try b.append(repl);
            i += match.len;
            if (first_only) done = true;
        } else {
            try b.byte(s[i]);
            i += 1;
        }
    }
    return b.toValue();
}
fn replaceF(args: []Value) E!Value {
    return replaceImpl(args, false);
}
fn replaceFirstF(args: []Value) E!Value {
    return replaceImpl(args, true);
}
fn splitStr(args: []Value) E!Value {
    try arity(args, 2, 3, "split");
    if (args[1].is(.regex)) return @import("regex.zig").splitF(args);
    return err.throwf(.ClassCastException, "split needs a regex", .{});
}

// ---------------------------------------------------------------- String methods

/// A charset named by a string or a java.nio.charset.Charset (clj/jdk.clj).
pub const Charset = enum { utf8, latin1, ascii, utf16, utf16be, utf16le };

pub fn charsetOf(v: Value) E!Charset {
    const name = str.bytesOf(if (v.is(.string)) v else try builtins.callNative("str", &.{v}));
    var buf: [32]u8 = undefined;
    if (name.len <= buf.len) {
        const u = std.ascii.upperString(&buf, name);
        const utf8 = [_][]const u8{ "UTF-8", "UTF8" };
        const latin1 = [_][]const u8{ "ISO-8859-1", "ISO8859_1", "ISO8859-1", "ISO_8859_1", "LATIN1", "L1", "ISO-LATIN-1" };
        const ascii = [_][]const u8{ "US-ASCII", "ASCII", "US_ASCII" };
        for (utf8) |n| if (std.mem.eql(u8, u, n)) return .utf8;
        for (latin1) |n| if (std.mem.eql(u8, u, n)) return .latin1;
        for (ascii) |n| if (std.mem.eql(u8, u, n)) return .ascii;
        if (std.mem.eql(u8, u, "UTF-16") or std.mem.eql(u8, u, "UTF16")) return .utf16;
        if (std.mem.eql(u8, u, "UTF-16BE") or std.mem.eql(u8, u, "UNICODEBIGUNMARKED")) return .utf16be;
        if (std.mem.eql(u8, u, "UTF-16LE") or std.mem.eql(u8, u, "UNICODELITTLEUNMARKED")) return .utf16le;
    }
    return err.throwf(.UnsupportedEncodingException, "{s}", .{name});
}

/// The bytes of s in charset cs, as a byte array; an unmappable code
/// point becomes '?', as in Java.
pub fn encode(s: []const u8, cs: Charset) E!Value {
    var b = B{};
    if (cs == .utf16 or cs == .utf16be or cs == .utf16le) {
        // Java's UTF-16 encoder writes a big-endian byte-order mark first.
        if (cs == .utf16 and s.len > 0) try b.append(&.{ 0xFE, 0xFF });
        const le = cs == .utf16le;
        var i: usize = 0;
        while (i < s.len) {
            const n = std.unicode.utf8ByteSequenceLength(s[i]) catch 1;
            const cp: u21 = if (i + n <= s.len) (wtf8Decode(s[i .. i + n]) orelse 0xFFFD) else 0xFFFD;
            var units: [2]u16 = undefined;
            var k: usize = 1;
            if (cp >= 0x10000) {
                units[0] = @intCast(0xD800 + ((cp - 0x10000) >> 10));
                units[1] = @intCast(0xDC00 + ((cp - 0x10000) & 0x3FF));
                k = 2;
            } else units[0] = @intCast(cp);
            for (units[0..k]) |u| try b.append(if (le) &.{ @truncate(u), @truncate(u >> 8) } else &.{ @truncate(u >> 8), @truncate(u) });
            i += n;
        }
        return byteArray(b.slice());
    }
    if (cs == .utf8) {
        try b.append(s);
    } else {
        const lim: u21 = if (cs == .latin1) 256 else 128;
        var i: usize = 0;
        while (i < s.len) {
            const n = std.unicode.utf8ByteSequenceLength(s[i]) catch 1;
            const cp: u21 = if (i + n <= s.len) (std.unicode.utf8Decode(s[i .. i + n]) catch '?') else '?';
            try b.append(&.{if (cp < lim) @as(u8, @intCast(cp)) else '?'});
            i += n;
        }
    }
    return byteArray(b.slice());
}

/// A byte[] of bytes.
pub fn byteArray(bytes: []const u8) E!Value {
    const a = try heap.alloc(value.Array, bytes.len);
    a.kind = 2;
    a.len = @intCast(bytes.len);
    if (bytes.len > 0) @memcpy(a.bytes(), bytes);
    return Value.fromObj(a);
}

/// The bytes of a byte[] or the UTF-8 of a string.
pub fn bytesArg(v: Value) E![]const u8 {
    if (v.is(.string)) return str.bytesOf(v);
    if (!v.is(.array)) return err.throwf(.ClassCastException, "{s} cannot be cast to [B", .{try builtins.showValue(v)});
    const a = v.as(value.Array);
    if (a.kind == 2) return a.bytes();
    const lib_arr = @import("lib_arr.zig");
    const buf = try heap.bytes(a.len + 1);
    for (0..a.len) |k| buf[k] = @bitCast(@as(i8, @truncate(try num.toLong(try lib_arr.getElem(a, k)))));
    return buf[0..a.len];
}

/// (base64-encode* bytes url? pad?): java.util.Base64's encoders.
fn base64Encode(args: []Value) E!Value {
    try arity(args, 3, 3, "base64-encode*");
    const src = try bytesArg(args[0]);
    const url = args[1].truthy();
    const pad = args[2].truthy();
    const enc = if (url) (if (pad) std.base64.url_safe.Encoder else std.base64.url_safe_no_pad.Encoder) else (if (pad) std.base64.standard.Encoder else std.base64.standard_no_pad.Encoder);
    const n = enc.calcSize(src.len);
    const buf = try heap.bytes(n + 1);
    return str.fromBytes(enc.encode(buf[0..n], src));
}

/// (base64-decode* bytes-or-string url? mime?): java.util.Base64's
/// decoders; padding is optional, and MIME skips characters outside the
/// alphabet.
fn base64Decode(args: []Value) E!Value {
    try arity(args, 3, 3, "base64-decode*");
    const raw = try bytesArg(args[0]);
    const url = args[1].truthy();
    var src = raw;
    if (args[2].truthy()) {
        const keep = try heap.bytes(raw.len + 1);
        var n: usize = 0;
        for (raw) |c| if (std.ascii.isAlphanumeric(c) or c == '+' or c == '/' or c == '=') {
            keep[n] = c;
            n += 1;
        };
        src = keep[0..n];
    }
    for (src, 0..) |c, k| {
        const ok = std.ascii.isAlphanumeric(c) or c == '=' or (if (url) (c == '-' or c == '_') else (c == '+' or c == '/'));
        if (!ok) return err.throwf(.IllegalArgumentException, "Illegal base64 character {x}", .{c});
        if (c == '=' and k + 2 < src.len) return err.throwf(.IllegalArgumentException, "Input byte array has incorrect ending byte at {d}", .{k});
    }
    var body = src;
    while (body.len > 0 and body[body.len - 1] == '=') body = body[0 .. body.len - 1];
    if (body.len % 4 == 1) return err.throwf(.IllegalArgumentException, "Last unit does not have enough valid bits", .{});
    const dec = if (url) std.base64.url_safe_no_pad.Decoder else std.base64.standard_no_pad.Decoder;
    const n = dec.calcSizeForSlice(body) catch return err.throwf(.IllegalArgumentException, "Input byte array has wrong 4-byte ending unit", .{});
    const buf = try heap.bytes(n + 1);
    dec.decode(buf[0..n], body) catch return err.throwf(.IllegalArgumentException, "Input byte array has wrong 4-byte ending unit", .{});
    return byteArray(buf[0..n]);
}

/// Bytes in charset cs as a string; a malformed byte becomes U+FFFD.
/// A UTF-8 sequence's code point, or a WTF-8 surrogate's; null if malformed.
fn wtf8Decode(s: []const u8) ?u21 {
    if (std.unicode.utf8Decode(s)) |cp| return cp else |_| {}
    if (s.len == 3 and s[0] == 0xED) return (@as(u21, s[0] & 0x0F) << 12) | (@as(u21, s[1] & 0x3F) << 6) | (s[2] & 0x3F);
    return null;
}

fn decodeUtf16(bytes: []const u8, cs: Charset) E!Value {
    var b = B{};
    var le = cs == .utf16le;
    var i: usize = 0;
    // UTF-16 reads a byte-order mark, big-endian without one.
    if (cs == .utf16 and bytes.len >= 2) {
        if (bytes[0] == 0xFE and bytes[1] == 0xFF) i = 2 else if (bytes[0] == 0xFF and bytes[1] == 0xFE) {
            le = true;
            i = 2;
        }
    }
    while (i + 1 < bytes.len) {
        const u: u16 = if (le) @as(u16, bytes[i]) | (@as(u16, bytes[i + 1]) << 8) else (@as(u16, bytes[i]) << 8) | bytes[i + 1];
        i += 2;
        if (u >= 0xD800 and u <= 0xDBFF and i + 1 < bytes.len) {
            const lo: u16 = if (le) @as(u16, bytes[i]) | (@as(u16, bytes[i + 1]) << 8) else (@as(u16, bytes[i]) << 8) | bytes[i + 1];
            if (lo >= 0xDC00 and lo <= 0xDFFF) {
                i += 2;
                try b.char(0x10000 + ((@as(u21, u) - 0xD800) << 10) + (lo - 0xDC00));
                continue;
            }
        }
        try b.char(if (u >= 0xD800 and u <= 0xDFFF) 0xFFFD else u);
    }
    if (i < bytes.len) try b.char(0xFFFD);
    return str.fromBytes(b.slice());
}

pub fn decode(bytes: []const u8, cs: Charset) E!Value {
    if (cs == .utf16 or cs == .utf16be or cs == .utf16le) return decodeUtf16(bytes, cs);
    var b = B{};
    var i: usize = 0;
    while (i < bytes.len) {
        const c = bytes[i];
        switch (cs) {
            .latin1 => {
                try b.char(c);
                i += 1;
            },
            .ascii => {
                try b.char(if (c < 128) c else 0xFFFD);
                i += 1;
            },
            .utf8 => {
                const n = std.unicode.utf8ByteSequenceLength(c) catch 0;
                if (n > 0 and i + n <= bytes.len) {
                    if (std.unicode.utf8Decode(bytes[i .. i + n])) |cp| {
                        try b.char(cp);
                        i += n;
                        continue;
                    } else |_| {}
                }
                try b.char(0xFFFD);
                i += 1;
            },
            .utf16, .utf16be, .utf16le => unreachable,
        }
    }
    return str.fromBytes(b.slice());
}

pub fn stringMethod(target: Value, method: []const u8, args: []Value) E!?Value {
    const is = struct {
        fn f(a: []const u8, b: []const u8) bool {
            return std.mem.eql(u8, a, b);
        }
    }.f;
    if (target.is(.string_builder)) {
        const sb = target.as(value.StringBuilder);
        if (is(method, "append") and args.len == 1) {
            var b = B{};
            try printer.strOf(&b, args[0]);
            if (args[0] == .nil) try b.append("null");
            try writeTo(target, b.slice());
            return target;
        }
        if (is(method, "toString")) return try str.fromBytes(sbString(target));
        if (is(method, "length")) return try num.makeLong(str.countUnits(sbString(target)));
        if (is(method, "setLength") and args.len == 1) {
            sb.len = @intCast(@min(sb.len, @as(u32, @intCast(try num.toLong(args[0])))));
            return .nil;
        }
        if (is(method, "write") and args.len == 1) {
            var b = B{};
            if (num.isLong(args[0])) try b.char(@intCast(num.longOf(args[0]))) else try printer.strOf(&b, args[0]);
            try writeTo(target, b.slice());
            return .nil;
        }
        if (is(method, "flush")) {
            if (sb.h.aux == 1) flushStdout();
            return .nil;
        }
        if (is(method, "close") and args.len == 0) {
            if (sb.h.aux == 1) flushStdout();
            if (sb.h.aux > 2 and sb.h.aux != closed_writer) {
                sys.close(sb.h.aux);
                sb.h.aux = closed_writer;
            }
            return .nil;
        }
        if (is(method, "newLine") and args.len == 0) {
            try writeTo(target, "\n");
            return .nil;
        }
        // write(s, off, len) and append(char[], off, len) take a count;
        // append(CharSequence, start, end) takes an end.
        if ((is(method, "write") or is(method, "append")) and args.len == 3) {
            const chars = args[0].is(.array);
            const text = if (args[0].is(.string)) args[0] else if (chars) try @import("interop.zig").newString(@constCast(&[_]Value{args[0]})) else try builtins.callNative("str", &.{args[0]});
            const sv = text.as(value.Str);
            const a = try num.toLong(args[1]);
            const b2 = try num.toLong(args[2]);
            const by_count = is(method, "write") or chars;
            const off = a;
            const len = if (by_count) b2 else b2 - a;
            if (off < 0 or len < 0 or off + len > sv.units) {
                if (by_count) return err.throwf(.StringIndexOutOfBoundsException, "offset {d}, count {d}, length {d}", .{ off, len, sv.units });
                return err.throwf(.IndexOutOfBoundsException, "start {d}, end {d}, length {d}", .{ a, b2, sv.units });
            }
            try writeTo(target, sv.bytes()[str.byteOffset(sv, @intCast(off))..str.byteOffset(sv, @intCast(off + len))]);
            return if (is(method, "append")) target else .nil;
        }
        if (is(method, "deleteCharAt") and args.len == 1) {
            const whole = try str.fromBytes(sbString(target));
            const wv = whole.as(value.Str);
            const i = try num.toLong(args[0]);
            if (i < 0 or i >= wv.units) return err.throwf(.StringIndexOutOfBoundsException, "Index {d} out of bounds for length {d}", .{ i, wv.units });
            const a = str.byteOffset(wv, @intCast(i));
            const b2 = str.byteOffset(wv, @intCast(i + 1));
            sb.len = 0;
            try sbAppend(sb, wv.bytes()[0..a]);
            try sbAppend(sb, wv.bytes()[b2..]);
            return target;
        }
        if (is(method, "reverse")) {
            const r = try reverseStr(@constCast(&[_]Value{try str.fromBytes(sbString(target))}));
            sb.len = 0;
            try sbAppend(sb, str.bytesOf(r));
            return target;
        }
        // CharSequence's reads and StringBuilder's own, on its text
        const reads = [_][]const u8{ "charAt", "substring", "subSequence", "indexOf", "lastIndexOf", "isEmpty", "codePointAt", "getChars", "chars" };
        for (reads) |r| if (is(method, r)) return stringMethod(try str.fromBytes(sbString(target)), method, args);
        return null;
    }
    const sv = target.as(value.Str);
    const s = sv.bytes();
    if (is(method, "length")) return try num.makeLong(sv.units);
    if (is(method, "isEmpty")) return Value.bool_(s.len == 0);
    if (is(method, "isBlank")) return try blankP(@constCast(&[_]Value{target}));
    if (is(method, "charAt") and args.len == 1) {
        const i = try num.toLong(args[0]);
        if (i < 0 or i >= sv.units) return err.throwf(.StringIndexOutOfBoundsException, "Index {d} out of bounds for length {d}", .{ i, sv.units });
        return Value.makeChar(str.charAt(sv, @intCast(i)));
    }
    if (is(method, "substring")) {
        var a = [_]Value{ target, if (args.len > 0) args[0] else Value.makeFix(0), if (args.len > 1) args[1] else Value.makeFix(sv.units) };
        return try subsF(a[0..]);
    }
    if (is(method, "toUpperCase")) return try mapCase(s, true);
    if (is(method, "toLowerCase")) return try mapCase(s, false);
    if (is(method, "trim") or is(method, "strip")) return try str.fromBytes(std.mem.trim(u8, s, " \t\n\r\x0b\x0c"));
    if (is(method, "startsWith") and args.len == 1) return Value.bool_(std.mem.startsWith(u8, s, try strArg(args[0], "")));
    if (is(method, "startsWith") and args.len == 2) {
        // startsWith(prefix, toffset): toffset in UTF-16 units; false outside.
        const off = try num.toLong(args[1]);
        if (off < 0 or off > sv.units) return .false;
        return Value.bool_(std.mem.startsWith(u8, s[str.byteOffset(sv, @intCast(off))..], try strArg(args[0], "")));
    }
    if (is(method, "endsWith") and args.len == 1) return Value.bool_(std.mem.endsWith(u8, s, try strArg(args[0], "")));
    if (is(method, "contains") and args.len == 1) return Value.bool_(std.mem.indexOf(u8, s, try strArg(args[0], "")) != null);
    if (is(method, "indexOf")) {
        // Java's indexOf(int ch) takes a character's code.
        const needle = if (num.isLong(args[0])) Value.makeChar(@intCast(num.longOf(args[0]))) else args[0];
        var a = [_]Value{ target, needle, if (args.len > 1) args[1] else Value.makeFix(0) };
        const r = try indexOf(a[0..]);
        return if (r == .nil) Value.makeFix(-1) else r;
    }
    if (is(method, "lastIndexOf")) {
        const needle = if (num.isLong(args[0])) Value.makeChar(@intCast(num.longOf(args[0]))) else args[0];
        var a = [_]Value{ target, needle, if (args.len > 1) args[1] else Value.makeFix(std.math.maxInt(i32)) };
        const r = try lastIndexOf(a[0..]);
        return if (r == .nil) Value.makeFix(-1) else r;
    }
    if (is(method, "replace") and args.len == 2) {
        var a = [_]Value{ target, args[0], args[1] };
        return try replaceF(a[0..]);
    }
    if (is(method, "concat") and args.len == 1) {
        var a = [_]Value{ target, args[0] };
        return try strF(a[0..]);
    }
    if (is(method, "equalsIgnoreCase") and args.len == 1) return Value.bool_(std.ascii.eqlIgnoreCase(s, try strArg(args[0], "")));
    if (is(method, "compareTo") and args.len == 1) return Value.makeFix(eq.compareStrings(s, try strArg(args[0], "")));
    if (is(method, "intern")) return target;
    if (is(method, "repeat") and args.len == 1) {
        var b = B{};
        var n = try num.toLong(args[0]);
        while (n > 0) : (n -= 1) try b.append(s);
        return try b.toValue();
    }
    if (is(method, "toCharArray") and args.len == 0) {
        const a = try @import("lib_arr.zig").alloc(.char, sv.units);
        const cs = a.chars();
        for (0..sv.units) |k| cs[k] = @truncate(str.charAt(sv, @intCast(k)));
        return Value.fromObj(a);
    }
    if (is(method, "getChars") and args.len == 4) {
        // getChars(srcBegin, srcEnd, char[] dst, dstBegin), in UTF-16 units.
        const from = try num.toLong(args[0]);
        const to = try num.toLong(args[1]);
        const at = try num.toLong(args[3]);
        if (!args[2].is(.array)) return err.throwf(.IllegalArgumentException, "getChars takes a char[]", .{});
        const dst_arr = args[2].as(value.Array);
        if (from < 0 or to > sv.units or from > to) return err.throwf(.StringIndexOutOfBoundsException, "Range [{d}, {d}) out of bounds for length {d}", .{ from, to, sv.units });
        if (at < 0 or at + (to - from) > dst_arr.len) return err.throwf(.StringIndexOutOfBoundsException, "Range [{d}, {d} + {d}) out of bounds for length {d}", .{ at, at, to - from, dst_arr.len });
        if (dst_arr.kind == 3) {
            const cs = dst_arr.chars();
            var k: i64 = from;
            while (k < to) : (k += 1) cs[@intCast(at + k - from)] = @truncate(str.charAt(sv, @intCast(k)));
        } else {
            const lib_arr = @import("lib_arr.zig");
            var k: i64 = from;
            while (k < to) : (k += 1) _ = try lib_arr.setElem(dst_arr, @intCast(at + k - from), Value.makeChar(str.charAt(sv, @intCast(k))));
        }
        return .nil;
    }
    if (is(method, "subSequence") and args.len == 2) {
        var a = [_]Value{ target, args[0], args[1] };
        return try subsF(a[0..]);
    }
    if (is(method, "codePointAt") and args.len == 1) {
        const u: u32 = @intCast(try num.toLong(args[0]));
        const hi = str.charAt(sv, u);
        if (hi >= 0xD800 and hi <= 0xDBFF and u + 1 < sv.units) {
            const lo = str.charAt(sv, u + 1);
            if (lo >= 0xDC00 and lo <= 0xDFFF) return try num.makeLong(0x10000 + ((@as(i64, hi) - 0xD800) << 10) + (lo - 0xDC00));
        }
        return try num.makeLong(hi);
    }
    if (is(method, "getBytes")) return try encode(s, if (args.len > 0) try charsetOf(args[0]) else .utf8);
    if (is(method, "split") and args.len >= 1) {
        var a = [_]Value{ target, try rt.makeRegex(args[0]), if (args.len > 1) args[1] else Value.makeFix(0) };
        return try splitStr(a[0..if (args.len > 1) 3 else 2]);
    }
    return null;
}

pub const entries = [_]Entry{
    .{ .name = "base64-encode*", .f = base64Encode, .internal = true },
    .{ .name = "base64-decode*", .f = base64Decode, .internal = true },
    .{ .name = "print", .f = printF },
    .{ .name = "println", .f = printlnF },
    .{ .name = "pr", .f = prF },
    .{ .name = "prn", .f = prnF },
    .{ .name = "newline", .f = newlineF },
    .{ .name = "flush", .f = flushF },
    .{ .name = "pr-str", .f = prStrF },
    .{ .name = "prn-str", .f = prnStrF },
    .{ .name = "print-str", .f = printStrF },
    .{ .name = "println-str", .f = printlnStrF },
    .{ .name = "write*", .f = writeOut, .internal = true },
    .{ .name = "writer-string*", .f = writerString, .internal = true },
    .{ .name = "print-default*", .f = printDefault, .internal = true },
    .{ .name = "set-print-hook*", .f = setPrintHook, .internal = true },
    .{ .name = "new-writer*", .f = newWriter, .internal = true },
    .{ .name = "str", .f = strF },
    .{ .name = "subs", .f = subsF },
    .{ .name = "name", .f = nameF },
    .{ .name = "namespace", .f = namespaceF },
    .{ .name = "keyword", .f = keywordF },
    .{ .name = "symbol", .f = symbolF },
    .{ .name = "gensym", .f = gensymF },
    .{ .name = "format", .f = formatF },
    .{ .name = "printf", .f = printfF },
    .{ .name = "string-join*", .f = stringJoin, .internal = true },
    .{ .name = "clojure.string/upper-case", .f = upperCase },
    .{ .name = "clojure.string/lower-case", .f = lowerCase },
    .{ .name = "clojure.string/capitalize", .f = capitalize },
    .{ .name = "clojure.string/trim", .f = trimF },
    .{ .name = "clojure.string/triml", .f = trimlF },
    .{ .name = "clojure.string/trimr", .f = trimrF },
    .{ .name = "clojure.string/trim-newline", .f = trimNewline },
    .{ .name = "clojure.string/blank?", .f = blankP },
    .{ .name = "clojure.string/starts-with?", .f = startsWith },
    .{ .name = "clojure.string/ends-with?", .f = endsWith },
    .{ .name = "clojure.string/includes?", .f = includesP },
    .{ .name = "clojure.string/index-of", .f = indexOf },
    .{ .name = "clojure.string/last-index-of", .f = lastIndexOf },
    .{ .name = "clojure.string/reverse", .f = reverseStr },
    .{ .name = "clojure.string/join", .f = joinF },
    .{ .name = "clojure.string/split-lines", .f = splitLines },
    .{ .name = "clojure.string/escape", .f = escapeF },
    .{ .name = "clojure.string/replace", .f = replaceF },
    .{ .name = "clojure.string/replace-first", .f = replaceFirstF },
    .{ .name = "clojure.string/split", .f = splitStr },
};
