//! JSON for cheshire.core (clj/cheshire.clj), as Jackson reads and writes
//! it under cheshire's settings: objects become maps and arrays vectors,
//! integers longs (bigints past 64 bits) and decimals doubles; output is
//! compact or Jackson's default pretty printer, with Jackson's escapes and
//! messages. Values JSON has no form for go to a Clojure fallback.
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
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.arity;
const Value = value.Value;
const E = err.Error;
const B = str.Builder;

/// Jackson's StreamReadConstraints.getMaxNestingDepth().
const max_depth = 1000;

// ---------------------------------------------------------------- parsing

const KeyMode = enum { string, keyword, call };

const Parser = struct {
    s: []const u8,
    i: usize = 0,
    mode: KeyMode,
    key_fn: Value,
    // Array elements in progress, nested arrays stacked on top.
    stack: [*]Value = undefined,
    // Keyword keys by text, direct-mapped: JSON objects repeat their keys.
    kw_text: [64][]const u8 = [_][]const u8{""} ** 64,
    kw_val: [64]Value = [_]Value{.nil} ** 64,
    len: usize = 0,
    cap: usize = 0,

    fn push(p: *Parser, v: Value) E!void {
        if (p.len == p.cap) {
            const cap = @max(64, p.cap * 2);
            const n: [*]Value = @ptrCast(@alignCast(try heap.bytes(cap * 8)));
            if (p.len > 0) @memcpy(n[0..p.len], p.stack[0..p.len]);
            p.stack = n;
            p.cap = cap;
        }
        p.stack[p.len] = v;
        @import("gc.zig").writeBarrier(@intFromPtr(p.stack));
        p.len += 1;
    }

    fn ws(p: *Parser) void {
        while (p.i < p.s.len) : (p.i += 1) switch (p.s[p.i]) {
            ' ', '\t', '\n', '\r' => {},
            else => return,
        };
    }

    /// Line and 1-based column of byte offset at, counting characters.
    fn where(p: *Parser, b: *B, at: usize) E!void {
        var line: usize = 1;
        var col: usize = 1;
        var k: usize = 0;
        while (k < at and k < p.s.len) : (k += 1) {
            if (p.s[k] == '\n') {
                line += 1;
                col = 1;
            } else if (p.s[k] & 0xC0 != 0x80) col += 1;
        }
        try b.print("[Source: REDACTED (`StreamReadFeature.INCLUDE_SOURCE_IN_LOCATION` disabled); line: {d}, column: {d}]", .{ line, col });
    }

    fn fail(p: *Parser, comptime cls: anytype, msg: []const u8, at: usize) E {
        var b = B{};
        try b.append(msg);
        try b.append("\n at ");
        try p.where(&b, at);
        return err.throwf(cls, "{s}", .{b.slice()});
    }

    /// Unexpected character ('c' (code n))<sep>: <what>, at byte at.
    fn unexpectedAt(p: *Parser, at: usize, sep: []const u8, what: []const u8) E {
        var b = B{};
        const c = p.s[at];
        const n = std.unicode.utf8ByteSequenceLength(c) catch 1;
        const cp: u21 = if (at + n <= p.s.len) (std.unicode.utf8Decode(p.s[at .. at + n]) catch c) else c;
        if (cp < 0x20) {
            try b.print("Unexpected character ((CTRL-CHAR, code {d})){s}: {s}", .{ cp, sep, what });
        } else {
            try b.append("Unexpected character ('");
            try b.char(cp);
            try b.print("' (code {d}", .{cp});
            if (cp > 127) try b.print(" / 0x{x}", .{cp});
            try b.print(")){s}: {s}", .{ sep, what });
        }
        return p.fail(.JsonParseException, b.slice(), at);
    }

    fn unexpected(p: *Parser, what: []const u8) E {
        return p.unexpectedAt(p.i, "", what);
    }

    const valid_value = "expected a valid value (JSON String, Number, Array, Object or token 'null', 'true' or 'false')";

    fn eof(p: *Parser, kind: []const u8, start: usize) E {
        var b = B{};
        try b.print("Unexpected end-of-input: expected close marker for {s} (start marker at ", .{kind});
        try p.where(&b, start);
        try b.append(")");
        return p.fail(.JsonEOFException, b.slice(), p.s.len);
    }

    fn closeMismatch(p: *Parser, got: u8, want: u8, kind: []const u8, start: usize) E {
        var b = B{};
        try b.print("Unexpected close marker '{c}': expected '{c}' (for {s} starting at ", .{ got, want, kind });
        try p.where(&b, start);
        try b.append(")");
        return p.fail(.JsonParseException, b.slice(), p.i);
    }

    /// The value at p.i, which is not past the end. top: no container is open.
    fn value_(p: *Parser, depth: usize, top: bool) E!Value {
        const c = p.s[p.i];
        switch (c) {
            '{' => return p.object(depth + 1),
            '[' => return p.array(depth + 1),
            '"' => return p.string(),
            '-', '0'...'9' => return p.number(),
            '}' => {
                if (top) return p.fail(.JsonParseException, "Unexpected close marker '}': no open Object to close", p.i);
                return p.unexpected("expected a value");
            },
            ']' => {
                if (top) return p.fail(.JsonParseException, "Unexpected close marker ']': no open Array to close", p.i);
                return p.unexpected(valid_value);
            },
            else => {
                if (tokenStart(c)) {
                    const lits = [_]struct { t: []const u8, v: Value }{ .{ .t = "true", .v = .true }, .{ .t = "false", .v = .false }, .{ .t = "null", .v = .nil } };
                    for (lits) |l| if (std.mem.startsWith(u8, p.s[p.i..], l.t) and !(p.i + l.t.len < p.s.len and tokenPart(p.s[p.i + l.t.len]))) {
                        p.i += l.t.len;
                        return l.v;
                    };
                    return p.badToken();
                }
                return p.unexpected(valid_value);
            },
        }
    }

    // Java identifier characters, as Jackson reads an unquoted token.
    fn tokenStart(c: u8) bool {
        return std.ascii.isAlphabetic(c) or c == '_' or c == '$' or c >= 0x80;
    }
    fn tokenPart(c: u8) bool {
        return tokenStart(c) or std.ascii.isDigit(c);
    }

    fn badToken(p: *Parser) E {
        const start = p.i;
        var k = p.i;
        while (k < p.s.len and tokenPart(p.s[k])) k += 1;
        var b = B{};
        try b.print("Unrecognized token '{s}': was expecting (JSON String, Number, Array, Object or token 'null', 'true' or 'false')", .{p.s[start..k]});
        return p.fail(.JsonParseException, b.slice(), start);
    }

    fn depthCheck(p: *Parser, depth: usize) E!void {
        if (depth > max_depth) {
            var b = B{};
            try b.print("Document nesting depth ({d}) exceeds the maximum allowed ({d}, from `StreamReadConstraints.getMaxNestingDepth()`)", .{ depth, max_depth });
            return p.fail(.StreamConstraintsException, b.slice(), p.i);
        }
    }

    fn array(p: *Parser, depth: usize) E!Value {
        try p.depthCheck(depth);
        const start = p.i;
        p.i += 1;
        const base = p.len;
        p.ws();
        if (p.i >= p.s.len) return p.eof("Array", start);
        if (p.s[p.i] == ']') {
            p.i += 1;
            return coll.empty_vector;
        }
        while (true) {
            try p.push(try p.value_(depth, false));
            p.ws();
            if (p.i >= p.s.len) return p.eof("Array", start);
            switch (p.s[p.i]) {
                ',' => {
                    p.i += 1;
                    p.ws();
                    if (p.i >= p.s.len) return p.fail(.JsonParseException, "Unexpected end-of-input within/between Array entries", p.i);
                },
                ']' => {
                    p.i += 1;
                    break;
                },
                '}' => return p.closeMismatch('}', ']', "Array", start),
                else => return p.unexpected("was expecting comma to separate Array entries"),
            }
        }
        const v = try coll.vectorFrom(p.stack[base..p.len]);
        p.len = base;
        return v;
    }

    fn key(p: *Parser) E!Value {
        const t = try p.stringBytes();
        return switch (p.mode) {
            .string => try str.fromBytes(t),
            .keyword => {
                const slot = std.hash.Wyhash.hash(0, t) & 63;
                if (p.kw_val[slot] != .nil and std.mem.eql(u8, p.kw_text[slot], t)) return p.kw_val[slot];
                const v = try ns.kw(t);
                p.kw_text[slot] = t;
                p.kw_val[slot] = v;
                return v;
            },
            .call => try eval.call(p.key_fn, &.{try str.fromBytes(t)}),
        };
    }

    fn object(p: *Parser, depth: usize) E!Value {
        try p.depthCheck(depth);
        const start = p.i;
        p.i += 1;
        var m = coll.empty_map;
        p.ws();
        if (p.i >= p.s.len) return p.eof("Object", start);
        if (p.s[p.i] == '}') {
            p.i += 1;
            return m;
        }
        const between = "Unexpected end-of-input within/between Object entries";
        while (true) {
            if (p.s[p.i] != '"') return p.unexpected("was expecting double-quote to start field name");
            const k = try p.key();
            p.ws();
            if (p.i >= p.s.len) return p.fail(.JsonEOFException, between, p.i);
            if (p.s[p.i] != ':') return p.unexpected("was expecting a colon to separate field name and value");
            p.i += 1;
            p.ws();
            if (p.i >= p.s.len) return p.fail(.JsonEOFException, between, p.i);
            const v = try p.value_(depth, false);
            m = try coll.mapAssoc(m, k, v);
            p.ws();
            if (p.i >= p.s.len) return p.eof("Object", start);
            switch (p.s[p.i]) {
                ',' => {
                    p.i += 1;
                    p.ws();
                    if (p.i >= p.s.len) return p.fail(.JsonParseException, between, p.i);
                },
                '}' => {
                    p.i += 1;
                    break;
                },
                ']' => return p.closeMismatch(']', '}', "Object", start),
                else => return p.unexpected("was expecting comma to separate Object entries"),
            }
        }
        return m;
    }

    fn hex4(p: *Parser, at: usize) E!u21 {
        if (at + 4 > p.s.len) return p.fail(.JsonEOFException, "Unexpected end-of-input in character escape sequence", p.s.len);
        var v: u21 = 0;
        for (p.s[at .. at + 4], 0..) |h, k| {
            const d = std.fmt.charToDigit(h, 16) catch {
                p.i = at + k;
                return p.unexpected("expected a hex-digit for character escape sequence");
            };
            v = v * 16 + d;
        }
        return v;
    }

    fn string(p: *Parser) E!Value {
        return str.fromBytes(try p.stringBytes());
    }

    /// The text of the string at p.i: a slice of the input when it has no
    /// escapes, else a fresh buffer.
    fn stringBytes(p: *Parser) E![]const u8 {
        const start = p.i;
        p.i += 1;
        // Fast path: no escapes.
        var k = p.i;
        while (k < p.s.len) : (k += 1) {
            const c = p.s[k];
            if (c == '"') {
                const v = p.s[p.i..k];
                p.i = k + 1;
                return v;
            }
            if (c == '\\') break;
        }
        var b = B{};
        try b.append(p.s[p.i..k]);
        p.i = k;
        while (true) {
            if (p.i >= p.s.len) {
                _ = start;
                return p.fail(.JsonEOFException, "Unexpected end-of-input: was expecting closing quote for a string value", p.s.len);
            }
            const c = p.s[p.i];
            if (c == '"') {
                p.i += 1;
                return b.slice();
            }
            if (c != '\\') {
                try b.byte(c);
                p.i += 1;
                continue;
            }
            if (p.i + 1 >= p.s.len) return p.fail(.JsonEOFException, "Unexpected end-of-input in character escape sequence", p.s.len);
            const e = p.s[p.i + 1];
            p.i += 2;
            switch (e) {
                '"' => try b.byte('"'),
                '\\' => try b.byte('\\'),
                '/' => try b.byte('/'),
                'b' => try b.byte(8),
                'f' => try b.byte(12),
                'n' => try b.byte('\n'),
                'r' => try b.byte('\r'),
                't' => try b.byte('\t'),
                'u' => {
                    var cp = try p.hex4(p.i);
                    p.i += 4;
                    if (cp >= 0xD800 and cp <= 0xDBFF and p.i + 6 <= p.s.len and p.s[p.i] == '\\' and p.s[p.i + 1] == 'u') {
                        const lo = try p.hex4(p.i + 2);
                        if (lo >= 0xDC00 and lo <= 0xDFFF) {
                            cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00);
                            p.i += 6;
                        }
                    }
                    var buf: [4]u8 = undefined;
                    try b.append(buf[0..str.encodeChar(cp, &buf)]);
                },
                else => {
                    var m = B{};
                    try m.append("Unrecognized character escape '");
                    try m.byte(e);
                    try m.print("' (code {d})", .{e});
                    return p.fail(.JsonParseException, m.slice(), p.i - 1);
                },
            }
        }
    }

    fn number(p: *Parser) E!Value {
        const start = p.i;
        const in_num = " in numeric value";
        var k = p.i;
        if (p.s[k] == '-') k += 1;
        const int_start = k;
        while (k < p.s.len and std.ascii.isDigit(p.s[k])) k += 1;
        if (k == int_start) {
            if (k >= p.s.len) return p.fail(.JsonEOFException, "Unexpected end-of-inputNo digit following sign", k);
            return p.unexpectedAt(k, in_num, "expected digit (0-9) to follow minus sign, for valid numeric value");
        }
        if (k - int_start > 1 and p.s[int_start] == '0')
            return p.fail(.JsonParseException, "Invalid numeric value: Leading zeroes not allowed", int_start + 1);
        var float = false;
        if (k < p.s.len and p.s[k] == '.') {
            float = true;
            k += 1;
            const f0 = k;
            while (k < p.s.len and std.ascii.isDigit(p.s[k])) k += 1;
            if (k == f0) return p.unexpectedAt(if (k >= p.s.len) k - 1 else k, in_num, "Decimal point not followed by a digit");
        }
        if (k < p.s.len and (p.s[k] == 'e' or p.s[k] == 'E')) {
            float = true;
            k += 1;
            if (k < p.s.len and (p.s[k] == '+' or p.s[k] == '-')) k += 1;
            const e0 = k;
            while (k < p.s.len and std.ascii.isDigit(p.s[k])) k += 1;
            if (k == e0) {
                if (k >= p.s.len) return p.fail(.JsonEOFException, "Unexpected end-of-inputexpected a digit for number exponent", k);
                return p.unexpectedAt(k, in_num, "Exponent indicator not followed by a digit");
            }
        }
        p.i = k;
        const t = p.s[start..k];
        if (float) return num.makeDouble(std.fmt.parseFloat(f64, t) catch 0);
        if (t.len <= 18) return num.makeLong(std.fmt.parseInt(i64, t, 10) catch unreachable);
        const big = std.fmt.parseInt(i128, t, 10) catch return num.makeDouble(std.fmt.parseFloat(f64, t) catch 0);
        if (big >= std.math.minInt(i64) and big <= std.math.maxInt(i64)) return num.makeLong(@intCast(big));
        return num.makeBig(big);
    }
};

fn keyMode(kf: Value) KeyMode {
    if (kf == .nil or kf == .false) return .string;
    if (kf == .true) return .keyword;
    return .call;
}

/// (json-parse* s key-fn pos) is [value end] for the first value in s at
/// or after pos, or nil when only whitespace is left.
fn jsonParseAt(args: []Value) E!Value {
    try arity(args, 3, 3, "json-parse*");
    const s = str.bytesOf(args[0]);
    var p = Parser{ .s = s, .mode = keyMode(args[1]), .key_fn = args[1] };
    p.i = @intCast(try num.toLong(args[2]));
    p.ws();
    if (p.i >= s.len) return .nil;
    const v = try p.value_(0, true);
    return coll.vectorFrom(&.{ v, try num.makeLong(@intCast(p.i)) });
}

/// (json-parse1* s key-fn): the first value in s, nil for blank s.
fn jsonParse(args: []Value) E!Value {
    try arity(args, 2, 2, "json-parse1*");
    const s = str.bytesOf(args[0]);
    var p = Parser{ .s = s, .mode = keyMode(args[1]), .key_fn = args[1] };
    p.ws();
    if (p.i >= s.len) return .nil;
    return p.value_(0, true);
}

// ---------------------------------------------------------------- generating

const Gen = struct {
    b: B = .{},
    pretty: bool,
    ascii: bool,
    key_fn: Value,
    fallback: Value,
    nesting: usize = 0,

    fn indent(g: *Gen) E!void {
        try g.b.byte('\n');
        var k: usize = 0;
        while (k < g.nesting) : (k += 1) try g.b.append("  ");
    }

    fn quoted(g: *Gen, s: []const u8) E!void {
        try g.b.byte('"');
        var run: usize = 0;
        var k: usize = 0;
        while (k < s.len) {
            const c = s[k];
            if (c >= 0x20 and c != '"' and c != '\\' and (c < 0x80 or !g.ascii)) {
                k += 1;
                continue;
            }
            try g.b.append(s[run..k]);
            if (c >= 0x80) {
                const n = std.unicode.utf8ByteSequenceLength(c) catch 1;
                const cp: u21 = if (k + n <= s.len) (std.unicode.wtf8Decode(s[k .. k + n]) catch c) else c;
                if (cp >= 0x10000) {
                    const v = cp - 0x10000;
                    try g.b.print("\\u{X:0>4}\\u{X:0>4}", .{ 0xD800 + (v >> 10), 0xDC00 + (v & 0x3FF) });
                } else try g.b.print("\\u{X:0>4}", .{cp});
                k += n;
            } else {
                switch (c) {
                    '"' => try g.b.append("\\\""),
                    '\\' => try g.b.append("\\\\"),
                    '\n' => try g.b.append("\\n"),
                    '\r' => try g.b.append("\\r"),
                    '\t' => try g.b.append("\\t"),
                    8 => try g.b.append("\\b"),
                    12 => try g.b.append("\\f"),
                    else => try g.b.print("\\u{X:0>4}", .{c}),
                }
                k += 1;
            }
            run = k;
        }
        try g.b.append(s[run..]);
        try g.b.byte('"');
    }

    /// A key or keyword as cheshire names it: a keyword without its colon,
    /// namespace kept; nil as the empty string; anything else as str.
    fn name(g: *Gen, k: Value) E![]const u8 {
        _ = g;
        if (k.is(.string)) return str.bytesOf(k);
        if (k == .nil) return "";
        var b = B{};
        if (k.is(.keyword)) {
            const sym = k.as(value.Keyword).sym;
            if (sym.ns != .nil) {
                try b.append(sym.ns.as(value.Str).bytes());
                try b.byte('/');
            }
            try b.append(sym.name.as(value.Str).bytes());
            return b.slice();
        }
        try printer.strOf(&b, k);
        return b.slice();
    }

    fn sequence(g: *Gen, v: Value, depth: usize) E!void {
        if (v.is(.vector)) {
            const n = coll.vecCount(v);
            try g.b.byte('[');
            if (n == 0) return g.b.append(if (g.pretty) " ]" else "]");
            if (g.pretty) try g.b.byte(' ');
            var k: u32 = 0;
            while (k < n) : (k += 1) {
                if (k > 0) try g.b.append(if (g.pretty) ", " else ",");
                try g.gen(coll.vecNth(v, k), depth + 1);
            }
            return g.b.append(if (g.pretty) " ]" else "]");
        }
        try g.b.byte('[');
        var s = try seq.seq(v);
        if (s == .nil) {
            try g.b.append(if (g.pretty) " ]" else "]");
            return;
        }
        if (g.pretty) try g.b.byte(' ');
        var first = true;
        while (s != .nil) : (s = try seq.next(s)) {
            if (!first) try g.b.append(if (g.pretty) ", " else ",");
            first = false;
            try g.gen(try seq.first(s), depth + 1);
        }
        try g.b.append(if (g.pretty) " ]" else "]");
    }

    fn field(g: *Gen, k0: Value, v: Value, first: bool, depth: usize) E!void {
        if (!first) try g.b.byte(',');
        if (g.pretty) try g.indent();
        const k = if (g.key_fn != .nil) try eval.call(g.key_fn, &.{k0}) else k0;
        try g.named(k);
        try g.b.append(if (g.pretty) " : " else ":");
        try g.gen(v, depth + 1);
    }

    fn map(g: *Gen, v: Value, depth: usize) E!void {
        try g.b.byte('{');
        if ((v.is(.array_map) and v.as(value.ArrayMap).len == 0) or (v.is(.shape_map) and v.as(value.ShapeMap).shape.len == 0) or (!v.is(.array_map) and !v.is(.shape_map) and try seq.seq(v) == .nil)) {
            try g.b.append(if (g.pretty) " }" else "}");
            return;
        }
        g.nesting += 1;
        if (v.is(.array_map)) {
            const kvs = v.as(value.ArrayMap).kvs();
            var k: usize = 0;
            while (k < kvs.len) : (k += 2) try g.field(kvs[k], kvs[k + 1], k == 0, depth);
        } else if (v.is(.shape_map)) {
            const m = v.as(value.ShapeMap);
            const ks = m.shape.keys();
            const vs = m.vals();
            for (ks, vs, 0..) |k, x, idx| try g.field(k, x, idx == 0, depth);
        } else {
            var s = try seq.seq(v);
            var first = true;
            while (s != .nil) : (s = try seq.next(s)) {
                const e = try seq.first(s);
                try g.field(coll.vecNth(e, 0), coll.vecNth(e, 1), first, depth);
                first = false;
            }
        }
        g.nesting -= 1;
        if (g.pretty) try g.indent();
        try g.b.byte('}');
    }

    /// A key or keyword, quoted, as cheshire names it.
    fn named(g: *Gen, k: Value) E!void {
        if (k.is(.keyword)) {
            const sym = k.as(value.Keyword).sym;
            if (sym.ns == .nil) return g.quoted(sym.name.as(value.Str).bytes());
        }
        return g.quoted(try g.name(k));
    }

    fn gen(g: *Gen, v: Value, depth: usize) E!void {
        if (depth > max_depth) return err.throwf(.JsonGenerationException, "Document nesting depth ({d}) exceeds the maximum allowed ({d}, from `StreamWriteConstraints.getMaxNestingDepth()`)", .{ depth, max_depth });
        switch (v) {
            .nil => return g.b.append("null"),
            .true => return g.b.append("true"),
            .false => return g.b.append("false"),
            else => {},
        }
        if (v.isChar()) {
            var buf: [4]u8 = undefined;
            return g.quoted(buf[0..str.encodeChar(v.char(), &buf)]);
        }
        if (num.isNumber(v)) {
            if (v.is(.double)) {
                const d = v.as(value.Double).v;
                if (std.math.isNan(d)) return g.b.append("\"NaN\"");
                if (std.math.isInf(d)) return g.b.append(if (d > 0) "\"Infinity\"" else "\"-Infinity\"");
                return printer.javaDouble(&g.b, d);
            }
            if (v.is(.ratio)) return printer.javaDouble(&g.b, try num.toDouble(v));
            return printer.strOf(&g.b, v);
        }
        const t = v.tag() orelse return g.other(v, depth);
        switch (t) {
            .string => return g.quoted(str.bytesOf(v)),
            .keyword => return g.named(v),
            .symbol => return g.quoted(try g.name(v)),
            .array_map, .shape_map, .hash_map, .sorted_map => return g.map(v, depth),
            .vector, .map_entry, .list, .cons, .lazy_seq, .chunked_cons, .arr_seq, .vec_seq, .str_seq, .range, .iter_seq, .hash_set, .sorted_set => return g.sequence(v, depth),
            .array => {
                const a = v.as(value.Array);
                if (a.kind == 2) {
                    // byte[]: base64, as Jackson writes binary.
                    const raw = a.bytes();
                    const enc = std.base64.standard.Encoder;
                    const out = try heap.bytes(enc.calcSize(raw.len) + 1);
                    try g.b.byte('"');
                    try g.b.append(enc.encode(out[0..enc.calcSize(raw.len)], raw));
                    return g.b.byte('"');
                }
                return g.other(v, depth);
            },
            .record => if (v.as(value.Record).class.record) return g.map(v, depth),
            else => {},
        }
        return g.other(v, depth);
    }

    /// The fallback turns v into a value JSON has a form for, or throws.
    fn other(g: *Gen, v: Value, depth: usize) E!void {
        return g.gen(try eval.call(g.fallback, &.{v}), depth);
    }
};

/// (json-generate* x pretty escape-non-ascii key-fn fallback): x as JSON.
fn jsonGenerate(args: []Value) E!Value {
    try arity(args, 5, 5, "json-generate*");
    var g = Gen{ .pretty = args[1].truthy(), .ascii = args[2].truthy(), .key_fn = args[3], .fallback = args[4] };
    try g.gen(args[0], 0);
    return str.fromBytes(g.b.slice());
}

pub const entries = [_]Entry{
    .{ .name = "json-parse*", .f = jsonParseAt, .internal = true },
    .{ .name = "json-parse1*", .f = jsonParse, .internal = true },
    .{ .name = "json-generate*", .f = jsonGenerate, .internal = true },
};
