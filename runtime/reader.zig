//! The reader: Clojure source text to forms, as bb's reader (edamame)
//! reads it: reader conditionals take :bb then :clj, syntax quote resolves
//! symbols in the current namespace, #() becomes fn*.
//! Nesting is bounded by limits.reader_depth_max; deeper is a reader error.
//! Estimate: one pass over the bytes, a symbol intern per token; about
//! 50 MB/s, so a 1,400-line namespace reads in about 1 ms.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const str = @import("str.zig");
const ns = @import("ns.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const rt = @import("rt.zig");
const limits = @import("limits.zig");
const trace = @import("trace");
const Value = value.Value;
const E = err.Error;

pub var gensym_counter: u64 = 100;

pub const Reader = struct {
    src: []const u8,
    pos: usize = 0,
    depth: u32 = 0,
    /// Arg symbols of the #() being read: index 0 is %&, 1..20 are %n.
    fn_args: ?*[21]Value = null,
    /// Gensyms of the syntax quote being read (x# to one symbol).
    gensyms: ?*ns.SymTable = null,
    line: u32 = 1,
    /// Tag each non-empty list with {:line :column}, as the reader that
    /// loads code does (read-string does not).
    locs: bool = false,
    /// Features #? matches besides bb, clj and default (read's :features).
    extra_features: Value = .nil,
    /// clojure.edn's reader: tags resolve through tag_readers and
    /// default_reader only, never *data-readers*.
    edn: bool = false,
    /// A map of tag symbol to fn (read's and edn's :readers).
    tag_readers: Value = .nil,
    /// clojure.edn's :default, called with the tag and the form.
    default_reader: Value = .nil,
    /// Inside a #? branch that is not taken: tagged literals read as their
    /// form, unresolved, as Clojure's *suppress-read* (a :cljs #js).
    suppress: u32 = 0,

    /// Where locate last stopped: a position, its line and that line's start.
    loc_pos: usize = 0,
    loc_line_start: usize = 0,

    /// The 1-based line and column of pos; pos never moves backwards
    /// between calls, so the scan is linear over the whole source.
    fn locate(self: *Reader, pos: usize) struct { line: u32, col: u32 } {
        std.debug.assert(pos >= self.loc_pos);
        while (self.loc_pos < pos) : (self.loc_pos += 1) {
            if (self.src[self.loc_pos] == '\n') {
                self.line += 1;
                self.loc_line_start = self.loc_pos + 1;
            }
        }
        return .{ .line = self.line, .col = @intCast(pos - self.loc_line_start + 1) };
    }

    /// A tagged literal's value: :readers, then #inst and #uuid, then
    /// *data-readers*, then the default reader; else an error, as in bb.
    fn tagged(self: *Reader, tag: Value, form: Value) E!Value {
        const eval = @import("eval.zig");
        if (self.tag_readers != .nil) {
            if (try coll.mapFind(self.tag_readers, tag)) |f| return eval.call(f.*, &.{form});
        }
        if (tag.is(.symbol) and ns.symNs(tag) == null) {
            if (try @import("lib_host.zig").readTagged(ns.symName(tag), form)) |v| return v;
        }
        if (!self.edn) {
            const dr = try eval.deref(rt.data_readers_var);
            if (dr != .nil and coll.isMap(dr)) {
                if (try coll.mapFind(dr, tag)) |f| return eval.call(f.*, &.{form});
            }
        }
        const dflt = if (self.edn) self.default_reader else try eval.deref(rt.default_reader_var);
        if (dflt != .nil) return eval.call(dflt, &.{ tag, form });
        if (self.suppress > 0) return form;
        const name = if (tag.is(.symbol)) ns.symName(tag) else "?";
        if (self.edn) return err.throwf(.RuntimeException, "No reader function for tag {s}", .{name});
        return err.throwf(.Exception, "No reader function for tag {s}", .{name});
    }

    fn fail(self: *Reader, comptime fmt: []const u8, args: anytype) E {
        _ = self;
        return err.exInfo(fmt, args, .nil);
    }

    fn peek(self: *Reader) ?u8 {
        if (self.pos >= self.src.len) return null;
        return self.src[self.pos];
    }

    fn skipWs(self: *Reader) void {
        while (self.pos < self.src.len) {
            const c = self.src[self.pos];
            if (c == ';') {
                while (self.pos < self.src.len and self.src[self.pos] != '\n') self.pos += 1;
            } else if (c == ' ' or c == '\t' or c == '\n' or c == '\r' or c == ',' or c == 0x0c) {
                self.pos += 1;
            } else return;
        }
    }

    /// The next form, or null at end of input.
    pub fn read(self: *Reader) E!?Value {
        const z = trace.zone(@src(), "read");
        defer z.end();
        if (self.pos == 0 and std.mem.startsWith(u8, self.src, "#!")) {
            while (self.pos < self.src.len and self.src[self.pos] != '\n') self.pos += 1;
        }
        while (true) {
            self.skipWs();
            if (self.pos >= self.src.len) return null;
            const r = try self.readOne();
            if (r) |v| return v;
        }
    }

    fn readForm(self: *Reader) E!Value {
        while (true) {
            self.skipWs();
            if (self.pos >= self.src.len) return self.fail("EOF while reading", .{});
            if (try self.readOne()) |v| return v;
        }
    }

    /// One form, or null for a form that reads as nothing (#_, #? miss).
    fn readOne(self: *Reader) E!?Value {
        self.depth += 1;
        defer self.depth -= 1;
        if (self.depth > limits.reader_depth_max) return self.fail("Reader nesting too deep (limits.reader_depth_max)", .{});
        const c = self.src[self.pos];
        switch (c) {
            '(' => {
                const start = self.pos;
                self.pos += 1;
                if (!self.locs) return try coll.listFrom(try self.readDelimited(')'));
                const at = self.locate(start);
                const items = try self.readDelimited(')');
                const l = try coll.listFrom(items);
                if (items.len > 0 and l.is(.list)) {
                    const list = l.as(value.List);
                    list.meta = try coll.mapFromKvs(&.{ try ns.kw("line"), Value.makeFix(at.line), try ns.kw("column"), Value.makeFix(at.col) }, false);
                    @import("gc.zig").writeBarrier(@intFromPtr(list));
                }
                return l;
            },
            '[' => {
                self.pos += 1;
                return try coll.vectorFrom(try self.readDelimited(']'));
            },
            '{' => {
                self.pos += 1;
                return try self.readMap();
            },
            ')', ']', '}' => {
                self.pos += 1;
                return self.fail("Unmatched delimiter: {c}", .{c});
            },
            '"' => return try self.readString(),
            '\\' => return try self.readChar(),
            '\'' => {
                self.pos += 1;
                return try self.wrap("quote", try self.readForm());
            },
            '@' => {
                self.pos += 1;
                return try self.wrapQ("clojure.core", "deref", try self.readForm());
            },
            '^' => {
                self.pos += 1;
                const m = try self.readMeta();
                const x = try self.readForm();
                return try rt.varyMeta(x, m);
            },
            '`' => {
                self.pos += 1;
                var table = ns.SymTable{};
                const saved = self.gensyms;
                self.gensyms = &table;
                defer self.gensyms = saved;
                return try self.syntaxQuote(try self.readForm());
            },
            '~' => {
                self.pos += 1;
                if (self.peek() == '@') {
                    self.pos += 1;
                    return try self.wrapQ("clojure.core", "unquote-splicing", try self.readForm());
                }
                return try self.wrapQ("clojure.core", "unquote", try self.readForm());
            },
            '#' => return try self.readDispatch(),
            else => return try self.readToken(),
        }
    }

    fn wrap(self: *Reader, name: []const u8, x: Value) E!Value {
        _ = self;
        return coll.listFrom(&.{ try ns.sym(name), x });
    }

    fn wrapQ(self: *Reader, nsn: []const u8, name: []const u8, x: Value) E!Value {
        _ = self;
        return coll.listFrom(&.{ Value.fromObj(try ns.intern(nsn, name)), x });
    }

    fn readDelimited(self: *Reader, close: u8) E![]Value {
        var buf = Buf{};
        while (true) {
            self.skipWs();
            if (self.pos >= self.src.len) return self.fail("EOF while reading, expected {c}", .{close});
            if (self.src[self.pos] == close) {
                self.pos += 1;
                return buf.slice();
            }
            if (try self.readOne()) |v| {
                if (v.is(.reduced) and v.obj().aux == 1) {
                    for (try rt.seqToSlice(v.as(value.Reduced).val)) |x| try buf.push(x);
                } else try buf.push(v);
            }
        }
    }

    fn readMap(self: *Reader) E!Value {
        const kvs = try self.readDelimited('}');
        if (kvs.len % 2 != 0) return self.fail("The map literal starting with {s} contains {d} form(s). Map literals must contain an even number of forms.", .{ "{", kvs.len });
        try checkDuplicates(kvs, 2);
        return coll.mapFromKvs(kvs, kvs.len > 16);
    }

    fn readMeta(self: *Reader) E!Value {
        const m = try self.readForm();
        if (m.is(.keyword)) return coll.mapFromKvs(&.{ m, .true }, false);
        if (m.is(.symbol) or m.is(.string) or m.is(.vector)) return coll.mapFromKvs(&.{ try ns.kw("tag"), m }, false);
        if (coll.isMap(m)) return m;
        return self.fail("Metadata must be Symbol,Keyword,String or Map", .{});
    }

    fn readString(self: *Reader) E!Value {
        self.pos += 1;
        var b = str.Builder{};
        while (true) {
            const j = @import("simd.zig").nextQuoteOrBackslash(self.src, self.pos);
            if (j > self.pos) {
                try b.raw(self.src[self.pos..j]);
                self.pos = j;
            }
            if (self.pos >= self.src.len) return self.fail("EOF while reading string", .{});
            const c = self.src[self.pos];
            self.pos += 1;
            if (c == '"') break;
            if (self.pos >= self.src.len) return self.fail("EOF while reading string", .{});
            const e = self.src[self.pos];
            self.pos += 1;
            switch (e) {
                'n' => try b.byte('\n'),
                't' => try b.byte('\t'),
                'r' => try b.byte('\r'),
                'b' => try b.byte(8),
                'f' => try b.byte(12),
                '"' => try b.byte('"'),
                '\\' => try b.byte('\\'),
                'u' => {
                    if (self.pos + 4 > self.src.len) return self.fail("Invalid unicode escape", .{});
                    const cp = std.fmt.parseInt(u21, self.src[self.pos .. self.pos + 4], 16) catch return self.fail("Invalid unicode escape: \\u{s}", .{self.src[self.pos .. self.pos + 4]});
                    self.pos += 4;
                    // A surrogate pair written as two escapes is one code point.
                    if (cp >= 0xD800 and cp <= 0xDBFF and self.pos + 6 <= self.src.len and self.src[self.pos] == '\\' and self.src[self.pos + 1] == 'u') {
                        const lo = std.fmt.parseInt(u21, self.src[self.pos + 2 .. self.pos + 6], 16) catch 0;
                        if (lo >= 0xDC00 and lo <= 0xDFFF) {
                            self.pos += 6;
                            try b.char(0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00));
                            continue;
                        }
                    }
                    try b.char(cp);
                },
                '0'...'7' => {
                    var n: u21 = e - '0';
                    var k: u32 = 1;
                    while (k < 3 and self.pos < self.src.len and self.src[self.pos] >= '0' and self.src[self.pos] <= '7') : (k += 1) {
                        n = n * 8 + (self.src[self.pos] - '0');
                        self.pos += 1;
                    }
                    try b.char(n);
                },
                else => return self.fail("Unsupported escape character: \\{c}", .{e}),
            }
        }
        return b.toValue();
    }

    fn tokenEnd(self: *Reader, start: usize) usize {
        var i = start;
        while (i < self.src.len and !isDelim(self.src[i])) i += 1;
        return i;
    }

    fn readChar(self: *Reader) E!Value {
        self.pos += 1;
        if (self.pos >= self.src.len) return self.fail("EOF while reading character", .{});
        const start = self.pos;
        const n = std.unicode.utf8ByteSequenceLength(self.src[start]) catch 1;
        var end = start + n;
        // A character's token ends where Clojure's does: at a delimiter or
        // a terminating macro character, so \~\( is two characters.
        while (end < self.src.len and !isDelim(self.src[end]) and !isCharEnd(self.src[end])) end += 1;
        self.pos = end;
        const t = self.src[start..end];
        if (t.len == n) {
            const cp = std.unicode.utf8Decode(t) catch t[0];
            return Value.makeChar(cp);
        }
        const names = [_]struct { []const u8, u21 }{
            .{ "space", ' ' },   .{ "newline", '\n' }, .{ "tab", '\t' },
            .{ "return", '\r' }, .{ "backspace", 8 },  .{ "formfeed", 12 },
        };
        for (names) |p| if (std.mem.eql(u8, t, p[0])) return Value.makeChar(p[1]);
        if (t[0] == 'u' and t.len == 5) {
            const cp = std.fmt.parseInt(u21, t[1..], 16) catch return self.fail("Invalid unicode character: \\{s}", .{t});
            return Value.makeChar(cp);
        }
        if (t[0] == 'o' and t.len <= 4) {
            const cp = std.fmt.parseInt(u21, t[1..], 8) catch return self.fail("Invalid octal escape sequence: \\{s}", .{t});
            return Value.makeChar(cp);
        }
        return self.fail("Unsupported character: \\{s}", .{t});
    }

    fn readToken(self: *Reader) E!Value {
        const start = self.pos;
        self.pos = self.tokenEnd(start);
        const t = self.src[start..self.pos];
        if (t.len == 0) {
            self.pos += 1;
            return self.fail("Invalid token", .{});
        }
        const c = t[0];
        if (std.ascii.isDigit(c) or ((c == '-' or c == '+') and t.len > 1 and std.ascii.isDigit(t[1]))) {
            return parseNumber(t) catch self.fail("Invalid number: {s}", .{t});
        }
        if (c == ':') return self.readKeyword(t);
        if (std.mem.eql(u8, t, "nil")) return .nil;
        if (std.mem.eql(u8, t, "true")) return .true;
        if (std.mem.eql(u8, t, "false")) return .false;
        if (self.fn_args) |args| {
            if (t[0] == '%') return self.fnArg(args, t);
        }
        if (!validSymbol(t)) return self.fail("Invalid symbol: {s}", .{t});
        return ns.symbolFromText(t);
    }

    /// tools.reader's rule: ns/name with neither part empty and no slash in
    /// the name, except the name / itself (clojure.core//).
    fn validSymbol(t: []const u8) bool {
        const i = std.mem.indexOfScalar(u8, t, '/') orelse return true;
        if (std.mem.eql(u8, t, "/")) return true;
        if (i == 0) return false;
        const name = t[i + 1 ..];
        if (name.len == 0) return false;
        if (t[i - 1] == ':') return false;
        return std.mem.eql(u8, name, "/") or std.mem.indexOfScalar(u8, name, '/') == null;
    }

    fn fnArg(self: *Reader, args: *[21]Value, t: []const u8) E!Value {
        var idx: usize = 1;
        if (t.len > 1) {
            if (std.mem.eql(u8, t, "%&")) {
                idx = 0;
            } else {
                idx = std.fmt.parseInt(usize, t[1..], 10) catch return ns.symbolFromText(t);
                if (idx < 1 or idx > 20) return self.fail("arg literal must be %, %& or %integer", .{});
            }
        }
        if (args[idx] == .nil) {
            // SCI's names, %1# and %&#: #() cannot nest, so they never clash.
            var buf: [64]u8 = undefined;
            const name = if (idx == 0)
                std.fmt.bufPrint(&buf, "%&#", .{}) catch unreachable
            else
                std.fmt.bufPrint(&buf, "%{d}#", .{idx}) catch unreachable;
            args[idx] = try ns.sym(name);
        }
        return args[idx];
    }

    fn readKeyword(self: *Reader, t: []const u8) E!Value {
        if (t.len >= 2 and t[1] == ':') {
            const body = t[2..];
            if (std.mem.indexOfScalar(u8, body, '/')) |i| {
                const alias = try ns.intern(null, body[0..i]);
                const target = ns.resolveNs(rt.currentNs(), alias) orelse return self.fail("Invalid keyword: {s}.", .{t});
                return ns.keywordSym(try ns.intern(ns.nsName(target), body[i + 1 ..]));
            }
            return ns.keywordSym(try ns.intern(ns.nsName(rt.currentNs()), body));
        }
        if (t.len == 1) return self.fail("Invalid token: :", .{});
        if (!validSymbol(t[1..])) return self.fail("Invalid keyword: {s}.", .{t});
        return ns.kw(t[1..]);
    }

    fn readDispatch(self: *Reader) E!?Value {
        self.pos += 1;
        if (self.pos >= self.src.len) return self.fail("EOF while reading dispatch", .{});
        const c = self.src[self.pos];
        // clojure.edn reads only data: Clojure's EdnReader has no #', #",
        // #(, #?, #= or #! (code, not data).
        if (self.edn) switch (c) {
            '\'', '"', '(', '?', '=', '!' => return err.throwf(.RuntimeException, "No dispatch macro for: {c}", .{c}),
            else => {},
        };
        switch (c) {
            '{' => {
                self.pos += 1;
                const items = try self.readDelimited('}');
                try checkDuplicates(items, 1);
                return try coll.setFrom(items);
            },
            '_' => {
                self.pos += 1;
                _ = try self.readForm();
                return null;
            },
            // A comment to the end of the line, on any line, as Clojure's
            // reader takes it: a script that starts with a shebang, written
            // after another (a stub made of #!bb and a .bb file), runs.
            '!' => {
                while (self.pos < self.src.len and self.src[self.pos] != '\n') self.pos += 1;
                return null;
            },
            '\'' => {
                self.pos += 1;
                return try self.wrap("var", try self.readForm());
            },
            '"' => {
                const s = try self.readRegexSource();
                return try rt.makeRegex(s);
            },
            '(' => return try self.readFnLiteral(),
            '?' => return try self.readConditional(),
            ':' => return try self.readNsMap(),
            '#' => {
                self.pos += 1;
                const start = self.pos;
                self.pos = self.tokenEnd(start);
                const t = self.src[start..self.pos];
                if (std.mem.eql(u8, t, "Inf")) return try num.makeDouble(std.math.inf(f64));
                if (std.mem.eql(u8, t, "-Inf")) return try num.makeDouble(-std.math.inf(f64));
                if (std.mem.eql(u8, t, "NaN")) return try num.makeDouble(std.math.nan(f64));
                return self.fail("Unknown symbolic value: {s}", .{t});
            },
            '^' => {
                self.pos += 1;
                const m = try self.readMeta();
                return try rt.varyMeta(try self.readForm(), m);
            },
            '=' => {
                // #=: read-time eval, unless *read-eval* is false.
                const v = ns.lookup(ns.core, try ns.intern(null, "*read-eval*")) orelse return self.fail("No dispatch macro for: =", .{});
                if (self.edn or !(try @import("eval.zig").deref(v.as(value.Var))).truthy()) return self.fail("EvalReader not allowed when *read-eval* is false.", .{});
                return try @import("analyze.zig").evalForm(try self.readForm());
            },
            else => {
                // A tagged literal: #inst, #uuid or a user tag, read as its form.
                const tag_ = try self.readForm();
                const form = try self.readForm();
                return try self.tagged(tag_, form);
            },
        }
    }

    fn readRegexSource(self: *Reader) E!Value {
        self.pos += 1;
        const start = self.pos;
        while (self.pos < self.src.len and self.src[self.pos] != '"') {
            if (self.src[self.pos] == '\\') self.pos += 1;
            self.pos += 1;
        }
        if (self.pos >= self.src.len) return self.fail("EOF while reading regex", .{});
        const s = self.src[start..self.pos];
        self.pos += 1;
        return str.fromBytes(s);
    }

    fn readFnLiteral(self: *Reader) E!Value {
        if (self.fn_args != null) return self.fail("Nested #()s are not allowed", .{});
        self.pos += 1;
        var args: [21]Value = @splat(.nil);
        self.fn_args = &args;
        defer self.fn_args = null;
        const body = try coll.listFrom(try self.readDelimited(')'));
        var params = Buf{};
        var max: usize = 0;
        for (1..21) |i| if (args[i] != .nil) {
            max = i;
        };
        for (1..max + 1) |i| {
            if (args[i] == .nil) {
                var buf: [64]u8 = undefined;
                args[i] = try ns.sym(std.fmt.bufPrint(&buf, "%{d}#", .{i}) catch unreachable);
            }
            try params.push(args[i]);
        }
        if (args[0] != .nil) {
            try params.push(try ns.sym("&"));
            try params.push(args[0]);
        }
        return coll.listFrom(&.{ try ns.sym("fn*"), try coll.vectorFrom(params.slice()), body });
    }

    fn readConditional(self: *Reader) E!?Value {
        self.pos += 1;
        var splice = false;
        if (self.peek() == '@') {
            splice = true;
            self.pos += 1;
        }
        self.skipWs();
        if (self.peek() != '(') return self.fail("read-cond body must be a list", .{});
        self.pos += 1;
        // Feature and form pairs, read one at a time so that only the form
        // taken resolves its tags; the others read suppressed.
        var chosen: ?Value = null;
        var pairs: u32 = 0;
        while (pairs < limits.reader_cond_pairs_max) : (pairs += 1) {
            self.skipWs();
            if (self.pos >= self.src.len) return self.fail("EOF while reading, expected )", .{});
            if (self.src[self.pos] == ')') {
                self.pos += 1;
                break;
            }
            const k = try self.readForm();
            if (!k.is(.keyword)) return self.fail("Feature should be a keyword", .{});
            self.skipWs();
            if (self.pos < self.src.len and self.src[self.pos] == ')') return self.fail("read-cond requires an even number of forms", .{});
            if (chosen == null and try self.featureHit(k)) {
                chosen = try self.readForm();
            } else {
                self.suppress += 1;
                defer self.suppress -= 1;
                _ = try self.readForm();
            }
        } else return self.fail("read-cond has more than {d} branches", .{limits.reader_cond_pairs_max});
        const v = chosen orelse return null;
        if (splice) return try rt.markSplice(v);
        return v;
    }

    /// Whether #? takes feature K: bb, clj, default, or one of read's :features.
    fn featureHit(self: *Reader, k: Value) E!bool {
        const features = [_][]const u8{ "bb", "clj", "default" };
        const name = ns.symName(Value.fromObj(k.as(value.Keyword).sym));
        for (features) |f| if (std.mem.eql(u8, name, f)) return true;
        if (self.extra_features == .nil) return false;
        var s = try @import("seq.zig").seq(self.extra_features);
        var n: u32 = 0;
        while (s != .nil and n < 1024) : (n += 1) {
            if (try @import("seq.zig").first(s) == k) return true;
            s = try @import("seq.zig").next(s);
        }
        return false;
    }

    fn readNsMap(self: *Reader) E!Value {
        self.pos += 1;
        var nsname: []const u8 = undefined;
        if (self.peek() == ':') {
            self.pos += 1;
            const start = self.pos;
            self.pos = self.tokenEnd(start);
            if (self.pos == start) {
                nsname = ns.nsName(rt.currentNs());
            } else {
                const alias = try ns.intern(null, self.src[start..self.pos]);
                const target = ns.resolveNs(rt.currentNs(), alias) orelse return self.fail("Unknown auto-resolved namespace alias", .{});
                nsname = ns.nsName(target);
            }
        } else {
            const start = self.pos;
            self.pos = self.tokenEnd(start);
            nsname = self.src[start..self.pos];
        }
        self.skipWs();
        if (self.peek() != '{') return self.fail("Namespaced map must specify a map", .{});
        self.pos += 1;
        const kvs = try self.readDelimited('}');
        if (kvs.len % 2 != 0) return self.fail("Namespaced map literal must contain an even number of forms", .{});
        var i: usize = 0;
        while (i < kvs.len) : (i += 2) {
            const k = kvs[i];
            if (k.is(.keyword) or k.is(.symbol)) {
                const s = if (k.is(.keyword)) k.as(value.Keyword).sym else k.as(value.Symbol);
                const kn = ns.symNs(Value.fromObj(s));
                const name = ns.symName(Value.fromObj(s));
                var qs: *value.Symbol = s;
                if (kn == null) {
                    qs = try ns.intern(nsname, name);
                } else if (std.mem.eql(u8, kn.?, "_")) {
                    qs = try ns.intern(null, name);
                }
                kvs[i] = if (k.is(.keyword)) try ns.keywordSym(qs) else Value.fromObj(qs);
                @import("gc.zig").writeBarrier(@intFromPtr(kvs.ptr));
            }
        }
        return coll.mapFromKvs(kvs, kvs.len > 16);
    }

    // ------------------------------------------------------------ syntax quote

    fn syntaxQuote(self: *Reader, form: Value) E!Value {
        self.depth += 1;
        defer self.depth -= 1;
        if (self.depth > limits.reader_depth_max) return self.fail("Syntax quote nesting too deep", .{});
        if (form.is(.symbol)) return self.wrap("quote", try self.resolveSyntaxSym(form));
        if (rt.isUnquote(form, "unquote")) return rt.second(form);
        if (rt.isUnquote(form, "unquote-splicing")) return self.fail("unquote-splicing not in list", .{});
        if (form.is(.vector)) {
            const inner = try self.sqList(try rt.seqToSlice(form));
            return coll.listFrom(&.{ try q("apply"), try q("vector"), inner });
        }
        if (coll.isMap(form)) {
            const kvs = try coll.mapKvs(form);
            const inner = try self.sqList(kvs);
            return coll.listFrom(&.{ try q("apply"), try q("hash-map"), inner });
        }
        if (form.is(.hash_set)) {
            const inner = try self.sqList(try rt.seqToSlice(form));
            return coll.listFrom(&.{ try q("apply"), try q("hash-set"), inner });
        }
        if (form.is(.list) or form.is(.cons)) {
            const items = try rt.seqToSlice(form);
            if (items.len == 0) return coll.listFrom(&.{try q("list")});
            return coll.listFrom(&.{ try q("seq"), try self.sqList(items) });
        }
        if (form.is(.keyword) or form.is(.string) or num.isNumber(form) or form.isChar() or form == .nil or form == .true or form == .false) return form;
        return self.wrap("quote", form);
    }

    fn sqList(self: *Reader, items: []const Value) E!Value {
        var parts = Buf{};
        try parts.push(try q("concat"));
        for (items) |x| {
            if (rt.isUnquote(x, "unquote")) {
                try parts.push(try coll.listFrom(&.{ try q("list"), try rt.second(x) }));
            } else if (rt.isUnquote(x, "unquote-splicing")) {
                try parts.push(try rt.second(x));
            } else {
                try parts.push(try coll.listFrom(&.{ try q("list"), try self.syntaxQuote(x) }));
            }
        }
        return coll.listFrom(parts.slice());
    }

    fn resolveSyntaxSym(self: *Reader, form: Value) E!Value {
        const s = form.as(value.Symbol);
        const name = ns.symName(form);
        if (s.ns == .nil and name.len > 1 and name[name.len - 1] == '#') {
            const table = self.gensyms.?;
            if (table.get(s)) |g| return g;
            var buf: [256]u8 = undefined;
            gensym_counter += 1;
            const g = try ns.sym(std.fmt.bufPrint(&buf, "{s}__{d}__auto__", .{ name[0 .. name.len - 1], gensym_counter }) catch return self.fail("gensym name too long", .{}));
            try table.put(s, g);
            return g;
        }
        return rt.syntaxQuoteSymbol(form);
    }
};

fn q(name: []const u8) E!Value {
    return Value.fromObj(try ns.intern("clojure.core", name));
}

fn checkDuplicates(items: []const Value, stride: usize) E!void {
    var i: usize = 0;
    while (i < items.len) : (i += stride) {
        var j = i + stride;
        while (j < items.len) : (j += stride) {
            if (try @import("eq.zig").equiv(items[i], items[j])) {
                var b = str.Builder{};
                try @import("printer.zig").prStr(&b, items[i], true);
                return err.throwf(.IllegalArgumentException, "Duplicate key: {s}", .{b.slice()});
            }
        }
    }
}

/// Terminating macro characters that are not delimiters: they end a
/// character literal's token, as in Clojure's reader.
fn isCharEnd(c: u8) bool {
    return switch (c) {
        '\\', '@', '^', '`', '~' => true,
        else => false,
    };
}

pub fn isDelim(c: u8) bool {
    return switch (c) {
        ' ', '\t', '\n', '\r', ',', '(', ')', '[', ']', '{', '}', '"', ';', 0x0c => true,
        else => false,
    };
}

/// A growable array of values on the heap, for the reader's collections.
pub const Buf = struct {
    items: [*]Value = undefined,
    len: usize = 0,
    cap: usize = 0,
    pub fn push(self: *Buf, v: Value) E!void {
        if (self.len == self.cap) {
            const ncap = @max(8, self.cap * 2);
            const p: [*]Value = @ptrCast(@alignCast(try heap.bytes(ncap * 8)));
            if (self.len > 0) @memcpy(p[0..self.len], self.items[0..self.len]);
            self.items = p;
            self.cap = ncap;
        }
        self.items[self.len] = v;
        @import("gc.zig").writeBarrier(@intFromPtr(self.items));
        self.len += 1;
    }
    pub fn slice(self: *Buf) []Value {
        if (self.cap == 0) return &.{};
        return self.items[0..self.len];
    }
};

/// A number token: long, bigint (N or too large), double, bigdec (M),
/// ratio, hex, octal and radix forms.
pub fn parseNumber(t0: []const u8) !Value {
    var t = t0;
    var neg = false;
    if (t[0] == '-' or t[0] == '+') {
        neg = t[0] == '-';
        t = t[1..];
    }
    if (std.mem.indexOfScalar(u8, t, '/')) |i| {
        const n = try std.fmt.parseInt(i128, t[0..i], 10);
        const d = try std.fmt.parseInt(i128, t[i + 1 ..], 10);
        return num.makeRatio(if (neg) -n else n, d);
    }
    const is_float = std.mem.indexOfAny(u8, t, ".eE") != null and !(t.len > 1 and t[0] == '0' and (t[1] == 'x' or t[1] == 'X'));
    if (t[t.len - 1] == 'M') {
        const d = try std.fmt.parseFloat(f64, t[0 .. t.len - 1]);
        const text = try str.fromBytes(if (t0[0] == '+') t0[1 .. t0.len - 1] else t0[0 .. t0.len - 1]);
        const o = try heap.alloc(value.BigDec, 0);
        o.v = if (neg) -d else d;
        o.text = text;
        return Value.fromObj(o);
    }
    if (is_float) {
        const d = try std.fmt.parseFloat(f64, t);
        return num.makeDouble(if (neg) -d else d);
    }
    var big = false;
    if (t[t.len - 1] == 'N') {
        big = true;
        t = t[0 .. t.len - 1];
    }
    var radix: u8 = 10;
    if (t.len > 2 and t[0] == '0' and (t[1] == 'x' or t[1] == 'X')) {
        radix = 16;
        t = t[2..];
    } else if (std.mem.indexOfAny(u8, t, "rR")) |i| {
        radix = try std.fmt.parseInt(u8, t[0..i], 10);
        if (radix < 2 or radix > 36) return error.InvalidRadix;
        t = t[i + 1 ..];
    } else if (t.len > 1 and t[0] == '0') {
        radix = 8;
        t = t[1..];
    }
    const mag = try std.fmt.parseInt(i128, t, radix);
    const v = if (neg) -mag else mag;
    if (big or v < std.math.minInt(i64) or v > std.math.maxInt(i64)) return num.makeBig(v);
    return num.makeLong(@intCast(v));
}
