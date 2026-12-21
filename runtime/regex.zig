//! Regex: java.util.regex semantics on our pure-Zig regex engine
//! (runtime/regex_engine.zig). Find, split and replace follow Matcher's rules
//! for empty matches. Offsets inside are UTF-8 bytes; Java's UTF-16 indexes
//! appear only where a script reads them (.start, .end).
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const limits = @import("limits.zig");
const builtins = @import("builtins.zig");
const engine = @import("regex_engine");
const Entry = builtins.Entry;
const arity = builtins.arity;
const Value = value.Value;
const Regex = value.Regex;
const E = err.Error;
const B = str.Builder;

const raw = @import("raw.zig");
const reg_alloc = raw.smp;

const unset: usize = engine.unset;

/// java.util.regex.Pattern flags.
pub const flag = struct {
    pub const unix_lines: u32 = 1;
    pub const case_insensitive: u32 = 2;
    pub const comments: u32 = 4;
    pub const multiline: u32 = 8;
    pub const literal: u32 = 16;
    pub const dotall: u32 = 32;
    pub const unicode_case: u32 = 64;
    pub const canon_eq: u32 = 128; // accepted, not applied
    pub const unicode_character_class: u32 = 256;
};

/// Patterns compiled into native memory; the core image needs none at save.
pub var compiled_count: u32 = 0;

/// Shared ovector for the active match: read before any Clojure code runs.
var shared_ov: [2 * (limits.regex_groups_max + 1)]usize = undefined;

const Interned = struct { prog: *anyopaque, groups: u32 };
var interned: raw.StringHashMap(Interned) = .empty;

fn release(rx: *Regex) void {
    if (rx.prog) |p| {
        const cp: *engine.Compiled = @ptrCast(@alignCast(p));
        cp.deinit(reg_alloc.stdAlloc());
        reg_alloc.destroy(cp);
    }
    rx.md = null;
    rx.prog = null;
    rx.groups = 0;
    compiled_count -= 1;
}

/// While the core image is dumped (main.zig sets it): the patterns compiled
/// meanwhile, so releaseForImage can give back their memory and the image
/// holds them uncompiled, to compile again on first use.
pub var tracking = false;
var tracked: [1024]*Regex = undefined;
var tracked_len: usize = 0;

pub fn releaseForImage() void {
    for (tracked[0..tracked_len]) |rx| release(rx);
    tracked_len = 0;
}

// ---------------------------------------------------------------- compiling

fn code(rx: *Regex) *const engine.Compiled {
    return @ptrCast(@alignCast(rx.prog.?));
}

fn flagsToOpts(f: u32) engine.CompileOptions {
    return .{
        .unix_lines = (f & flag.unix_lines) != 0,
        .case_insensitive = (f & flag.case_insensitive) != 0,
        .comments = (f & flag.comments) != 0,
        .multiline = (f & flag.multiline) != 0,
        .literal = (f & flag.literal) != 0,
        .dotall = (f & flag.dotall) != 0,
        .unicode_case = (f & flag.unicode_case) != 0,
        .unicode_character_class = (f & flag.unicode_character_class) != 0,
    };
}

/// Compile rx on first use using our pure-Zig regex engine.
pub fn compiled(rx: *Regex) E!void {
    if (rx.prog != null) return;
    // The key: the flags' four bytes, then the source.
    const src = str.bytesOf(rx.src);
    const key: ?[]u8 = if (tracking) null else reg_alloc.alloc(u8, 4 + src.len) catch null;
    if (key) |k| {
        std.mem.writeInt(u32, k[0..4], rx.flags, .little);
        @memcpy(k[4..], src);
        if (interned.get(k)) |e| {
            reg_alloc.free(k);
            rx.prog = e.prog;
            rx.groups = e.groups;
            return;
        }
    }
    errdefer if (key) |k| reg_alloc.free(k);

    var cerr: engine.CompileError = .{ .message = "invalid pattern", .offset = 0 };
    const cp = reg_alloc.create(engine.Compiled) catch return err.outOfMemory();
    errdefer reg_alloc.destroy(cp);
    cp.* = engine.Compiled.compile(reg_alloc.stdAlloc(), src, flagsToOpts(rx.flags), limits.regex_groups_max, &cerr) catch |e| switch (e) {
        error.OutOfMemory => return err.outOfMemory(),
        error.PatternSyntax => return err.throwf(.PatternSyntaxException, "{s} near index {d}\n{s}", .{ cerr.message, cerr.offset, src }),
    };
    const ngroups = cp.groupCount();
    rx.prog = cp;
    compiled_count += 1;
    rx.md = null;
    rx.groups = ngroups;
    if (tracking) {
        if (tracked_len < tracked.len) {
            tracked[tracked_len] = rx;
            tracked_len += 1;
        }
    } else if (key) |k| {
        if (interned.count() < limits.regex_interned_max) {
            interned.put(reg_alloc, k, .{ .prog = cp, .groups = ngroups }) catch reg_alloc.free(k);
        } else reg_alloc.free(k);
    }
}

pub fn regexArg(v: Value, who: []const u8) E!*Regex {
    if (v.is(.regex)) {
        const rx = v.as(Regex);
        try compiled(rx);
        return rx;
    }
    var b = B{};
    try printer.className(&b, v);
    return err.throwf(.ClassCastException, "{s} cannot be cast to java.util.regex.Pattern ({s})", .{ b.slice(), who });
}

fn strArg(v: Value, who: []const u8) E![]const u8 {
    if (v.is(.string)) return str.bytesOf(v);
    if (v == .nil) return err.throwf(.NullPointerException, "{s}: string is nil", .{who});
    var b = B{};
    try printer.className(&b, v);
    return err.throwf(.ClassCastException, "{s} cannot be cast to java.lang.CharSequence", .{b.slice()});
}

pub const Mode = enum { find, full, prefix };

/// Match rx against s from byte offset from. Returns the ovector (pairs of
/// byte offsets, unset groups as maxInt) or null.
pub fn exec(rx: *Regex, s: []const u8, from: usize, mode: Mode, checked: bool) E!?[]usize {
    _ = checked;
    std.debug.assert(rx.prog != null);
    if (from > s.len) return null;
    const emode: engine.MatchMode = switch (mode) {
        .find => .find,
        .full => .full,
        .prefix => .prefix,
    };
    const nslots = 2 * (@as(usize, rx.groups) + 1);
    const ok = code(rx).match(s, from, emode, shared_ov[0..nslots], limits.regex_match_steps_max) catch |e| switch (e) {
        error.MatchLimitExceeded => return err.throwf(.StackOverflowError, "regex match limit (regex_match_steps_max) exceeded", .{}),
        error.OutOfMemory => return err.outOfMemory(),
    };
    if (!ok) return null;
    return shared_ov[0..nslots];
}

/// Where the next find starts after a match [start, end): Java moves past
/// an empty match by one character.
pub fn nextFrom(s: []const u8, start: usize, end: usize) usize {
    if (end != start) return end;
    if (end >= s.len) return end + 1;
    return end + (std.unicode.utf8ByteSequenceLength(s[end]) catch 1);
}

fn group(s: []const u8, ov: []const usize, g: usize) E!Value {
    if (ov[2 * g] == unset) return .nil;
    return str.fromBytes(s[ov[2 * g]..ov[2 * g + 1]]);
}

/// re-groups of a match: the string, or [whole g1 g2 ...] when rx has groups.
pub fn groups(rx: *Regex, s: []const u8, ov: []const usize) E!Value {
    if (rx.groups == 0) return group(s, ov, 0);
    var buf: [limits.regex_groups_max + 1]Value = undefined;
    if (rx.groups + 1 > buf.len) return err.throwf(.IllegalArgumentException, "too many regex groups (regex_groups_max)", .{});
    var g: usize = 0;
    while (g <= rx.groups) : (g += 1) buf[g] = try group(s, ov, g);
    return coll.vectorFrom(buf[0 .. rx.groups + 1]);
}

// ---------------------------------------------------------------- matcher

pub fn makeMatcher(rx: *Regex, s: Value) E!Value {
    const m = try heap.alloc(value.Matcher, 0);
    m.* = .{ .h = .{ .tag = .matcher }, .re = rx, .s = s, .from = 0, .spans = .nil };
    return Value.fromObj(m);
}

fn spansOf(ov: []const usize) E!Value {
    var buf: [2 * (limits.regex_groups_max + 1)]Value = undefined;
    std.debug.assert(ov.len <= buf.len);
    for (ov, 0..) |o, k| buf[k] = if (o == unset) Value.makeFix(-1) else Value.makeFix(@intCast(o));
    return coll.vectorFrom(buf[0..ov.len]);
}

/// Matcher.find, matches or lookingAt: true when it matched.
pub fn matcherRun(m: *value.Matcher, mode: Mode) E!bool {
    const s = str.bytesOf(m.s);
    const from = if (mode == .find) m.from else 0;
    const ov = (try exec(m.re, s, from, mode, false)) orelse {
        m.spans = .nil;
        m.from = s.len + 1;
        return false;
    };
    m.spans = try spansOf(ov);
    @import("gc.zig").writeBarrier(@intFromPtr(m));
    m.from = nextFrom(s, ov[0], ov[1]);
    return true;
}

fn spanAt(m: *value.Matcher, k: usize) isize {
    return coll.vecNth(m.spans, @intCast(k)).fix();
}

fn needMatch(m: *value.Matcher) E!void {
    if (m.spans == .nil) return err.throwf(.IllegalStateException, "No match found", .{});
}

/// Matcher.group(g): the text of group g of the last match, or nil.
pub fn matcherGroup(m: *value.Matcher, g: usize) E!Value {
    try needMatch(m);
    if (g > m.re.groups) return err.throwf(.IndexOutOfBoundsException, "No group {d}", .{g});
    const a = spanAt(m, 2 * g);
    if (a < 0) return .nil;
    return str.fromBytes(str.bytesOf(m.s)[@intCast(a)..@intCast(spanAt(m, 2 * g + 1))]);
}

pub fn matcherGroups(m: *value.Matcher) E!Value {
    try needMatch(m);
    if (m.re.groups == 0) return matcherGroup(m, 0);
    var buf: [limits.regex_groups_max + 1]Value = undefined;
    var g: usize = 0;
    while (g <= m.re.groups) : (g += 1) buf[g] = try matcherGroup(m, g);
    return coll.vectorFrom(buf[0 .. m.re.groups + 1]);
}

/// Matcher.start(g) or end(g) as a UTF-16 index, -1 when the group is unset.
pub fn matcherIndex(m: *value.Matcher, g: usize, end: bool) E!Value {
    try needMatch(m);
    if (g > m.re.groups) return err.throwf(.IndexOutOfBoundsException, "No group {d}", .{g});
    const off = spanAt(m, 2 * g + @intFromBool(end));
    if (off < 0) return Value.makeFix(-1);
    return Value.makeFix(@intCast(str.countUnits(str.bytesOf(m.s)[0..@intCast(off)])));
}

pub fn groupNumber(rx: *Regex, name: []const u8) E!usize {
    const n = code(rx).groupNumber(name) orelse
        return err.throwf(.IllegalArgumentException, "No group with name <{s}>", .{name});
    return n;
}

// ---------------------------------------------------------------- replace and split

/// Java's appendReplacement: $n and ${name} are groups, \x is x.
fn appendReplacement(b: *B, rx: *Regex, s: []const u8, ov: []const usize, repl: []const u8) E!void {
    var i: usize = 0;
    while (i < repl.len) {
        const ch = repl[i];
        if (ch == '\\') {
            if (i + 1 >= repl.len) return err.throwf(.IllegalArgumentException, "character to be escaped is missing", .{});
            try b.byte(repl[i + 1]);
            i += 2;
            continue;
        }
        if (ch != '$') {
            try b.byte(ch);
            i += 1;
            continue;
        }
        i += 1;
        if (i >= repl.len) return err.throwf(.IllegalArgumentException, "Illegal group reference: group index is missing", .{});
        var g: usize = 0;
        if (repl[i] == '{') {
            const close = std.mem.indexOfScalarPos(u8, repl, i, '}') orelse return err.throwf(.IllegalArgumentException, "named capturing group is missing trailing '}}'", .{});
            g = try groupNumber(rx, repl[i + 1 .. close]);
            i = close + 1;
        } else {
            if (!std.ascii.isDigit(repl[i])) return err.throwf(.IllegalArgumentException, "Illegal group reference", .{});
            g = repl[i] - '0';
            if (g > rx.groups) return err.throwf(.IndexOutOfBoundsException, "No group {d}", .{g});
            i += 1;
            // More digits while the number stays a group (Java's rule).
            while (i < repl.len and std.ascii.isDigit(repl[i])) {
                const ng = g * 10 + (repl[i] - '0');
                if (ng > rx.groups) break;
                g = ng;
                i += 1;
            }
        }
        if (ov[2 * g] != unset) try b.append(s[ov[2 * g]..ov[2 * g + 1]]);
    }
}

/// clojure.string/replace and replace-first with a regex; repl is a string
/// (with $n references) or a fn of the match's groups.
pub fn replaceImpl(args: []Value, first_only: bool) E!Value {
    if (args.len != 3) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.string/replace", .{args.len});
    const s = try strArg(args[0], "replace");
    const rx = try regexArg(args[1], "replace");
    const repl = args[2];
    var b = B{};
    var from: usize = 0;
    var last: usize = 0;
    var checked = false;
    var guard: usize = 0;
    while (try exec(rx, s, from, .find, checked)) |ov| : (guard += 1) {
        std.debug.assert(guard <= s.len + 1);
        checked = true;
        const start = ov[0];
        const end = ov[1];
        try b.append(s[last..start]);
        if (repl.is(.string)) {
            try appendReplacement(&b, rx, s, ov, str.bytesOf(repl));
        } else {
            const g = try groups(rx, s, ov);
            const r = try eval.call(repl, &.{g});
            try printer.strOf(&b, r);
        }
        last = end;
        from = nextFrom(s, start, end);
        if (first_only) break;
    }
    if (!checked) return args[0];
    try b.append(s[last..]);
    return b.toValue();
}

/// Pattern.split(s, limit) as Java does it.
pub fn split(rx: *Regex, sv: Value, limit: i64) E!Value {
    const s = str.bytesOf(sv);
    var out = coll.empty_vector;
    var index: usize = 0;
    var from: usize = 0;
    var count: i64 = 0;
    var checked = false;
    var guard: usize = 0;
    while (try exec(rx, s, from, .find, checked)) |ov| : (guard += 1) {
        std.debug.assert(guard <= s.len + 1);
        checked = true;
        const start = ov[0];
        const end = ov[1];
        from = nextFrom(s, start, end);
        if (limit <= 0 or count < limit - 1) {
            if (index == 0 and start == 0 and start == end) continue;
            out = try coll.vecConj(out, try str.fromBytes(s[index..start]));
            count += 1;
            index = end;
        } else if (count == limit - 1) {
            out = try coll.vecConj(out, try str.fromBytes(s[index..]));
            count += 1;
            index = end;
            break;
        }
    }
    if (index == 0) return coll.vectorFrom(&.{sv});
    if (limit <= 0 or count < limit) {
        out = try coll.vecConj(out, try str.fromBytes(s[index..]));
        count += 1;
    }
    if (limit == 0) {
        var n = coll.vecCount(out);
        while (n > 0 and str.bytesOf(coll.vecNth(out, n - 1)).len == 0) n -= 1;
        if (n < coll.vecCount(out)) {
            var items: [limits.regex_split_inline]Value = undefined;
            if (n <= items.len) {
                var k: u32 = 0;
                while (k < n) : (k += 1) items[k] = coll.vecNth(out, k);
                return coll.vectorFrom(items[0..n]);
            }
            var trimmed = coll.empty_vector;
            var k: u32 = 0;
            while (k < n) : (k += 1) trimmed = try coll.vecConj(trimmed, coll.vecNth(out, k));
            return trimmed;
        }
    }
    return out;
}

pub fn splitF(args: []Value) E!Value {
    if (args.len < 2 or args.len > 3) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.string/split", .{args.len});
    _ = try strArg(args[0], "split");
    const rx = try regexArg(args[1], "split");
    const limit: i64 = if (args.len == 3) try num.toLong(args[2]) else 0;
    return split(rx, args[0], limit);
}

// ---------------------------------------------------------------- clojure.core

fn rePattern(args: []Value) E!Value {
    try arity(args, 1, 1, "re-pattern");
    if (args[0].is(.regex)) return args[0];
    _ = try strArg(args[0], "re-pattern");
    const v = try rt.makeRegex(args[0]);
    try compiled(v.as(Regex));
    return v;
}

fn reMatcher(args: []Value) E!Value {
    try arity(args, 2, 2, "re-matcher");
    const rx = try regexArg(args[0], "re-matcher");
    _ = try strArg(args[1], "re-matcher");
    return makeMatcher(rx, args[1]);
}

fn reFind(args: []Value) E!Value {
    try arity(args, 1, 2, "re-find");
    if (args.len == 1) {
        if (!args[0].is(.matcher)) return err.throwf(.ClassCastException, "re-find needs a java.util.regex.Matcher", .{});
        const m = args[0].as(value.Matcher);
        if (!try matcherRun(m, .find)) return .nil;
        return matcherGroups(m);
    }
    const rx = try regexArg(args[0], "re-find");
    const s = try strArg(args[1], "re-find");
    const ov = (try exec(rx, s, 0, .find, false)) orelse return .nil;
    return groups(rx, s, ov);
}

fn reMatches(args: []Value) E!Value {
    try arity(args, 2, 2, "re-matches");
    const rx = try regexArg(args[0], "re-matches");
    const s = try strArg(args[1], "re-matches");
    const ov = (try exec(rx, s, 0, .full, false)) orelse return .nil;
    return groups(rx, s, ov);
}

fn reGroups(args: []Value) E!Value {
    try arity(args, 1, 1, "re-groups");
    if (!args[0].is(.matcher)) return err.throwf(.ClassCastException, "re-groups needs a java.util.regex.Matcher", .{});
    return matcherGroups(args[0].as(value.Matcher));
}

fn reSeq(args: []Value) E!Value {
    try arity(args, 2, 2, "re-seq");
    const rx = try regexArg(args[0], "re-seq");
    const s = try strArg(args[1], "re-seq");
    var out = coll.empty_vector;
    var from: usize = 0;
    var checked = false;
    var guard: usize = 0;
    while (try exec(rx, s, from, .find, checked)) |ov| : (guard += 1) {
        std.debug.assert(guard <= s.len + 1);
        checked = true;
        out = try coll.vecConj(out, try groups(rx, s, ov));
        from = nextFrom(s, ov[0], ov[1]);
    }
    return seq.seq(out);
}

fn quoteReplacement(args: []Value) E!Value {
    try arity(args, 1, 1, "re-quote-replacement");
    const s = try strArg(args[0], "re-quote-replacement");
    var b = B{};
    for (s) |ch| {
        if (ch == '\\' or ch == '$') try b.byte('\\');
        try b.byte(ch);
    }
    return b.toValue();
}

/// (regex-compile* src flags): Pattern/compile with flags.
fn compileF(args: []Value) E!Value {
    try arity(args, 1, 2, "Pattern/compile");
    _ = try strArg(args[0], "Pattern/compile");
    const v = try rt.makeRegex(args[0]);
    if (args.len == 2) v.as(Regex).flags = @intCast(try num.toLong(args[1]));
    try compiled(v.as(Regex));
    return v;
}

/// Pattern/quote: a pattern source that matches s literally.
fn quoteF(args: []Value) E!Value {
    try arity(args, 1, 1, "Pattern/quote");
    const s = try strArg(args[0], "Pattern/quote");
    var b = B{};
    try b.append("\\Q");
    var rest: []const u8 = s;
    while (std.mem.indexOf(u8, rest, "\\E")) |k| {
        try b.append(rest[0..k]);
        try b.append("\\E\\\\E\\Q");
        rest = rest[k + 2 ..];
    }
    try b.append(rest);
    try b.append("\\E");
    return b.toValue();
}

/// Pattern/matches: does the whole string match the source?
fn matchesF(args: []Value) E!Value {
    try arity(args, 2, 2, "Pattern/matches");
    const re = if (args[0].is(.regex)) args[0] else try rt.makeRegex(args[0]);
    var a = [_]Value{ re, args[1] };
    return Value.bool_(try reMatches(&a) != .nil);
}

// ---------------------------------------------------------------- interop

/// A String[] of Java's split, as an Object array of the vector's items.
fn toArray(v: Value) E!Value {
    const n = coll.vecCount(v);
    const a = try heap.alloc(value.Array, @as(usize, n) * 8);
    a.kind = 9;
    a.len = n;
    var k: u32 = 0;
    while (k < n) : (k += 1) a.items()[k] = coll.vecNth(v, k);
    return Value.fromObj(a);
}

fn isM(a: []const u8, b: []const u8) bool {
    return std.mem.eql(u8, a, b);
}

/// Methods of Pattern, Matcher and the regex methods of String; null when
/// the method is not one of them.
pub fn method(target: Value, name: []const u8, args: []Value) E!?Value {
    if (target.is(.regex)) {
        const rx = try regexArg(target, name);
        if (isM(name, "matcher") and args.len == 1) return try makeMatcher(rx, args[0]);
        if ((isM(name, "pattern") or isM(name, "toString")) and args.len == 0) return rx.src;
        if (isM(name, "flags") and args.len == 0) return Value.makeFix(rx.flags);
        if (isM(name, "split") and (args.len == 1 or args.len == 2)) {
            _ = try strArg(args[0], "split");
            const v = try split(rx, args[0], if (args.len == 2) try num.toLong(args[1]) else 0);
            return try toArray(v);
        }
        return null;
    }
    if (target.is(.matcher)) {
        const m = target.as(value.Matcher);
        if (isM(name, "find")) {
            if (args.len == 1) m.from = str.byteOffset(m.s.as(value.Str), @intCast(try num.toLong(args[0])));
            return Value.bool_(try matcherRun(m, .find));
        }
        if (isM(name, "matches")) return Value.bool_(try matcherRun(m, .full));
        if (isM(name, "lookingAt")) return Value.bool_(try matcherRun(m, .prefix));
        if (isM(name, "groupCount")) return Value.makeFix(m.re.groups);
        if (isM(name, "group")) {
            if (args.len == 0) return try matcherGroup(m, 0);
            if (args[0].is(.string)) return try matcherGroup(m, try groupNumber(m.re, str.bytesOf(args[0])));
            return try matcherGroup(m, @intCast(try num.toLong(args[0])));
        }
        if (isM(name, "start") or isM(name, "end")) {
            const g: usize = if (args.len == 0) 0 else if (args[0].is(.string)) try groupNumber(m.re, str.bytesOf(args[0])) else @intCast(try num.toLong(args[0]));
            return try matcherIndex(m, g, isM(name, "end"));
        }
        if (isM(name, "reset")) {
            if (args.len == 1) {
                if (!args[0].is(.string)) return err.throwf(.ClassCastException, "Matcher.reset expects a String", .{});
                m.s = args[0];
                @import("gc.zig").writeBarrier(@intFromPtr(m));
            }
            m.from = 0;
            m.spans = .nil;
            return target;
        }
        if (isM(name, "hitEnd")) return Value.bool_(m.from >= str.bytesOf(m.s).len);
        if (isM(name, "pattern")) return Value.fromObj(m.re);
        if (isM(name, "replaceAll") or isM(name, "replaceFirst")) {
            var a = [_]Value{ m.s, Value.fromObj(m.re), args[0] };
            return try replaceImpl(&a, isM(name, "replaceFirst"));
        }
        return null;
    }
    if (target.is(.string)) {
        if (isM(name, "matches") and args.len == 1) {
            var a = [_]Value{ try rt.makeRegex(args[0]), target };
            return Value.bool_(try reMatches(&a) != .nil);
        }
        if ((isM(name, "replaceAll") or isM(name, "replaceFirst")) and args.len == 2) {
            var a = [_]Value{ target, try rt.makeRegex(args[0]), args[1] };
            if (!args[1].is(.string)) return err.throwf(.ClassCastException, "replacement must be a String", .{});
            return try replaceImpl(&a, isM(name, "replaceFirst"));
        }
        if (isM(name, "split") and (args.len == 1 or args.len == 2)) {
            const rx = try regexArg(try rt.makeRegex(args[0]), "split");
            const v = try split(rx, target, if (args.len == 2) try num.toLong(args[1]) else 0);
            return try toArray(v);
        }
    }
    return null;
}

/// Pattern's static members.
pub fn staticMember(member: []const u8) E!?Value {
    if (isM(member, "compile")) return try builtins.nativeByName("regex-compile*");
    if (isM(member, "quote")) return try builtins.nativeByName("regex-quote*");
    if (isM(member, "matches")) return try builtins.nativeByName("regex-matches*");
    const flags = [_]struct { n: []const u8, v: u32 }{
        .{ .n = "UNIX_LINES", .v = flag.unix_lines },                           .{ .n = "CASE_INSENSITIVE", .v = flag.case_insensitive },
        .{ .n = "COMMENTS", .v = flag.comments },                               .{ .n = "MULTILINE", .v = flag.multiline },
        .{ .n = "LITERAL", .v = flag.literal },                                 .{ .n = "DOTALL", .v = flag.dotall },
        .{ .n = "UNICODE_CASE", .v = flag.unicode_case },                       .{ .n = "CANON_EQ", .v = flag.canon_eq },
        .{ .n = "UNICODE_CHARACTER_CLASS", .v = flag.unicode_character_class },
    };
    for (flags) |f| if (isM(member, f.n)) return Value.makeFix(f.v);
    return null;
}

pub const entries = [_]Entry{
    .{ .name = "re-pattern", .f = rePattern },
    .{ .name = "re-matcher", .f = reMatcher },
    .{ .name = "re-find", .f = reFind },
    .{ .name = "re-matches", .f = reMatches },
    .{ .name = "re-groups", .f = reGroups },
    .{ .name = "re-seq", .f = reSeq },
    .{ .name = "regex-compile*", .f = compileF, .internal = true },
    .{ .name = "regex-quote*", .f = quoteF, .internal = true },
    .{ .name = "regex-matches*", .f = matchesF, .internal = true },
    .{ .name = "clojure.string/re-quote-replacement", .f = quoteReplacement },
};
