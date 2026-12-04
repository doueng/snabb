//! Regex: java.util.regex semantics on PCRE2 with its JIT (docs/index.html).
//! A translator rewrites the Java syntax PCRE2 lacks (\p{Alpha} and the other
//! POSIX classes, \p{javaLowerCase}, \uXXXX, nested class unions, Pattern
//! flags), and find, split and replace follow Matcher's rules for empty
//! matches. Offsets inside are UTF-8 bytes; Java's UTF-16 indexes appear only
//! where a script reads them (.start, .end).
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const num = @import("num.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const printer = @import("printer.zig");
const limits = @import("limits.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const Regex = value.Regex;
const E = err.Error;
const B = str.Builder;

const c = @cImport({
    @cDefine("PCRE2_CODE_UNIT_WIDTH", "8");
    @cDefine("PCRE2_STATIC", "1");
    @cInclude("pcre2.h");
});

const unset: usize = std.math.maxInt(usize);

/// java.util.regex.Pattern flags.
pub const flag = struct {
    pub const unix_lines: u32 = 1;
    pub const case_insensitive: u32 = 2;
    pub const comments: u32 = 4;
    pub const multiline: u32 = 8;
    pub const literal: u32 = 16;
    pub const dotall: u32 = 32;
    pub const unicode_case: u32 = 64;
    pub const canon_eq: u32 = 128; // accepted, not applied: PCRE2 has no canonical equivalence
    pub const unicode_character_class: u32 = 256;
};

/// Patterns compiled to C memory; the core image needs none at save.
pub var compiled_count: u32 = 0;

/// fbb has no finalizers, so a compiled pattern's C memory is never given
/// back: freeing those the collector found unmarked crashed a long test suite
/// about one run in two (a pattern still in use, freed). What a
/// long-running process compiles is kept small instead:
///  - every pattern shares one match data (shared_md), sized for the most
///    groups a pattern may have. Its ovector is read before the next match,
///    and no Clojure code runs in between (natives do not yield), so one is
///    enough. A match data of its own was most of a pattern's cost: 20 KB of
///    backtracking frames from its first match;
///  - patterns are compiled once per source and flags (interned): the same
///    #"..." read again by load-string, the same re-pattern or fs/glob
///    reuse the first compile's code, up to regex_interned_max sources.
var shared_md: ?*c.pcre2_match_data_8 = null;

const Interned = struct { prog: *anyopaque, groups: u32 };
var interned: std.StringHashMapUnmanaged(Interned) = .empty;

fn release(rx: *Regex) void {
    if (rx.prog) |p| c.pcre2_code_free_8(@ptrCast(p));
    rx.md = null;
    rx.prog = null;
    rx.groups = 0;
    compiled_count -= 1;
}

/// Distinct patterns compiled and kept, for FBB_STATS and tests.
pub fn internedCount() usize {
    return interned.count();
}

pub var mcontext: ?*c.pcre2_match_context_8 = null;
var jit_stack: ?*c.pcre2_jit_stack_8 = null;

/// While the core image is dumped (main.zig sets it): the patterns compiled
/// meanwhile, as a library the image preloads may match at load (pprint's
/// formatters do), so releaseForImage can give back their C memory and the
/// image holds them uncompiled, to compile again on first use. Past the
/// table's size, save's check fails, as it did before.
pub var tracking = false;
var tracked: [1024]*Regex = undefined;
var tracked_len: usize = 0;

pub fn releaseForImage() void {
    for (tracked[0..tracked_len]) |rx| release(rx);
    tracked_len = 0;
    if (shared_md) |md| c.pcre2_match_data_free_8(md);
    shared_md = null;
    if (mcontext) |m| {
        if (jit_stack) |s| c.pcre2_jit_stack_free_8(s);
        c.pcre2_match_context_free_8(m);
        jit_stack = null;
        mcontext = null;
    }
}

fn matchContext() E!*c.pcre2_match_context_8 {
    if (mcontext) |m| return m;
    const m = c.pcre2_match_context_create_8(null) orelse return err.outOfMemory();
    const stack = c.pcre2_jit_stack_create_8(32 * 1024, limits.regex_jit_stack_bytes, null) orelse return err.outOfMemory();
    jit_stack = stack;
    c.pcre2_jit_stack_assign_8(m, null, stack);
    _ = c.pcre2_set_match_limit_8(m, limits.regex_match_steps_max);
    mcontext = m;
    return m;
}

// ---------------------------------------------------------------- translation

const Posix = struct { java: []const u8, pcre: []const u8 };
const posix = [_]Posix{
    .{ .java = "Lower", .pcre = "lower" },   .{ .java = "Upper", .pcre = "upper" },
    .{ .java = "ASCII", .pcre = "ascii" },   .{ .java = "Alpha", .pcre = "alpha" },
    .{ .java = "Digit", .pcre = "digit" },   .{ .java = "Alnum", .pcre = "alnum" },
    .{ .java = "Punct", .pcre = "punct" },   .{ .java = "Graph", .pcre = "graph" },
    .{ .java = "Print", .pcre = "print" },   .{ .java = "Blank", .pcre = "blank" },
    .{ .java = "Cntrl", .pcre = "cntrl" },   .{ .java = "XDigit", .pcre = "xdigit" },
    .{ .java = "Space", .pcre = "space" },
};

/// Java's java.lang.Character classes and Is-names, as PCRE2 class items.
const javaprops = [_]Posix{
    .{ .java = "javaLowerCase", .pcre = "\\p{Ll}" },
    .{ .java = "javaUpperCase", .pcre = "\\p{Lu}" },
    .{ .java = "javaWhitespace", .pcre = "\\s\\x{1C}-\\x{1F}" },
    .{ .java = "javaLetter", .pcre = "\\p{L}" },
    .{ .java = "javaDigit", .pcre = "\\p{Nd}" },
    .{ .java = "javaLetterOrDigit", .pcre = "\\p{L}\\p{Nd}" },
    .{ .java = "javaAlphabetic", .pcre = "\\p{Alphabetic}" },
    .{ .java = "IsLetter", .pcre = "\\p{L}" },
    .{ .java = "IsDigit", .pcre = "\\p{Nd}" },
    .{ .java = "IsPunctuation", .pcre = "\\p{P}" },
    .{ .java = "IsWhiteSpace", .pcre = "\\p{White_Space}" },
};

fn emitProp(b: *B, name: []const u8, negated: bool, in_class: bool) E!void {
    for (posix) |p| if (std.mem.eql(u8, p.java, name)) {
        if (!in_class) try b.byte('[');
        try b.append(if (negated) "[:^" else "[:");
        try b.append(p.pcre);
        try b.append(":]");
        if (!in_class) try b.byte(']');
        return;
    };
    for (javaprops) |p| if (std.mem.eql(u8, p.java, name)) {
        if (!in_class or negated) try b.append(if (negated) "[^" else "[");
        try b.append(p.pcre);
        if (!in_class or negated) try b.byte(']');
        return;
    };
    // Unicode categories and scripts: \p{Lu}, \p{IsLatin}, \p{IsAlphabetic}.
    const bare = if (std.mem.startsWith(u8, name, "Is") and name.len > 2) name[2..] else name;
    try b.append(if (negated) "\\P{" else "\\p{");
    try b.append(bare);
    try b.byte('}');
}

fn isHex(ch: u8) bool {
    return std.ascii.isHex(ch);
}

/// Rewrite a Java pattern with Pattern flags into PCRE2 syntax.
pub fn translate(b: *B, src: []const u8, flags: u32) E!void {
    // Java's line terminators for . ^ $ unless UNIX_LINES.
    try b.append(if (flags & flag.unix_lines != 0) "(*LF)" else "(*ANY)");
    if (flags & (flag.case_insensitive | flag.comments | flag.multiline | flag.dotall) != 0) {
        try b.append("(?");
        if (flags & flag.case_insensitive != 0) try b.byte('i');
        if (flags & flag.comments != 0) try b.byte('x');
        if (flags & flag.multiline != 0) try b.byte('m');
        if (flags & flag.dotall != 0) try b.byte('s');
        try b.byte(')');
    }
    if (flags & flag.literal != 0) {
        try b.append("\\Q");
        var rest = src;
        while (std.mem.indexOf(u8, rest, "\\E")) |k| {
            try b.append(rest[0..k]);
            try b.append("\\E\\\\E\\Q");
            rest = rest[k + 2 ..];
        }
        try b.append(rest);
        return b.append("\\E");
    }
    // Class nesting: Java allows [a-c[x-z]] (a union); PCRE2 does not, so a
    // nested non-negated class is flattened into its parent.
    var depth: u32 = 0;
    var dropped: [limits.reader_depth_max]bool = undefined;
    var i: usize = 0;
    while (i < src.len) {
        const ch = src[i];
        if (ch == '\\' and i + 1 < src.len) {
            const n = src[i + 1];
            switch (n) {
                'Q' => {
                    const end = std.mem.indexOfPos(u8, src, i + 2, "\\E") orelse src.len;
                    if (depth > 0) {
                        // Inside a class \Q..\E is a run of literals.
                        for (src[i + 2 .. end]) |lit| {
                            if (std.mem.indexOfScalar(u8, "\\]^-[", lit) != null) try b.byte('\\');
                            try b.byte(lit);
                        }
                    } else {
                        try b.append(src[i..@min(src.len, end + 2)]);
                    }
                    i = @min(src.len, end + 2);
                    continue;
                },
                'p', 'P' => {
                    if (i + 2 < src.len and src[i + 2] == '{') {
                        const close = std.mem.indexOfScalarPos(u8, src, i + 3, '}') orelse src.len;
                        try emitProp(b, src[i + 3 .. close], n == 'P', depth > 0);
                        i = @min(src.len, close + 1);
                        continue;
                    }
                },
                'u' => {
                    if (i + 5 < src.len + 0 and i + 6 <= src.len and isHex(src[i + 2]) and isHex(src[i + 3]) and isHex(src[i + 4]) and isHex(src[i + 5])) {
                        try b.append("\\x{");
                        try b.append(src[i + 2 .. i + 6]);
                        try b.byte('}');
                        i += 6;
                        continue;
                    }
                },
                '0' => {
                    // Java octal \0n, \0nn, \0mnn.
                    var k = i + 2;
                    while (k < src.len and k < i + 5 and src[k] >= '0' and src[k] <= '7') k += 1;
                    if (k > i + 2) {
                        try b.append("\\o{");
                        try b.append(src[i + 2 .. k]);
                        try b.byte('}');
                        i = k;
                        continue;
                    }
                },
                else => {},
            }
            try b.byte('\\');
            try b.byte(n);
            i += 2;
            continue;
        }
        if (ch == '[') {
            if (depth > 0 and !(i + 1 < src.len and (src[i + 1] == '^' or src[i + 1] == ':'))) {
                if (depth >= dropped.len) return err.throwf(.PatternSyntaxException, "character classes nested too deeply", .{});
                dropped[depth] = true;
                depth += 1;
                i += 1;
                continue;
            }
            if (depth < dropped.len) dropped[depth] = false;
            depth += 1;
            try b.byte('[');
            i += 1;
            // A ] first in a class is a literal in both dialects.
            if (i < src.len and src[i] == '^') {
                try b.byte('^');
                i += 1;
            }
            if (i < src.len and src[i] == ']') {
                try b.append("\\]");
                i += 1;
            }
            continue;
        }
        if (ch == ']' and depth > 0) {
            depth -= 1;
            if (!dropped[depth]) try b.byte(']');
            i += 1;
            continue;
        }
        try b.byte(ch);
        i += 1;
    }
}

// ---------------------------------------------------------------- compiling

fn code(rx: *Regex) *c.pcre2_code_8 {
    return @ptrCast(rx.prog.?);
}

fn matchData(_: *Regex) *c.pcre2_match_data_8 {
    return shared_md.?;
}

/// Compile rx on first use: translate, compile with UTF, JIT.
pub fn compiled(rx: *Regex) E!void {
    if (rx.prog != null) return;
    if (shared_md == null) {
        shared_md = c.pcre2_match_data_create_8(limits.regex_groups_max + 1, null) orelse return err.outOfMemory();
    }
    // The key: the flags' four bytes, then the source, in C memory.
    const src = str.bytesOf(rx.src);
    const key: ?[]u8 = if (tracking) null else std.heap.c_allocator.alloc(u8, 4 + src.len) catch null;
    if (key) |k| {
        std.mem.writeInt(u32, k[0..4], rx.flags, .little);
        @memcpy(k[4..], src);
        if (interned.get(k)) |e| {
            std.heap.c_allocator.free(k);
            rx.prog = e.prog;
            rx.groups = e.groups;
            return;
        }
    }
    errdefer if (key) |k| std.heap.c_allocator.free(k);
    var b = B{};
    try translate(&b, str.bytesOf(rx.src), rx.flags);
    var ecode: c_int = 0;
    var eoff: usize = 0;
    const pat = b.slice();
    const opts: u32 = c.PCRE2_UTF;
    const p = c.pcre2_compile_8(pat.ptr, pat.len, opts, &ecode, &eoff, null) orelse {
        var msg: [256]u8 = undefined;
        const n = c.pcre2_get_error_message_8(ecode, &msg, msg.len);
        const m = if (n > 0) msg[0..@intCast(n)] else "invalid pattern";
        return err.throwf(.PatternSyntaxException, "{s} near index {d}\n{s}", .{ m, eoff, str.bytesOf(rx.src) });
    };
    var ngroups: u32 = 0;
    _ = c.pcre2_pattern_info_8(p, c.PCRE2_INFO_CAPTURECOUNT, &ngroups);
    // shared_md's ovector holds regex_groups_max groups.
    if (ngroups > limits.regex_groups_max) {
        c.pcre2_code_free_8(p);
        return err.throwf(.PatternSyntaxException, "too many regex groups (regex_groups_max)\n{s}", .{src});
    }
    _ = c.pcre2_jit_compile_8(p, c.PCRE2_JIT_COMPLETE);
    rx.prog = p;
    compiled_count += 1;
    rx.md = null;
    rx.groups = ngroups;
    if (tracking) {
        if (tracked_len < tracked.len) {
            tracked[tracked_len] = rx;
            tracked_len += 1;
        }
    } else if (key) |k| {
        // Past regex_interned_max sources, or out of C memory for the
        // table: compiled for this pattern alone, and kept, as before.
        if (interned.count() < limits.regex_interned_max) {
            interned.put(std.heap.c_allocator, k, .{ .prog = p, .groups = ngroups }) catch std.heap.c_allocator.free(k);
        } else std.heap.c_allocator.free(k);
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
/// byte offsets, unset groups as maxInt) or null. checked: s was already
/// validated as UTF-8 by an earlier match on it.
pub fn exec(rx: *Regex, s: []const u8, from: usize, mode: Mode, checked: bool) E!?[]usize {
    std.debug.assert(rx.prog != null);
    if (from > s.len) return null;
    var opts: u32 = if (checked) c.PCRE2_NO_UTF_CHECK else 0;
    switch (mode) {
        .find => {},
        .full => opts |= c.PCRE2_ANCHORED | c.PCRE2_ENDANCHORED,
        .prefix => opts |= c.PCRE2_ANCHORED,
    }
    // An empty subject still needs a valid pointer.
    const subject: [*]const u8 = if (s.len == 0) "" else s.ptr;
    const rc = c.pcre2_match_8(code(rx), subject, s.len, from, opts, matchData(rx), try matchContext());
    if (rc == c.PCRE2_ERROR_NOMATCH) return null;
    if (rc < 0) {
        if (rc == c.PCRE2_ERROR_MATCHLIMIT or rc == c.PCRE2_ERROR_JIT_STACKLIMIT or rc == c.PCRE2_ERROR_DEPTHLIMIT or rc == c.PCRE2_ERROR_HEAPLIMIT)
            return err.throwf(.StackOverflowError, "regex match limit (regex_match_steps_max) exceeded", .{});
        var msg: [256]u8 = undefined;
        const n = c.pcre2_get_error_message_8(rc, &msg, msg.len);
        return err.throwf(.IllegalArgumentException, "regex match failed: {s}", .{if (n > 0) msg[0..@intCast(n)] else "?"});
    }
    const ov = c.pcre2_get_ovector_pointer_8(matchData(rx));
    return ov[0 .. 2 * (@as(usize, rx.groups) + 1)];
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
    var buf: [256]u8 = undefined;
    if (name.len >= buf.len) return err.throwf(.IllegalArgumentException, "No group with name <{s}>", .{name});
    @memcpy(buf[0..name.len], name);
    buf[name.len] = 0;
    const n = c.pcre2_substring_number_from_name_8(code(rx), &buf);
    if (n < 0) return err.throwf(.IllegalArgumentException, "No group with name <{s}>", .{name});
    return @intCast(n);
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

fn replaceAllF(args: []Value) E!Value {
    return replaceImpl(args, false);
}

fn replaceFirstF(args: []Value) E!Value {
    return replaceImpl(args, true);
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

fn arity(args: []Value, min: usize, max: usize, name: []const u8) E!void {
    if (args.len < min or args.len > max) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.core/{s}", .{ args.len, name });
}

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
    const builtins = @import("builtins.zig");
    if (isM(member, "compile")) return try builtins.nativeByName("regex-compile*");
    if (isM(member, "quote")) return try builtins.nativeByName("regex-quote*");
    if (isM(member, "matches")) return try builtins.nativeByName("regex-matches*");
    const flags = [_]struct { n: []const u8, v: u32 }{
        .{ .n = "UNIX_LINES", .v = flag.unix_lines },             .{ .n = "CASE_INSENSITIVE", .v = flag.case_insensitive },
        .{ .n = "COMMENTS", .v = flag.comments },                 .{ .n = "MULTILINE", .v = flag.multiline },
        .{ .n = "LITERAL", .v = flag.literal },                   .{ .n = "DOTALL", .v = flag.dotall },
        .{ .n = "UNICODE_CASE", .v = flag.unicode_case },         .{ .n = "CANON_EQ", .v = flag.canon_eq },         .{ .n = "UNICODE_CHARACTER_CLASS", .v = flag.unicode_character_class },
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
