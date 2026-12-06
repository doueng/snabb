//! java.io readers over strings and stdin: StringReader and the wrappers
//! scripts put around it (BufferedReader, PushbackReader,
//! LineNumberingPushbackReader, *in*), and read, read-line and the reader
//! methods line-seq uses. A source reader is a host record of two fields,
//! its text and a byte position; a wrapper's one field is the reader it
//! wraps, so every wrapper of a source shares its position. Stdin is read
//! whole on first use, into a string bounded by the heap.
const std = @import("std");
const value = @import("value.zig");
const num = @import("num.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const seq = @import("seq.zig");
const ns = @import("ns.zig");
const str = @import("str.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const reader = @import("reader.zig");
const classes = @import("classes.zig");
const lib_host = @import("lib_host.zig");
const lib_str = @import("lib_str.zig");
const Entry = @import("builtins.zig").Entry;
const Value = value.Value;
const E = err.Error;

pub var in_var: *value.Var = undefined;

const reader_ids = [_]classes.Id{ .StringReader, .BufferedReader, .PushbackReader, .LineNumberingPushbackReader, .InputStreamReader, .FileReader, .LineNumberReader };

pub fn isReader(v: Value) bool {
    if (!v.is(.record)) return false;
    const c = v.as(value.Record).class;
    for (reader_ids) |id| if (c == classes.get(id)) return true;
    return false;
}

fn alloc(id: classes.Id, nfields: u32) E!*value.Record {
    const c = try lib_host.hostClassOf(id);
    const r = try heap.alloc(value.Record, @as(usize, nfields) * 8);
    r.class = c;
    r.ext = .nil;
    r.meta = .nil;
    r.len = nfields;
    return r;
}

/// A source reader over text (a string), or over stdin when text is nil.
/// Its fields: the text read in so far, the position in it, where more
/// comes from (nil when the text is whole, 0 for stdin, else an
/// InputStream written in Clojure), and the lines dropped with the text
/// already read. A line or a character pulls only what it needs, so a
/// reader over a socket or a pipe answers before the far end closes.
pub fn source(id: classes.Id, body: Value) E!Value {
    const s = if (body == .nil) try str.fromBytes("") else body;
    const r = try alloc(id, 4);
    r.fields()[0] = s;
    r.fields()[1] = Value.makeFix(0);
    r.fields()[2] = if (body == .nil) Value.makeFix(0) else .nil;
    r.fields()[3] = Value.makeFix(0);
    return Value.fromObj(r);
}

fn streamSource(id: classes.Id, stream: Value) E!Value {
    const v = try source(id, try str.fromBytes(""));
    v.as(value.Record).fields()[2] = stream;
    return v;
}

/// A wrapper of class id around another reader.
pub fn wrap(id: classes.Id, inner: Value) E!Value {
    // An InputStream written in Clojure (clj/jdk.clj), read as UTF-8 as
    // the reader needs it.
    if (!isReader(inner)) if (try rt.objMethod(inner, "readAllBytes")) |_| return streamSource(id, inner);
    // A proxy of InputStream may define only read, as Java lets it.
    if (!isReader(inner)) if (try rt.objMethod(inner, "read")) |_| return streamSource(id, inner);
    if (!isReader(inner)) return err.throwf(.IllegalArgumentException, "No matching ctor found for class {s}", .{classes.get(id).name.as(value.Str).bytes()});
    const r = try alloc(id, 1);
    r.fields()[0] = inner;
    return Value.fromObj(r);
}

/// The source record under any wrappers, with its text read in.
fn src(v: Value) E!*value.Record {
    var x = v;
    var depth: u32 = 0;
    while (x.as(value.Record).len == 1) : (depth += 1) {
        if (depth > 64) return err.throwf(.IllegalStateException, "reader wrapped too deep", .{});
        x = x.as(value.Record).fields()[0];
    }
    return x.as(value.Record);
}

fn bytesOfArray(arr: Value, n: usize, b: *str.Builder) E!void {
    const a = arr.as(value.Array);
    if (a.kind == 2) {
        try b.append(a.bytes()[0..n]);
        return;
    }
    const lib_arr = @import("lib_arr.zig");
    for (0..n) |i| try b.append(&.{@as(u8, @bitCast(@as(i8, @truncate(try num.toLong(try lib_arr.getElem(a, i))))))});
}

/// Unwrap BufferedInputStream/FileInputStream/StdinStream to its open OS fd, if any.
fn nativeFdOf(stream: Value) ?std.posix.fd_t {
    var cur = stream;
    var depth: u32 = 0;
    while (cur.is(.record) and depth < 8) : (depth += 1) {
        const r = cur.as(value.Record);
        const cname = r.class.name.as(value.Str).bytes();
        if (r.len == 1 and std.mem.eql(u8, cname, "java.io.BufferedInputStream")) {
            cur = r.fields()[0];
            continue;
        }
        if (r.len == 4 and std.mem.eql(u8, cname, "java.io.FileInputStream")) {
            const fv = r.fields()[3];
            if (fv.is(.volatile_)) {
                const v = fv.as(value.Volatile).val;
                if (v.isFix() and v.fix() >= 0) return @intCast(v.fix());
            }
            return null;
        }
        if (r.len == 1 and std.mem.eql(u8, cname, "java.io.FileInputStream$Stdin")) {
            const fv = r.fields()[0];
            if (fv.is(.volatile_)) {
                const v = fv.as(value.Volatile).val;
                if (v.isFix() and v.fix() >= 0) return @intCast(v.fix());
            }
            return null;
        }
        return null;
    }
    return null;
}

/// NEON/SIMD scan for '\n' in s starting at from.
inline fn findNewline(s: []const u8, from: usize) ?usize {
    var i = from;
    const Vec = @Vector(16, u8);
    const nl: Vec = @splat('\n');
    while (i + 16 <= s.len) : (i += 16) {
        const chunk: Vec = s[i..][0..16].*;
        const eq = chunk == nl;
        const mask = @as(u16, @bitCast(eq));
        if (mask != 0) return i + @ctz(mask);
    }
    while (i < s.len) : (i += 1) {
        if (s[i] == '\n') return i;
    }
    return null;
}

/// Pull more text into source r: one chunk, or everything left when all.
/// A chunk drops the text before the position, so a long stream read line
/// by line stays small; false once nothing more will come.
fn pull(r: *value.Record, all: bool) E!bool {
    const more = r.fields()[2];
    if (more == .nil) return false;
    const t = text(r);
    const p = pos(r);
    var b = str.Builder{};
    if (all) try b.append(t) else try b.append(t[p..]);
    var got = false;
    const direct_fd: ?std.posix.fd_t = if (more.isFix()) @intCast(more.fix()) else nativeFdOf(more);
    if (direct_fd) |fd| {
        @import("ns_image.zig").effect();
        const fiber = @import("lib_fiber.zig");
        const lp = @import("lib_proc.zig");
        var buf: [65536]u8 = undefined;
        while (true) {
            const n: usize = if (fiber.live > 0 or lp.hasWork()) switch (try fiber.parkRead(fd, &buf, -1)) {
                .ok => |read_n| read_n,
                .timeout => continue,
                .err => |e| switch (e) {
                    .AGAIN => continue,
                    .BADF, .INVAL => return err.throwf(.IOException, "Stream Closed", .{}),
                    else => 0,
                },
            } else rt.readFd(fd, &buf) catch |e| switch (e) {
                error.WouldBlock => {
                    _ = try fiber.park(0, fd, std.posix.POLL.IN, -1);
                    continue;
                },
                error.Closed => return err.throwf(.IOException, "Stream Closed", .{}),
                else => 0,
            };
            if (n == 0) {
                r.fields()[2] = .nil;
                break;
            }
            try b.append(buf[0..n]);
            got = true;
            if (!all) break;
        }
    } else if (all and (try rt.objMethod(more, "readAllBytes")) != null) {
        const f = (try rt.objMethod(more, "readAllBytes")).?;
        const bytes = try rt.callObjMethod(f, more, &.{});
        try bytesOfArray(bytes, bytes.as(value.Array).len, &b);
        r.fields()[2] = .nil;
        got = true;
    } else {
        const f = (try rt.objMethod(more, "read")) orelse return err.throwf(.IllegalStateException, "stream has no read", .{});
        const arr = Value.fromObj(try @import("lib_arr.zig").alloc(.byte, 8192));
        // read(b, off, len): every InputStream has it, a proxy's too.
        const n = @import("num.zig").longOf(try rt.callObjMethod(f, more, &.{ arr, Value.makeFix(0), Value.makeFix(8192) }));
        if (n < 0) {
            r.fields()[2] = .nil;
        } else {
            try bytesOfArray(arr, @intCast(@min(n, 8192)), &b);
            got = true;
        }
    }
    if (!all) {
        r.fields()[3] = Value.makeFix(r.fields()[3].fix() + @as(i64, @intCast(std.mem.count(u8, t[0..p], "\n"))));
        setPos(r, 0);
    }
    r.fields()[0] = try b.toValue();
    @import("gc.zig").writeBarrier(@intFromPtr(r));
    return got or r.fields()[2] != .nil;
}

/// Source r with at least n bytes past its position, or all there is.
fn need(r: *value.Record, n: usize) E!void {
    while (text(r).len < pos(r) + n) if (!try pull(r, false)) return;
}

/// Source r with a newline past its position, or all there is.
fn needLine(r: *value.Record) E!void {
    while (findNewline(text(r), pos(r)) == null) if (!try pull(r, false)) return;
}

/// Source r with all its text read in.
fn needAll(r: *value.Record) E!void {
    while (try pull(r, true)) {}
}

fn text(r: *value.Record) []const u8 {
    return str.bytesOf(r.fields()[0]);
}

fn pos(r: *value.Record) usize {
    return @intCast(r.fields()[1].fix());
}

fn setPos(r: *value.Record, p: usize) void {
    r.fields()[1] = Value.makeFix(@intCast(p));
}

/// The next line without its terminator, or nil at the end.
pub fn readLine(v: Value) E!Value {
    const r = try src(v);
    try needLine(r);
    const t = text(r);
    const p = pos(r);
    if (p >= t.len) return .nil;
    const nl = findNewline(t, p) orelse t.len;
    var end = nl;
    if (end > p and t[end - 1] == '\r') end -= 1;
    setPos(r, if (nl < t.len) nl + 1 else t.len);
    return str.fromBytes(t[p..end]);
}

/// The next character's code, or -1 at the end.
fn readChar(v: Value) E!Value {
    const r = try src(v);
    try need(r, 1);
    if (pos(r) >= text(r).len) return Value.makeFix(-1);
    try need(r, std.unicode.utf8ByteSequenceLength(text(r)[pos(r)]) catch 1);
    const t = text(r);
    const p = pos(r);
    const n = std.unicode.utf8ByteSequenceLength(t[p]) catch 1;
    const end = @min(t.len, p + n);
    const cp = std.unicode.utf8Decode(t[p..end]) catch t[p];
    setPos(r, end);
    return Value.makeFix(cp);
}

fn unread(v: Value) E!void {
    const r = try src(v);
    const t = text(r);
    var p = pos(r);
    if (p == 0) return;
    p -= 1;
    while (p > 0 and (t[p] & 0xC0) == 0x80) p -= 1;
    setPos(r, p);
}

/// One form from the reader; eof (or an error when eof is unbound) at the end.
fn readForm(v: Value, eof: Value, features: Value, preserve: bool) E!Value {
    return readFormWith(v, eof, .{ .src = "", .extra_features = features, .preserve_cond = preserve });
}

/// One form from the reader with cfg's options (its src is replaced).
fn readFormWith(v: Value, eof: Value, cfg: reader.Reader) E!Value {
    if (!isReader(v)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.io.PushbackReader", .{"value"});
    const r = try src(v);
    try needAll(r);
    const t = text(r);
    const p = pos(r);
    var rd = cfg;
    rd.src = t[p..];
    const form = try rd.read();
    setPos(r, p + rd.pos);
    if (form) |f| return f;
    if (eof == .unbound) return err.exInfo("EOF while reading", .{}, .nil);
    return eof;
}

/// (.method reader args), or null when the method is not a reader's.
pub fn method(target: Value, name: []const u8, args: []Value) E!?Value {
    if (!isReader(target)) return null;
    const eqs = std.mem.eql;
    if (eqs(u8, name, "readLine") and args.len == 0) return try readLine(target);
    if (eqs(u8, name, "read") and args.len == 0) return try readChar(target);
    if (eqs(u8, name, "read") and (args.len == 1 or args.len == 3) and args[0].is(.array)) {
        // read(char[] buf[, off, len]): the count read, -1 at the end. Past
        // the first char it takes only what is buffered, so it never waits
        // to fill buf, as Java's does not.
        const arr = args[0].as(value.Array);
        const off: usize = if (args.len == 3) @intCast(@max(0, try num.toLong(args[1]))) else 0;
        const len: usize = if (args.len == 3) @intCast(@max(0, try num.toLong(args[2]))) else arr.len;
        if (off + len > arr.len) return err.throwf(.IndexOutOfBoundsException, "off {d}, len {d}, length {d}", .{ off, len, arr.len });
        if (len == 0) return Value.makeFix(0);
        const lib_arr = @import("lib_arr.zig");
        var k: usize = 0;
        while (k < len) : (k += 1) {
            if (k > 0) {
                const r = try src(target);
                if (pos(r) >= text(r).len) break;
            }
            const c = try readChar(target);
            if (num.longOf(c) < 0) break;
            if (arr.kind == 3) {
                arr.chars()[off + k] = @truncate(@as(u32, @intCast(num.longOf(c))));
            } else {
                _ = try lib_arr.setElem(arr, off + k, Value.makeChar(@intCast(num.longOf(c))));
            }
        }
        return if (k == 0) Value.makeFix(-1) else Value.makeFix(@intCast(k));
    }
    if (eqs(u8, name, "unread") and (args.len == 1 or args.len == 3)) {
        // unread(c), or unread(char[] buf, off, len): the reader backs up
        // over what it read, which is what those chars were.
        var n: i64 = 1;
        if (args.len == 3) n = try num.toLong(args[2]);
        while (n > 0) : (n -= 1) try unread(target);
        return .nil;
    }
    if (eqs(u8, name, "close") and args.len == 0) return .nil;
    const lnpr = target.as(value.Record).class == classes.get(.LineNumberingPushbackReader);
    if (lnpr and eqs(u8, name, "getLineNumber") and args.len == 0) {
        // Clojure's reader counts from 1: the line the next char is on.
        const r = try src(target);
        const p = pos(r);
        return Value.makeFix(@as(i64, @intCast(std.mem.count(u8, text(r)[0..p], "\n") + 1)) + r.fields()[3].fix());
    }
    if (lnpr and eqs(u8, name, "getColumnNumber") and args.len == 0) {
        // The column of the next char, from 1, in chars (UTF-8 lead bytes).
        const r = try src(target);
        const t = text(r)[0..pos(r)];
        const start = if (std.mem.lastIndexOfScalar(u8, t, '\n')) |i| i + 1 else 0;
        var n: i64 = 1;
        for (t[start..]) |b| {
            if (b & 0xC0 != 0x80) n += 1;
        }
        return Value.makeFix(n);
    }
    if (eqs(u8, name, "getLineNumber") and args.len == 0) {
        // Lines read so far: the newlines before the shared position.
        const r = try src(target);
        const t = text(r);
        const p = pos(r);
        // readLine also counts a last line that ends the text.
        const tail: usize = if (p > 0 and p == t.len and t[p - 1] != '\n' and r.fields()[2] == .nil) 1 else 0;
        return Value.makeFix(@as(i64, @intCast(std.mem.count(u8, t[0..p], "\n") + tail)) + r.fields()[3].fix());
    }
    if (eqs(u8, name, "ready") and args.len == 0) {
        const r = try src(target);
        if (pos(r) < text(r).len) return Value.bool_(true);
        const more = r.fields()[2];
        if (more == .nil or more.isFix()) return Value.bool_(false);
        const f = (try rt.objMethod(more, "available")) orelse return Value.bool_(false);
        return Value.bool_(@import("num.zig").longOf(try rt.callObjMethod(f, more, &.{})) > 0);
    }
    return null;
}

// ---------------------------------------------------------------- natives

fn arity(args: []Value, min: usize, max: usize, name: []const u8) E!void {
    if (args.len < min or args.len > max) return err.throwf(.ArityException, "Wrong number of args ({d}) passed to: clojure.core/{s}", .{ args.len, name });
}

fn in() E!Value {
    const v = try eval.deref(in_var);
    if (!isReader(v)) return err.throwf(.ClassCastException, "*in* is not a reader", .{});
    return v;
}

fn readLineF(args: []Value) E!Value {
    try arity(args, 0, 0, "read-line");
    return readLine(try in());
}

/// The :eof, :features and :read-cond of a reader options map.
const Opts = struct { eof: Value = .unbound, features: Value = .nil, preserve: bool = false };

pub fn readOpts(m: Value) E!Opts {
    var o = Opts{};
    if (m == .nil) return o;
    if (try coll.mapFind(m, try ns.kw("eof"))) |e| o.eof = e.*;
    if (try coll.mapFind(m, try ns.kw("features"))) |f| o.features = f.*;
    if (try coll.mapFind(m, try ns.kw("read-cond"))) |c| o.preserve = c.* == try ns.kw("preserve");
    return o;
}

/// (read), (read stream), (read stream eof-error? eof-value [recursive?])
/// and (read opts stream).
fn readF(args: []Value) E!Value {
    try arity(args, 0, 4, "read");
    if (args.len == 0) return readForm(try in(), .unbound, .nil, false);
    if (args.len == 1) return readForm(args[0], .unbound, .nil, false);
    if (args.len == 2) {
        const o = try readOpts(args[0]);
        return readForm(args[1], o.eof, o.features, o.preserve);
    }
    const eof: Value = if (args[1].truthy()) .unbound else args[2];
    return readForm(args[0], eof, .nil, false);
}

/// (read+string ...): read's arguments, returns [form text-read].
fn readPlusString(args: []Value) E!Value {
    try arity(args, 0, 4, "read+string");
    const rv = if (args.len == 0) try in() else if (args.len == 2) args[1] else args[0];
    if (!isReader(rv)) return err.throwf(.ClassCastException, "{s} cannot be cast to java.io.PushbackReader", .{"value"});
    const r = try src(rv);
    const p0 = pos(r);
    const form = try readF(args);
    const t = text(r);
    const s = std.mem.trim(u8, t[p0..pos(r)], " \t\r\n,");
    return coll.vectorFrom(&.{ form, try str.fromBytes(s) });
}

fn stringReaderF(args: []Value) E!Value {
    try arity(args, 1, 1, "string-reader*");
    return wrap(.LineNumberingPushbackReader, try source(.StringReader, args[0]));
}

/// The reader options of clojure.edn: :eof, :readers and :default.
fn ednCfg(opts: Value) E!struct { cfg: reader.Reader, eof: Value } {
    var cfg = reader.Reader{ .src = "", .edn = true };
    var eof: Value = .unbound;
    if (opts != .nil) {
        if (try coll.mapFind(opts, try ns.kw("eof"))) |e| eof = e.*;
        if (try coll.mapFind(opts, try ns.kw("readers"))) |x| cfg.tag_readers = x.*;
        if (try coll.mapFind(opts, try ns.kw("default"))) |x| cfg.default_reader = x.*;
    }
    return .{ .cfg = cfg, .eof = eof };
}

/// (edn-read-string* opts s): nil at the end unless :eof says otherwise.
fn ednReadString(args: []Value) E!Value {
    try arity(args, 2, 2, "edn-read-string*");
    if (args[1] == .nil) return .nil;
    const o = try ednCfg(args[0]);
    var rd = o.cfg;
    rd.src = str.bytesOf(args[1]);
    if (try rd.read()) |f| return f;
    return if (o.eof == .unbound) .nil else o.eof;
}

fn ednRead(args: []Value) E!Value {
    try arity(args, 2, 2, "edn-read*");
    const o = try ednCfg(args[0]);
    return readFormWith(args[1], o.eof, o.cfg);
}

/// (reader-rest* r): the text left in reader r, which is then at its end.
fn readerRest(args: []Value) E!Value {
    try arity(args, 1, 1, "reader-rest*");
    if (!isReader(args[0])) return err.throwf(.IllegalArgumentException, "Cannot open <{s}> as a Reader.", .{"value"});
    const r = try src(args[0]);
    try needAll(r);
    const t = text(r);
    const p = pos(r);
    setPos(r, t.len);
    return str.fromBytes(t[p..]);
}

fn lineSeqStep(ls: *value.LazySeq) E!Value {
    const rdr = ls.a;
    const line = if (isReader(rdr)) try readLine(rdr) else try @import("interop.zig").callMethod(rdr, "readLine", &.{});
    if (line == .nil) return .nil;
    return coll.cons(line, try seq.lazy(lineSeqStep, rdr, .nil, .nil));
}

fn lineSeqF(args: []Value) E!Value {
    try arity(args, 1, 1, "line-seq");
    const rdr = args[0];
    const line = if (isReader(rdr)) try readLine(rdr) else try @import("interop.zig").callMethod(rdr, "readLine", &.{});
    if (line == .nil) return .nil;
    return coll.cons(line, try seq.lazy(lineSeqStep, rdr, .nil, .nil));
}

pub const entries = [_]Entry{
    .{ .name = "reader-rest*", .f = readerRest, .internal = true },
    .{ .name = "edn-read-string*", .f = ednReadString, .internal = true },
    .{ .name = "edn-read*", .f = ednRead, .internal = true },
    .{ .name = "read-line", .f = readLineF },
    .{ .name = "line-seq", .f = lineSeqF },
    .{ .name = "read", .f = readF },
    .{ .name = "read+string", .f = readPlusString },
    .{ .name = "string-reader*", .f = stringReaderF, .internal = true },
};
