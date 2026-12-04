//! Symbols and keywords (interned), namespaces and vars (vars.qnt: def
//! keeps the var, so callers see the new value; ns-unmap then def makes a
//! new var). The intern table is sized once (limits.intern_slots).
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const err = @import("err.zig");
const str = @import("str.zig");
const hash = @import("hash.zig");
const limits = @import("limits.zig");
const coll = @import("coll.zig");
const Value = value.Value;
const E = err.Error;

pub var syms: []?*value.Symbol = &.{};
pub var syms_count: u32 = 0;
pub var kws: []?*value.Keyword = &.{};
pub var kws_count: u32 = 0;

pub fn init() !void {
    const p: [*]?*value.Symbol = @ptrCast(@alignCast(try heap.bytes(limits.intern_slots * 8)));
    syms = p[0..limits.intern_slots];
    @memset(syms, null);
    const q: [*]?*value.Keyword = @ptrCast(@alignCast(try heap.bytes(limits.intern_slots * 8)));
    kws = q[0..limits.intern_slots];
    @memset(kws, null);
}

fn nameHash(ns: ?[]const u8, name: []const u8) u32 {
    var h = std.hash.Wyhash.init(0);
    if (ns) |n| {
        h.update(n);
        h.update("/");
    }
    h.update(name);
    return @truncate(h.final());
}

fn strEq(v: Value, s: ?[]const u8) bool {
    if (s) |b| {
        if (v == .nil) return false;
        return std.mem.eql(u8, v.as(value.Str).bytes(), b);
    }
    return v == .nil;
}

/// The interned symbol ns/name.
pub fn intern(ns: ?[]const u8, name: []const u8) E!*value.Symbol {
    const mask = syms.len - 1;
    var i = nameHash(ns, name) & mask;
    var probes: usize = 0;
    while (syms[i]) |s| : (i = (i + 1) & mask) {
        probes += 1;
        std.debug.assert(probes <= syms.len);
        if (strEq(s.name, name) and strEq(s.ns, ns)) return s;
    }
    if (syms_count * 2 >= syms.len) return err.throwf(.OutOfMemoryError, "too many symbols (limits.intern_slots)", .{});
    const ns_val = if (ns) |n| try str.fromBytes(n) else Value.nil;
    const name_val = try str.fromBytes(name);
    const s = try heap.alloc(value.Symbol, 0);
    s.ns = ns_val;
    s.name = name_val;
    s.base = s;
    s.meta = .nil;
    syms[i] = s;
    syms_count += 1;
    return s;
}

pub fn internV(ns: Value, name: Value) E!*value.Symbol {
    return intern(if (ns == .nil) null else ns.as(value.Str).bytes(), name.as(value.Str).bytes());
}

/// A symbol from text, splitting ns/name at the first slash (but / alone
/// and clojure.core// are names).
pub fn symbolFromText(t: []const u8) E!Value {
    return Value.fromObj(try internText(t));
}

pub fn internText(t: []const u8) E!*value.Symbol {
    if (t.len > 1) {
        if (std.mem.indexOfScalar(u8, t, '/')) |i| {
            if (i > 0 and i + 1 < t.len) return intern(t[0..i], t[i + 1 ..]);
        }
    }
    return intern(null, t);
}

pub fn sym(name: []const u8) E!Value {
    return Value.fromObj(try intern(null, name));
}

pub fn keywordSym(s: *value.Symbol) E!Value {
    const base = s.base;
    const mask = kws.len - 1;
    var i: usize = @intCast((@intFromPtr(base) >> 4) & mask);
    var probes: usize = 0;
    while (kws[i]) |k| : (i = (i + 1) & mask) {
        probes += 1;
        std.debug.assert(probes <= kws.len);
        if (k.sym == base) return Value.fromObj(k);
    }
    if (kws_count * 2 >= kws.len) return err.throwf(.OutOfMemoryError, "too many keywords (limits.intern_slots)", .{});
    const k = try heap.alloc(value.Keyword, 0);
    k.sym = base;
    kws[i] = k;
    kws_count += 1;
    return Value.fromObj(k);
}

pub fn keyword(ns: Value, name: Value) E!Value {
    return keywordSym(try internV(ns, name));
}

pub fn kw(text: []const u8) E!Value {
    return keywordSym(try internText(text));
}

pub fn symName(v: Value) []u8 {
    return v.as(value.Symbol).name.as(value.Str).bytes();
}

pub fn symNs(v: Value) ?[]u8 {
    const n = v.as(value.Symbol).ns;
    if (n == .nil) return null;
    return n.as(value.Str).bytes();
}

// ---------------------------------------------------------------- namespaces

/// A symbol-keyed table, open addressing on the interned symbol pointer,
/// grown by doubling (namespaces gain vars as code loads).
pub const SymTable = struct {
    keys: []?*value.Symbol = &.{},
    vals: []Value = &.{},
    count: u32 = 0,

    fn slot(self: *SymTable, k: *value.Symbol) usize {
        const mask = self.keys.len - 1;
        var i: usize = @intCast((@intFromPtr(k) >> 4) & mask);
        while (self.keys[i]) |x| : (i = (i + 1) & mask) {
            if (x == k) return i;
        }
        return i;
    }
    pub fn get(self: *SymTable, k: *value.Symbol) ?Value {
        if (self.keys.len == 0) return null;
        const i = self.slot(k.base);
        if (self.keys[i] == null) return null;
        return self.vals[i];
    }
    pub fn put(self: *SymTable, k: *value.Symbol, v: Value) E!void {
        if ((self.count + 1) * 2 > self.keys.len) try self.grow();
        const i = self.slot(k.base);
        if (self.keys[i] == null) self.count += 1;
        self.keys[i] = k.base;
        self.vals[i] = v;
        @import("gc.zig").writeBarrier(@intFromPtr(self.keys.ptr));
        @import("gc.zig").writeBarrier(@intFromPtr(self.vals.ptr));
    }
    pub fn remove(self: *SymTable, k: *value.Symbol) E!void {
        if (self.get(k) == null) return;
        // Rebuild without k: removal is rare (ns-unmap).
        const old_k = self.keys;
        const old_v = self.vals;
        self.keys = &.{};
        self.vals = &.{};
        self.count = 0;
        try self.grow();
        for (old_k, old_v) |x, v| {
            if (x) |s| if (s != k.base) try self.put(s, v);
        }
    }
    fn grow(self: *SymTable) E!void {
        const n = @max(16, self.keys.len * 2);
        const kp: [*]?*value.Symbol = @ptrCast(@alignCast(try heap.bytes(n * 8)));
        const vp: [*]Value = @ptrCast(@alignCast(try heap.bytes(n * 8)));
        const old_k = self.keys;
        const old_v = self.vals;
        self.keys = kp[0..n];
        self.vals = vp[0..n];
        @memset(self.keys, null);
        self.count = 0;
        for (old_k, old_v) |x, v| {
            if (x) |s| {
                const i = self.slot(s);
                self.keys[i] = s;
                self.vals[i] = v;
                self.count += 1;
            }
        }
        @import("gc.zig").writeBarrier(@intFromPtr(kp));
        @import("gc.zig").writeBarrier(@intFromPtr(vp));
    }
};

pub const NsData = struct {
    ns: *value.Namespace,
    mappings: SymTable = .{},
    aliases: SymTable = .{},
    /// Symbols excluded from clojure.core by :refer-clojure :exclude.
    excludes: SymTable = .{},
    refer_core: bool = true,
    /// A sci.core context's namespace (sandbox-ns*): no implicit
    /// clojure.core, and a def there never makes a macro (only the
    /// context's own checked defmacro does, through set-macro*).
    sandbox: bool = false,
    /// remove-ns drops a namespace from the table but keeps its slot (and
    /// name, for aliases still pointing at it), so indexes stay stable.
    removed: bool = false,
};

pub const ns_max = 1024;
pub var nss: [ns_max]NsData = undefined;
pub var ns_count: u32 = 0;

pub var core: *value.Namespace = undefined;
pub var user: *value.Namespace = undefined;

pub fn data(n: *value.Namespace) *NsData {
    std.debug.assert(n.index < ns_count);
    return &nss[n.index];
}

pub fn findNs(name: *value.Symbol) ?*value.Namespace {
    var i: u32 = 0;
    while (i < ns_count) : (i += 1) {
        if (nss[i].ns.name == name.base and !nss[i].removed) return nss[i].ns;
    }
    return null;
}

pub fn findOrCreateNs(name: *value.Symbol) E!*value.Namespace {
    if (findNs(name)) |n| return n;
    if (ns_count == ns_max) return err.throwf(.IllegalStateException, "too many namespaces (ns_max)", .{});
    const n = try heap.alloc(value.Namespace, 0);
    n.name = name.base;
    n.index = ns_count;
    n.meta = .nil;
    nss[ns_count] = .{ .ns = n };
    ns_count += 1;
    return n;
}

pub fn removeNs(name: *value.Symbol) bool {
    var i: u32 = 0;
    while (i < ns_count) : (i += 1) {
        if (nss[i].ns.name == name.base and !nss[i].removed) {
            nss[i].removed = true;
            return true;
        }
    }
    return false;
}

pub fn allNs() []NsData {
    return nss[0..ns_count];
}

pub fn nsName(n: *value.Namespace) []u8 {
    return n.name.name.as(value.Str).bytes();
}

/// Vars made so far, numbering them in creation order (Var.serial).
pub var var_serial: u32 = 0;

/// The var ns/sym, created unbound if absent (def, declare, intern).
pub fn internVar(n: *value.Namespace, s: *value.Symbol) E!*value.Var {
    const d = data(n);
    if (d.mappings.get(s)) |m| {
        if (m.is(.var_) and m.as(value.Var).ns == n) return m.as(value.Var);
    }
    const v = try heap.alloc(value.Var, 0);
    var_serial += 1;
    v.* = .{ .h = .{ .tag = .var_ }, .ns = n, .sym = s.base, .root = .unbound, .meta = .nil, .dynamic = false, .macro = false, .private = false, .meta_done = false, .bound_count = 0, .serial = var_serial };
    try d.mappings.put(s, Value.fromObj(v));
    return v;
}

/// A var defined from Zig: ns/name with a root value.
pub fn defNative(n: *value.Namespace, name: []const u8, root: Value) E!*value.Var {
    const v = try internVar(n, try intern(null, name));
    if (v.root != .unbound) @import("eval.zig").varChanged(v);
    v.root = root;
    @import("gc.zig").writeBarrier(@intFromPtr(v));
    return v;
}

pub fn init2() !void {
    core = try findOrCreateNs(try intern(null, "clojure.core"));
    data(core).refer_core = false;
    user = try findOrCreateNs(try intern(null, "user"));
}

/// Resolve an unqualified symbol in ns: own mappings, then clojure.core.
pub fn lookup(n: *value.Namespace, s: *value.Symbol) ?Value {
    const d = data(n);
    if (d.mappings.get(s)) |m| return m;
    if (d.refer_core and d.excludes.get(s) == null) {
        if (data(core).mappings.get(s)) |m| {
            if (m.is(.var_) and !m.as(value.Var).private) return m;
        }
    }
    return null;
}

/// The namespace an alias or full name denotes in ns.
pub fn resolveNs(n: *value.Namespace, s: *value.Symbol) ?*value.Namespace {
    if (data(n).aliases.get(s)) |a| return a.as(value.Namespace);
    return findNs(s);
}
