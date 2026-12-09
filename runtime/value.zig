//! Values: a tagged 64-bit word (docs/index.html#values). The low three
//! bits say what the word holds:
//!   000  pointer to a heap object, which starts with an Obj header
//!   001  fixnum, a long that fits in 61 bits; larger longs are boxed
//!   010  character (a UTF-16 unit or code point, bits 3 and up)
//!   011  constants: nil, false, true and the runtime's sentinels
//! nil is 0b00011 and false 0b01011, so truthiness is one mask and compare.
const std = @import("std");

pub const Value = enum(u64) {
    nil = 0b00011,
    false = 0b01011,
    true = 0b10011,
    /// A var with no root, a missing map entry, an absent default.
    unbound = 0b11011,
    /// Returned by recur: the loop or fn re-enters with the new bindings.
    recur = 0b100011,
    /// Returned by VM/JIT handlers when an exception is pending in err.thrown.
    thrown = 0b101011,
    _,

    pub inline fn bits(v: Value) u64 {
        return @backingInt(v);
    }
    pub inline fn from(b: u64) Value {
        return @fromBackingInt(@intCast(b));
    }
    pub inline fn truthy(v: Value) bool {
        return (v.bits() & ~@as(u64, 8)) != 3;
    }
    pub inline fn isObj(v: Value) bool {
        return v.bits() & 7 == 0;
    }
    pub inline fn obj(v: Value) *Obj {
        std.debug.assert(v.isObj());
        return @ptrFromInt(v.bits());
    }
    pub inline fn isFix(v: Value) bool {
        return v.bits() & 7 == 1;
    }
    pub inline fn fix(v: Value) i64 {
        std.debug.assert(v.isFix());
        return @as(i64, @bitCast(v.bits())) >> 3;
    }
    pub inline fn isChar(v: Value) bool {
        return v.bits() & 7 == 2;
    }
    pub inline fn char(v: Value) u21 {
        return @intCast(v.bits() >> 3);
    }
    pub inline fn makeChar(c: u21) Value {
        return from((@as(u64, c) << 3) | 2);
    }
    pub inline fn fitsFix(i: i64) bool {
        return i >= fix_min and i <= fix_max;
    }
    pub inline fn makeFix(i: i64) Value {
        std.debug.assert(fitsFix(i));
        return from((@as(u64, @bitCast(i)) << 3) | 1);
    }
    pub inline fn bool_(b: bool) Value {
        return if (b) .true else .false;
    }
    pub inline fn fromObj(o: anytype) Value {
        return from(@intFromPtr(o));
    }
    /// The tag of a heap object, or null for an immediate.
    pub inline fn tag(v: Value) ?Tag {
        if (!v.isObj()) return null;
        return v.obj().tag;
    }
    pub inline fn is(v: Value, t: Tag) bool {
        return v.isObj() and v.obj().tag == t;
    }
    /// The object as its struct type; the caller has checked the tag.
    pub inline fn as(v: Value, comptime T: type) *T {
        std.debug.assert(v.is(T.tag));
        return @ptrFromInt(v.bits());
    }
};

pub const fix_min: i64 = -(1 << 60);
pub const fix_max: i64 = (1 << 60) - 1;

pub const Tag = enum(u8) {
    long,
    double,
    ratio,
    bigint,
    bigdec,
    string,
    symbol,
    keyword,
    list,
    cons,
    lazy_seq,
    chunked_cons,
    chunk,
    vector,
    vnode,
    map_entry,
    array_map,
    hash_map,
    hnode,
    cnode,
    hash_set,
    sorted_map,
    sorted_set,
    arr_seq,
    vec_seq,
    str_seq,
    range,
    fn_,
    native,
    var_,
    namespace,
    atom,
    volatile_,
    delay,
    reduced,
    exception,
    class,
    regex,
    record,
    type_inst,
    transient,
    string_builder,
    array,
    iter_seq,
    matcher,
    anode,
    shape,
    shape_map,
};

/// Every heap object starts with this header.
pub const Obj = extern struct {
    tag: Tag,
    /// Bit 0: hash computed. Bit 1: GC mark (stage 6). Others per type.
    flags: u8 = 0,
    aux: u16 = 0,
    hash: u32 = 0,
};

pub const flag_hashed: u8 = 1;

fn Trailing(comptime Self: type, comptime Item: type) type {
    return struct {
        pub inline fn items(self: *Self) []Item {
            const base: [*]u8 = @ptrCast(self);
            const p: [*]Item = @ptrCast(@alignCast(base + @sizeOf(Self)));
            return p[0..self.len];
        }
    };
}

pub const Long = extern struct {
    pub const tag = Tag.long;
    h: Obj,
    v: i64,
};

pub const Double = extern struct {
    pub const tag = Tag.double;
    h: Obj,
    v: f64,
};

/// A ratio n/d in lowest terms, d > 1, both fitting in i64 (stage 2 keeps
/// ratios small; overflow throws ArithmeticException).
pub const Ratio = extern struct {
    pub const tag = Tag.ratio;
    h: Obj,
    n: i64,
    d: i64,
};

/// A BigInt kept as an i128 with an N suffix when printed: enough for the
/// literals and the overflow promotions the corpus uses.
pub const BigInt = extern struct {
    pub const tag = Tag.bigint;
    h: Obj,
    lo: u64,
    hi: i64,
    pub fn get(self: *BigInt) i128 {
        return (@as(i128, self.hi) << 64) | self.lo;
    }
};

/// A BigDecimal as its text and a double: printing keeps the text.
pub const BigDec = extern struct {
    pub const tag = Tag.bigdec;
    h: Obj,
    v: f64,
    text: Value,
};

/// UTF-8 bytes. units is the count of UTF-16 units, Java's length, which
/// count, subs and nth use; equal to len when the string is ASCII.
pub const Str = extern struct {
    pub const tag = Tag.string;
    h: Obj,
    len: u32,
    units: u32,
    pub const T = Trailing(Str, u8);
    pub inline fn bytes(self: *Str) []u8 {
        return T.items(self);
    }
    pub inline fn ascii(self: *Str) bool {
        return self.len == self.units;
    }
};

/// Symbols are interned when they have no metadata; base points at the
/// interned one, so equality is base == base.
pub const Symbol = extern struct {
    pub const tag = Tag.symbol;
    h: Obj,
    ns: Value, // string or nil
    name: Value, // string
    base: *Symbol,
    meta: Value,
};

pub const Keyword = extern struct {
    pub const tag = Tag.keyword;
    h: Obj,
    sym: *Symbol,
};

/// PersistentList: count kept, empty list is a List with count 0.
pub const List = extern struct {
    pub const tag = Tag.list;
    h: Obj,
    first: Value,
    rest: Value, // List
    count: u64,
    meta: Value,
};

pub const Cons = extern struct {
    pub const tag = Tag.cons;
    h: Obj,
    first: Value,
    more: Value, // a seq, or nil
    meta: Value,
};

/// A LazySeq: fn is the thunk until realised; then sv holds the realised
/// seq (nil or a seq) and fn is nil (lazy.qnt: memoOnce).
pub const LazySeq = extern struct {
    pub const tag = Tag.lazy_seq;
    h: Obj,
    fn_: Value,
    sv: Value,
    meta: Value,
    /// Native step, when fn_ is not a Clojure fn (map, filter, range...).
    step: ?*const anyopaque = null,
    a: Value = .nil,
    b: Value = .nil,
    c: Value = .nil,
    realized: bool = false,
    /// Its thunk is running, in fiber owner; another fiber that needs it
    /// waits (waited), as Clojure's LazySeq.sval is synchronized.
    realizing: bool = false,
    waited: bool = false,
    owner: u16 = 0,
};

/// An ArrayChunk: values off..end of a shared backing array, so dropping
/// the first value is a new header, not a copy.
pub const Chunk = extern struct {
    pub const tag = Tag.chunk;
    h: Obj,
    items: [*]Value,
    off: u32,
    end: u32,
    pub inline fn vals(self: *Chunk) []Value {
        return self.items[self.off..self.end];
    }
    pub inline fn count(self: *Chunk) u32 {
        return self.end - self.off;
    }
};

pub const ChunkedCons = extern struct {
    pub const tag = Tag.chunked_cons;
    h: Obj,
    chunk: Value, // Chunk
    more: Value, // seq or nil
    meta: Value,
};

/// PersistentVector: 32-way trie plus a tail of up to 32.
pub const Vector = extern struct {
    pub const tag = Tag.vector;
    h: Obj,
    count: u32,
    shift: u32,
    root: *VNode,
    tail: *VNode,
    meta: Value,
};

/// A vector trie node or tail: len slots, values in leaves, VNode
/// pointers (as Values) in branches.
pub const VNode = extern struct {
    pub const tag = Tag.vnode;
    h: Obj,
    len: u32,
    _pad: u32 = 0,
    pub const T = Trailing(VNode, Value);
    pub inline fn slots(self: *VNode) []Value {
        return T.items(self);
    }
};

pub const MapEntry = extern struct {
    pub const tag = Tag.map_entry;
    h: Obj,
    key: Value,
    val: Value,
};

/// Shared key descriptor for ShapeMap (hidden class): up to 8 distinct keys
/// in insertion order, shared by every map literal or row with those keys.
pub const Shape = extern struct {
    pub const tag = Tag.shape;
    h: Obj,
    len: u32,
    all_kw: u32, // 1 when every key is a Keyword (pointer equality)
    pub const T = Trailing(Shape, Value);
    pub inline fn keys(self: *Shape) []Value {
        return T.items(self);
    }
};

/// PersistentArrayMap backed by a shared Shape: stores only values trailing.
pub const ShapeMap = extern struct {
    pub const tag = Tag.shape_map;
    h: Obj,
    shape: *Shape,
    meta: Value,
    pub inline fn vals(self: *ShapeMap) []Value {
        const base: [*]u8 = @ptrCast(self);
        const p: [*]Value = @ptrCast(@alignCast(base + @sizeOf(ShapeMap)));
        return p[0..self.shape.len];
    }
};

/// PersistentArrayMap: up to 8 entries in insertion order.
pub const ArrayMap = extern struct {
    pub const tag = Tag.array_map;
    h: Obj,
    len: u32, // slots, twice the entries
    _pad: u32 = 0,
    meta: Value,
    pub const T = Trailing(ArrayMap, Value);
    pub inline fn kvs(self: *ArrayMap) []Value {
        return T.items(self);
    }
};

/// PersistentHashMap: a HAMT exactly as Clojure lays it out, so seq order
/// and printing match bb (docs/index.html#values).
pub const HashMap = extern struct {
    pub const tag = Tag.hash_map;
    h: Obj,
    count: u64,
    root: Value, // HNode, CNode or nil
    has_nil: bool,
    nil_val: Value,
    meta: Value,
};

/// BitmapIndexedNode: slots hold key,val pairs in bit order; a pair whose
/// key is unbound holds a child node in the val slot.
pub const HNode = extern struct {
    pub const tag = Tag.hnode;
    h: Obj,
    bitmap: u32,
    len: u32, // slots, 2 * popcount(bitmap)
    pub const T = Trailing(HNode, Value);
    pub inline fn slots(self: *HNode) []Value {
        return T.items(self);
    }
};

/// ArrayNode: a child node or nil for each of the 32 hash fragments, once a
/// bitmap node would pass 16 entries (Clojure's PersistentHashMap); an
/// assoc copies 32 slots instead of up to 64.
pub const ANode = extern struct {
    pub const tag = Tag.anode;
    h: Obj,
    count: u32, // children that are not nil
    pad: u32 = 0,
    nodes: [32]Value,
};

/// HashCollisionNode: keys with one full hash, insertion order.
pub const CNode = extern struct {
    pub const tag = Tag.cnode;
    h: Obj,
    hash: u32,
    len: u32,
    pub const T = Trailing(CNode, Value);
    pub inline fn slots(self: *CNode) []Value {
        return T.items(self);
    }
};

pub const HashSet = extern struct {
    pub const tag = Tag.hash_set;
    h: Obj,
    map: Value, // ArrayMap or HashMap of key -> key
    meta: Value,
};

/// Sorted map: a sorted array of key,val pairs, copied on change. The
/// comparator is a fn or nil for compare.
pub const SortedMap = extern struct {
    pub const tag = Tag.sorted_map;
    h: Obj,
    len: u32, // slots
    _pad: u32 = 0,
    cmp: Value,
    meta: Value,
    pub const T = Trailing(SortedMap, Value);
    pub inline fn kvs(self: *SortedMap) []Value {
        return T.items(self);
    }
};

pub const SortedSet = extern struct {
    pub const tag = Tag.sorted_set;
    h: Obj,
    map: Value, // SortedMap
    meta: Value,
};

/// A seq over a slice of values held by another object (map entries,
/// apply's rest args, a chunk).
pub const ArrSeq = extern struct {
    pub const tag = Tag.arr_seq;
    h: Obj,
    items: [*]Value,
    i: u32,
    n: u32,
    owner: Value,
    meta: Value,
};

pub const VecSeq = extern struct {
    pub const tag = Tag.vec_seq;
    h: Obj,
    vec: *Vector,
    i: u32,
    end: u32,
    meta: Value,
};

pub const StrSeq = extern struct {
    pub const tag = Tag.str_seq;
    h: Obj,
    s: *Str,
    byte: u32, // byte offset of the current char
    unit: u32, // its UTF-16 unit index
    meta: Value,
};

/// LongRange and Range: start, step and count for longs; doubles go
/// through the lazy-seq range in core.
pub const Range = extern struct {
    pub const tag = Tag.range;
    h: Obj,
    start: i64,
    step: i64,
    count: i64, // -1 for infinite
    meta: Value,
};

pub const Fn = extern struct {
    pub const tag = Tag.fn_;
    h: Obj,
    proto: *anyopaque, // *eval.FnProto
    meta: Value,
    len: u32, // closed-over values
    _pad: u32 = 0,
    pub const T = Trailing(Fn, Value);
    pub inline fn closed(self: *Fn) []Value {
        return T.items(self);
    }
};

pub const NativeFn = fn (args: []Value) error{Thrown}!Value;

pub const Native = extern struct {
    pub const tag = Tag.native;
    h: Obj,
    fp: *const anyopaque,
    name: Value, // string
    meta: Value,
    data: Value, // for partial, comp and friends
    data2: Value,
    pub inline fn f(self: *Native) *const NativeFn {
        return @ptrCast(@alignCast(self.fp));
    }
};

pub const Var = extern struct {
    pub const tag = Tag.var_;
    h: Obj,
    ns: *Namespace,
    sym: *Symbol,
    root: Value,
    meta: Value,
    dynamic: bool,
    macro: bool,
    private: bool,
    /// Set once the var's metadata no longer needs bb's built-in entry
    /// merged in (rt.varMeta).
    meta_done: bool,
    /// Set while a thread binding exists, so deref of a var never bound
    /// skips the binding stack.
    bound_count: u32,
    /// Creation order: SCI's namespace maps list vars in it (ns-interns).
    serial: u32 = 0,
};

pub const Namespace = extern struct {
    pub const tag = Tag.namespace;
    h: Obj,
    name: *Symbol,
    /// Mappings and aliases live in the runtime's tables (ns.zig).
    index: u32,
    meta: Value,
};

pub const Atom = extern struct {
    pub const tag = Tag.atom;
    h: Obj,
    val: Value,
    meta: Value,
    validator: Value,
    watches: Value, // map key -> fn
};

pub const Volatile = extern struct {
    pub const tag = Tag.volatile_;
    h: Obj,
    val: Value,
};

/// Delay, future and promise share this: fn_ runs at most once.
pub const Delay = extern struct {
    pub const tag = Tag.delay;
    h: Obj,
    fn_: Value,
    val: Value,
    err: Value,
    kind: u8, // 0 delay, 1 future, 2 promise
    done: bool,
};

pub const Reduced = extern struct {
    pub const tag = Tag.reduced;
    h: Obj,
    val: Value,
};

pub const Exception = extern struct {
    pub const tag = Tag.exception;
    h: Obj,
    class: *Class,
    msg: Value,
    data: Value,
    cause: Value,
    trace: Value = .nil,
};

/// A class or interface name the runtime knows, with its parents for
/// instance? and catch. Records and deftypes get one each.
pub const Class = extern struct {
    pub const tag = Tag.class;
    h: Obj,
    name: Value, // string
    super: Value, // Class or nil
    ifaces: Value, // vector of Class, or nil
    /// For records and deftypes: the field names vector; nil otherwise.
    fields: Value,
    /// Interface methods of a deftype or defrecord: map of keyword to fn
    /// taking this first, or nil. A reify instance holds its own map in
    /// field 0 instead (kind 2), since its methods close over locals.
    methods: Value,
    record: bool,
    kind: u8,
};

pub const Regex = extern struct {
    pub const tag = Tag.regex;
    h: Obj,
    src: Value, // string
    /// The compiled pcre2 code and its match data, made on first use.
    prog: ?*anyopaque,
    md: ?*anyopaque,
    /// Java Pattern flags given to Pattern/compile (CASE_INSENSITIVE ...).
    flags: u32,
    groups: u32,
};

/// A java.util.regex.Matcher: a regex walking one string with find.
pub const Matcher = extern struct {
    pub const tag = Tag.matcher;
    h: Obj,
    re: *Regex,
    s: Value, // string
    /// Byte offset the next find starts from.
    from: usize,
    /// The last match: a vector of byte offsets, start and end per group
    /// (-1 when unset), or nil before a match or after a failed one.
    spans: Value,
};

/// A record or deftype instance: class, fields in order, then extra keys.
pub const Record = extern struct {
    pub const tag = Tag.record;
    h: Obj,
    class: *Class,
    ext: Value, // map of extra keys or nil
    meta: Value,
    len: u32,
    _pad: u32 = 0,
    pub const T = Trailing(Record, Value);
    pub inline fn fields(self: *Record) []Value {
        return T.items(self);
    }
};

/// A transient vector, map or set: a mutable buffer owned until persistent!.
pub const Transient = extern struct {
    pub const tag = Tag.transient;
    h: Obj,
    kind: u8, // 0 vector, 1 map, 2 set
    live: bool,
    _pad: u16 = 0,
    edit: u32 = 0,
    coll: Value, // the persistent value it edits (maps and sets)
    buf: ?[*]Value, // vector items
    len: u32,
    cap: u32,
};

pub const StringBuilder = extern struct {
    pub const tag = Tag.string_builder;
    h: Obj,
    buf: ?[*]u8,
    len: u32,
    cap: u32,
};

/// A Java array (object-array, long-array, byte-array...): unboxed primitive
/// payloads for byte/char/short/int/long/float/double/boolean, Value slots
/// for Object[] and String[].
pub const Array = extern struct {
    pub const tag = Tag.array;
    h: Obj,
    kind: u8, // 0 Object, 1 long, 2 byte, 3 char, 4 double, 5 int, 6 boolean, 7 short, 8 float, 9 string
    len: u32,
    pub inline fn elemSize(kind: u8) usize {
        return switch (kind) {
            0, 9 => @sizeOf(Value),
            1 => @sizeOf(i64),
            2 => @sizeOf(u8),
            3 => @sizeOf(u16),
            4 => @sizeOf(f64),
            5 => @sizeOf(i32),
            6 => @sizeOf(u8),
            7 => @sizeOf(i16),
            8 => @sizeOf(f32),
            else => @sizeOf(Value),
        };
    }
    pub inline fn byteLen(self: *Array) usize {
        return @as(usize, self.len) * elemSize(self.kind);
    }
    pub inline fn rawBytes(self: *Array) [*]align(8) u8 {
        const base: [*]u8 = @ptrCast(self);
        return @alignCast(base + @sizeOf(Array));
    }
    pub inline fn items(self: *Array) []Value {
        std.debug.assert(self.kind == 0 or self.kind == 9);
        const p: [*]Value = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn bytes(self: *Array) []u8 {
        std.debug.assert(self.kind == 2);
        return self.rawBytes()[0..self.len];
    }
    pub inline fn i8s(self: *Array) []i8 {
        std.debug.assert(self.kind == 2);
        const p: [*]i8 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn chars(self: *Array) []u16 {
        std.debug.assert(self.kind == 3);
        const p: [*]u16 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn longs(self: *Array) []i64 {
        std.debug.assert(self.kind == 1);
        const p: [*]i64 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn ints(self: *Array) []i32 {
        std.debug.assert(self.kind == 5);
        const p: [*]i32 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn shorts(self: *Array) []i16 {
        std.debug.assert(self.kind == 7);
        const p: [*]i16 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn doubles(self: *Array) []f64 {
        std.debug.assert(self.kind == 4);
        const p: [*]f64 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn floats(self: *Array) []f32 {
        std.debug.assert(self.kind == 8);
        const p: [*]f32 = @ptrCast(self.rawBytes());
        return p[0..self.len];
    }
    pub inline fn bools(self: *Array) []u8 {
        std.debug.assert(self.kind == 6);
        return self.rawBytes()[0..self.len];
    }
};

test "truthiness" {
    try std.testing.expect(!Value.nil.truthy());
    try std.testing.expect(!Value.false.truthy());
    try std.testing.expect(Value.true.truthy());
    try std.testing.expect(Value.makeFix(0).truthy());
    try std.testing.expectEqual(@as(i64, -5), Value.makeFix(-5).fix());
    try std.testing.expectEqual(fix_min, Value.makeFix(fix_min).fix());
}
