//! Non-GC allocator wrapper: refuses at compile time to allocate any element
//! type that recursively contains `value.Value` or `value.Obj` (including
//! pointers/slices to them).
//!
//! The conservative Immix collector (gc.zig) only scans the Immix heap, the
//! native stack/registers, writable static segments, and parked fibers; it
//! never scans `page_allocator` or `smp_allocator` memory. Storing Values or
//! heap object pointers there leaves them unrooted and prone to collection
//! mid-operation. Keep Value containers in `coll.ValueList` or
//! `heap.List` / `heap.slice` / `heap.bytes` instead.
const std = @import("std");
const value = @import("value.zig");

/// True if `T` is `value.Value`, `value.Obj`, or recursively contains one
/// through structs, unions, arrays, vectors, optionals, error unions, or
/// pointers/slices. Cycle-safe via a comptime visited list.
pub fn containsValue(comptime T: type) bool {
    return containsValueSeen(T, &.{});
}

fn containsValueSeen(comptime T: type, comptime seen: []const type) bool {
    if (T == value.Value or T == value.Obj) return true;
    inline for (seen) |S| {
        if (S == T) return false;
    }
    const next_seen = seen ++ .{T};
    return switch (@typeInfo(T)) {
        .@"struct" => |s| inline for (s.field_types) |ft| {
            if (containsValueSeen(ft, next_seen)) return true;
        } else false,
        .@"union" => |u| inline for (u.field_types) |ft| {
            if (containsValueSeen(ft, next_seen)) return true;
        } else false,
        .array => |a| containsValueSeen(a.child, next_seen),
        .vector => |v| containsValueSeen(v.child, next_seen),
        .optional => |o| containsValueSeen(o.child, next_seen),
        .error_union => |eu| containsValueSeen(eu.payload, next_seen),
        .pointer => |p| containsValueSeen(p.child, next_seen),
        else => false,
    };
}

pub fn assertNoValue(comptime T: type) void {
    if (comptime containsValue(T)) {
        @compileError("non-GC allocation of " ++ @typeName(T) ++
            " is forbidden: it contains Value/Obj outside the GC heap; use coll.ValueList or heap.List/heap.slice");
    }
}

/// Comptime-checked wrapper around a non-GC `std.mem.Allocator`.
pub const Allocator = struct {
    backing: std.mem.Allocator,

    pub fn alloc(self: Allocator, comptime T: type, n: usize) std.mem.Allocator.Error![]T {
        comptime assertNoValue(T);
        return self.backing.alloc(T, n);
    }

    pub fn alignedAlloc(
        self: Allocator,
        comptime T: type,
        comptime alignment: ?std.mem.Alignment,
        n: usize,
    ) std.mem.Allocator.Error![]align(if (alignment) |a| a.toByteUnits() else @alignOf(T)) T {
        comptime assertNoValue(T);
        return self.backing.alignedAlloc(T, alignment, n);
    }

    pub fn allocSentinel(
        self: Allocator,
        comptime T: type,
        n: usize,
        comptime sentinel: T,
    ) std.mem.Allocator.Error![:sentinel]T {
        comptime assertNoValue(T);
        return self.backing.allocSentinel(T, n, sentinel);
    }

    pub fn create(self: Allocator, comptime T: type) std.mem.Allocator.Error!*T {
        comptime assertNoValue(T);
        return self.backing.create(T);
    }

    pub fn destroy(self: Allocator, ptr: anytype) void {
        comptime assertNoValue(@TypeOf(ptr));
        self.backing.destroy(ptr);
    }

    pub fn dupe(self: Allocator, comptime T: type, m: []const T) std.mem.Allocator.Error![]T {
        comptime assertNoValue(T);
        return self.backing.dupe(T, m);
    }

    pub fn dupeSentinel(
        self: Allocator,
        comptime T: type,
        m: []const T,
        comptime sentinel: T,
    ) std.mem.Allocator.Error![:sentinel]T {
        comptime assertNoValue(T);
        return self.backing.dupeSentinel(T, m, sentinel);
    }

    pub fn free(self: Allocator, memory: anytype) void {
        comptime assertNoValue(@TypeOf(memory));
        self.backing.free(memory);
    }

    pub fn realloc(self: Allocator, old_mem: anytype, new_n: usize) std.mem.Allocator.Error!@TypeOf(old_mem) {
        comptime assertNoValue(@TypeOf(old_mem));
        return self.backing.realloc(old_mem, new_n);
    }

    pub fn allocPrint(self: Allocator, comptime fmt: []const u8, args: anytype) std.mem.Allocator.Error![]u8 {
        return std.fmt.allocPrint(self.backing, fmt, args);
    }

    /// Raw `std.mem.Allocator` escape hatch solely for external byte/non-Value
    /// libraries (`std.http.Client`, `virke.facts`, `deflate`, `regex_engine`,
    /// `sys.readToEndAlloc`). Never pass to a container holding `Value`.
    pub fn stdAlloc(self: Allocator) std.mem.Allocator {
        return self.backing;
    }
};

pub const page: Allocator = .{ .backing = std.heap.page_allocator };
pub const smp: Allocator = .{ .backing = std.heap.smp_allocator };

/// Non-GC arena whose `allocator()` returns a comptime-checked `raw.Allocator`.
pub const Arena = struct {
    inner: std.heap.ArenaAllocator,

    pub fn init(backing: Allocator) Arena {
        return .{ .inner = std.heap.ArenaAllocator.init(backing.backing) };
    }

    pub fn deinit(self: Arena) void {
        self.inner.deinit();
    }

    pub fn allocator(self: *Arena) Allocator {
        return .{ .backing = self.inner.allocator() };
    }
};

/// Non-GC growable list that refuses `Value`/`Obj`-containing element types at compile time.
pub fn List(comptime T: type) type {
    comptime assertNoValue(T);
    return struct {
        inner: std.ArrayListUnmanaged(T) = .empty,

        pub const empty: @This() = .{};

        pub fn items(self: *const @This()) []T {
            return self.inner.items;
        }

        pub fn deinit(self: *@This(), a: Allocator) void {
            self.inner.deinit(a.backing);
        }

        pub fn append(self: *@This(), a: Allocator, item: T) std.mem.Allocator.Error!void {
            return self.inner.append(a.backing, item);
        }

        pub fn appendSlice(self: *@This(), a: Allocator, s: []const T) std.mem.Allocator.Error!void {
            return self.inner.appendSlice(a.backing, s);
        }

        pub fn appendNTimes(self: *@This(), a: Allocator, item: T, n: usize) std.mem.Allocator.Error!void {
            return self.inner.appendNTimes(a.backing, item, n);
        }

        pub fn ensureUnusedCapacity(self: *@This(), a: Allocator, n: usize) std.mem.Allocator.Error!void {
            return self.inner.ensureUnusedCapacity(a.backing, n);
        }

        pub fn unusedCapacitySlice(self: *@This()) []T {
            return self.inner.unusedCapacitySlice();
        }

        pub fn extendLen(self: *@This(), n: usize) void {
            self.inner.items.len += n;
        }

        pub fn pop(self: *@This()) ?T {
            return self.inner.pop();
        }

        pub fn swapRemove(self: *@This(), i: usize) T {
            return self.inner.swapRemove(i);
        }

        pub fn clearRetainingCapacity(self: *@This()) void {
            self.inner.clearRetainingCapacity();
        }

        pub fn shrinkRetainingCapacity(self: *@This(), new_len: usize) void {
            self.inner.shrinkRetainingCapacity(new_len);
        }

        pub fn toOwnedSlice(self: *@This(), a: Allocator) std.mem.Allocator.Error![]T {
            return self.inner.toOwnedSlice(a.backing);
        }

        pub fn stdList(self: *@This()) *std.ArrayListUnmanaged(T) {
            return &self.inner;
        }
    };
}

/// Non-GC AutoHashMap that refuses `Value`/`Obj`-containing keys or values at compile time.
pub fn AutoHashMap(comptime K: type, comptime V: type) type {
    comptime assertNoValue(K);
    comptime assertNoValue(V);
    return struct {
        inner: std.AutoHashMapUnmanaged(K, V) = .{},

        pub fn deinit(self: *@This(), a: Allocator) void {
            self.inner.deinit(a.backing);
        }

        pub fn get(self: *const @This(), k: K) ?V {
            return self.inner.get(k);
        }

        pub fn put(self: *@This(), a: Allocator, k: K, v: V) std.mem.Allocator.Error!void {
            return self.inner.put(a.backing, k, v);
        }
    };
}

/// Non-GC StringHashMap that refuses `Value`/`Obj`-containing values at compile time.
pub fn StringHashMap(comptime V: type) type {
    comptime assertNoValue(V);
    return struct {
        inner: std.StringHashMapUnmanaged(V) = .empty,

        pub const empty: @This() = .{};

        pub fn deinit(self: *@This(), a: Allocator) void {
            self.inner.deinit(a.backing);
        }

        pub fn count(self: *const @This()) usize {
            return self.inner.count();
        }

        pub fn get(self: *const @This(), k: []const u8) ?V {
            return self.inner.get(k);
        }

        pub fn put(self: *@This(), a: Allocator, k: []const u8, v: V) std.mem.Allocator.Error!void {
            return self.inner.put(a.backing, k, v);
        }
    };
}

test "raw.containsValue catches direct, nested, union, array, optional and pointer Value/Obj types" {
    const Direct = struct { slot: usize, v: value.Value };
    const Nested = struct { inner: struct { opt: ?value.Value } };
    const Tagged = union(enum) { idx: usize, constant: value.Value };
    const Row = struct { vals: [32]value.Value, mask: u32 };
    const SymHolder = struct { sym: *value.Symbol };
    const SafeNode = struct { next: ?*@This(), len: usize, data: []const u8 };
    const SafeOpaque = struct { prog: *anyopaque, groups: u32 };

    comptime {
        std.debug.assert(containsValue(value.Value));
        std.debug.assert(containsValue(?value.Value));
        std.debug.assert(containsValue([4]value.Value));
        std.debug.assert(containsValue([]value.Value));
        std.debug.assert(containsValue([]const value.Value));
        std.debug.assert(containsValue(*value.Value));
        std.debug.assert(containsValue(*const value.Value));
        std.debug.assert(containsValue(error{Oom}!value.Value));
        std.debug.assert(containsValue(Direct));
        std.debug.assert(containsValue(Nested));
        std.debug.assert(containsValue(Tagged));
        std.debug.assert(containsValue(Row));
        std.debug.assert(containsValue(value.Obj));
        std.debug.assert(containsValue(*value.Obj));
        std.debug.assert(containsValue(*value.Symbol));
        std.debug.assert(containsValue(value.Str));
        std.debug.assert(containsValue(*value.Str));
        std.debug.assert(containsValue(SymHolder));

        std.debug.assert(!containsValue(u8));
        std.debug.assert(!containsValue(u64));
        std.debug.assert(!containsValue([]const u8));
        std.debug.assert(!containsValue(?[*:0]const u8));
        std.debug.assert(!containsValue(*anyopaque));
        std.debug.assert(!containsValue(SafeNode));
        std.debug.assert(!containsValue(SafeOpaque));
        std.debug.assert(!containsValue(std.http.Header));
    }

    var arena = Arena.init(.{ .backing = std.testing.allocator });
    defer arena.deinit();
    const a = arena.allocator();
    const bs = try a.alloc(u8, 16);
    @memset(bs, 0x2a);
    try std.testing.expectEqual(@as(usize, 16), bs.len);

    var list: List(u32) = .empty;
    defer list.deinit(.{ .backing = std.testing.allocator });
    try list.append(.{ .backing = std.testing.allocator }, 42);
    try std.testing.expectEqual(@as(?u32, 42), list.pop());
}
