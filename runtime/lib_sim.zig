//! Deterministic simulation runtime bridge for snabb-sim (-Dsim=true),
//! linking virke.sim into snabb so clocks, sleep, RNG, UUIDs, rolling hashes,
//! reach assertions, and unmocked-syscall / thread guards are enforced in-process.
//!
//! When compiled with -Dsim=false (production snabb), `sim_compiled` is false
//! and every guard compiles to a zero-cost comptime no-op.
const std = @import("std");
const build_options = @import("build_options");
const sys = @import("sys");
const sim = @import("sim");
const value = @import("value.zig");
const err = @import("err.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.arity;
const Value = value.Value;
const E = err.Error;

pub const sim_compiled: bool = build_options.sim;

const SimState = struct {
    kernel: *sim.SimKernel,
    rand_rng: sim.RngTree,
    uuid_rng: sim.RngTree,
    crypto_rng: sim.RngTree,
    user_rngs: [64]sim.RngTree = undefined,
    user_rng_len: usize = 0,
};

var active: ?SimState = null;

pub inline fn isActive() bool {
    if (comptime !sim_compiled) return false;
    return active != null;
}

pub fn randFloat() f64 {
    if (comptime !sim_compiled) unreachable;
    const st = &(active.?);
    const u = st.rand_rng.nextU64() >> 11; // 53 bits of precision
    return @as(f64, @floatFromInt(u)) * (1.0 / 9007199254740992.0);
}

pub fn randUuidBytes(out: []u8) void {
    if (comptime !sim_compiled) unreachable;
    active.?.uuid_rng.bytes(out);
}

pub fn randCryptoBytes(out: []u8) void {
    if (comptime !sim_compiled) unreachable;
    active.?.crypto_rng.bytes(out);
}

pub fn advanceMs(ms: u64) void {
    if (comptime !sim_compiled) unreachable;
    if (active) |*st| {
        st.kernel.clock.advanceBy(ms * std.time.ns_per_ms);
        st.kernel.transport.deliverDue(st.kernel.clock.now_ns) catch {};
    }
}

pub fn guardSyscall(op: []const u8) E!void {
    if (comptime !sim_compiled) return;
    if (active != null) {
        return err.throwf(.RuntimeException, ":sim/unmocked-syscall ({s} is forbidden while snabb.sim is active)", .{op});
    }
}

pub fn guardThread() E!void {
    if (comptime !sim_compiled) return;
    if (active != null) {
        return err.throwf(.RuntimeException, ":sim/thread-forbidden (spawning OS/fiber threads is forbidden while snabb.sim is active)", .{});
    }
}

fn requireActive() E!*SimState {
    if (comptime !sim_compiled) {
        return err.throwf(.RuntimeException, ":sim/disabled (rebuild snabb with -Dsim=true to enable snabb.sim)", .{});
    }
    return &(active orelse return err.throwf(.RuntimeException, ":sim/inactive (call (snabb.sim/init! seed) first)", .{}));
}

fn stopInternal() void {
    if (comptime !sim_compiled) return;
    if (active) |*st| {
        st.kernel.deinit();
        active = null;
    }
}

/// (sim-enabled?*) -> bool
fn simEnabledF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-enabled?*");
    return Value.bool_(sim_compiled);
}

/// (sim-active?*) -> bool
fn simActiveF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-active?*");
    return Value.bool_(isActive());
}

/// (sim-init!* seed) -> true
fn simInitF(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-init!*");
    if (comptime !sim_compiled) {
        return err.throwf(.RuntimeException, ":sim/disabled (rebuild snabb with -Dsim=true)", .{});
    }
    const seed_i = try num.toLong(args[0]);
    const seed: u64 = @bitCast(seed_i);
    stopInternal();
    const k = sim.SimKernel.init(@import("raw.zig").page.stdAlloc(), .{
        .root_seed = seed,
        .profile = sim.FaultProfile.defaultProfile(),
        .trace_capacity = 4096,
        .poison_allocs = false,
    }) catch return err.throwf(.RuntimeException, ":sim/oom initializing SimKernel", .{});
    k.bind();
    active = .{
        .kernel = k,
        .rand_rng = k.forkRng("snabb-rand"),
        .uuid_rng = k.forkRng("snabb-uuid"),
        .crypto_rng = k.forkRng("snabb-crypto"),
    };
    return Value.bool_(true);
}

/// (sim-stop!*) -> nil
fn simStopF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-stop!*");
    stopInternal();
    return .nil;
}

/// (sim-now-ms*) -> long epoch ms
fn simNowMsF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-now-ms*");
    const st = try requireActive();
    return num.makeLong(st.kernel.clock.milliTimestamp());
}

/// (sim-monotonic-ns*) -> long monotonic ns
fn simMonotonicNsF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-monotonic-ns*");
    const st = try requireActive();
    return num.makeLong(@intCast(st.kernel.clock.monotonicNs()));
}

/// (sim-advance!* ms) -> new epoch ms
fn simAdvanceF(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-advance!*");
    const st = try requireActive();
    const ms = try num.toLong(args[0]);
    if (ms < 0) return err.throwf(.IllegalArgumentException, "sim/advance! requires non-negative ms", .{});
    st.kernel.clock.advanceBy(@as(u64, @intCast(ms)) * std.time.ns_per_ms);
    st.kernel.transport.deliverDue(st.kernel.clock.now_ns) catch {};
    return num.makeLong(st.kernel.clock.milliTimestamp());
}

/// (sim-wall-jump!* delta-ms) -> new epoch ms
fn simWallJumpF(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-wall-jump!*");
    const st = try requireActive();
    const dms = try num.toLong(args[0]);
    st.kernel.clock.applyWallJump(dms * std.time.ns_per_ms);
    return num.makeLong(st.kernel.clock.milliTimestamp());
}

/// (sim-fork-rng* domain-str) -> int handle
fn simForkRngF(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-fork-rng*");
    const st = try requireActive();
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "sim/fork-rng expects a string domain", .{});
    const dom = str.bytesOf(args[0]);
    if (dom.len == 0) return err.throwf(.IllegalArgumentException, "sim/fork-rng domain must be non-empty", .{});
    if (st.user_rng_len >= st.user_rngs.len) return err.throwf(.RuntimeException, ":sim/too-many-rngs", .{});
    const id = st.user_rng_len;
    st.user_rngs[id] = st.kernel.forkRng(dom);
    st.user_rng_len += 1;
    return num.makeLong(@intCast(id));
}

/// (sim-rng-u64* handle) -> signed i64 bitcast of u64
fn simRngU64F(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-rng-u64*");
    const st = try requireActive();
    const id: usize = @intCast(try num.toLong(args[0]));
    if (id >= st.user_rng_len) return err.throwf(.IllegalArgumentException, "invalid rng handle", .{});
    const v = st.user_rngs[id].nextU64();
    return num.makeLong(@bitCast(v));
}

/// (sim-rng-range* handle lo hi-excl) -> long in [lo, hi-excl)
fn simRngRangeF(args: []Value) E!Value {
    try arity(args, 3, 3, "sim-rng-range*");
    const st = try requireActive();
    const id: usize = @intCast(try num.toLong(args[0]));
    if (id >= st.user_rng_len) return err.throwf(.IllegalArgumentException, "invalid rng handle", .{});
    const lo = try num.toLong(args[1]);
    const hi = try num.toLong(args[2]);
    if (lo < 0 or hi <= lo) return err.throwf(.IllegalArgumentException, "sim-rng-range* requires 0 <= lo < hi", .{});
    const v = st.user_rngs[id].range(@intCast(lo), @intCast(hi));
    return num.makeLong(@intCast(v));
}

/// (sim-hash-update!* string) -> nil
fn simHashUpdateF(args: []Value) E!Value {
    try arity(args, 1, 1, "sim-hash-update!*");
    const st = try requireActive();
    if (!args[0].is(.string)) return err.throwf(.IllegalArgumentException, "sim-hash-update!* expects string", .{});
    st.kernel.updateHash(str.bytesOf(args[0]));
    return .nil;
}

/// (sim-state-hash*) -> signed i64 bitcast of xxHash64
fn simStateHashF(args: []Value) E!Value {
    try arity(args, 0, 0, "sim-state-hash*");
    const st = try requireActive();
    return num.makeLong(@bitCast(st.kernel.stateHash()));
}

pub const entries = [_]Entry{
    .{ .name = "sim-enabled?*", .f = simEnabledF, .internal = true },
    .{ .name = "sim-active?*", .f = simActiveF, .internal = true },
    .{ .name = "sim-init!*", .f = simInitF, .internal = true },
    .{ .name = "sim-stop!*", .f = simStopF, .internal = true },
    .{ .name = "sim-now-ms*", .f = simNowMsF, .internal = true },
    .{ .name = "sim-monotonic-ns*", .f = simMonotonicNsF, .internal = true },
    .{ .name = "sim-advance!*", .f = simAdvanceF, .internal = true },
    .{ .name = "sim-wall-jump!*", .f = simWallJumpF, .internal = true },
    .{ .name = "sim-fork-rng*", .f = simForkRngF, .internal = true },
    .{ .name = "sim-rng-u64*", .f = simRngU64F, .internal = true },
    .{ .name = "sim-rng-range*", .f = simRngRangeF, .internal = true },
    .{ .name = "sim-hash-update!*", .f = simHashUpdateF, .internal = true },
    .{ .name = "sim-state-hash*", .f = simStateHashF, .internal = true },
};
