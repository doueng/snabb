//! ARM64 (aarch64) baseline JIT compiler for fastbb's register bytecode (vm.Code).
//!
//! Compiles hot or looping bytecode functions directly into native aarch64
//! machine code in W^X mmap slabs. Caches the hottest frame slots (r0..r4) in
//! callee-saved registers x24..x28, keeps the fiber preemption countdown in x23,
//! emits direct tagged-fixnum arithmetic with hardware overflow checks (b.vs),
//! and emits direct native `bl` calls for self-recursion.
const std = @import("std");
const sys = @import("sys.zig");
const builtin = @import("builtin");
const posix = std.posix;
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const rt = @import("rt.zig");
const eval = @import("eval.zig");
const vm = @import("vm.zig");
const limits = @import("limits.zig");
const Value = value.Value;

pub const JitFn = *const fn (fr: [*]Value, cl: ?*value.Fn, code: *const vm.Code) callconv(.c) Value;

/// Unique non-zero token per process; never stored in image.zig:roots, so any
/// JitFn pointer left over in a mapped core or namespace image has
/// jit_gen != process_gen and is safely recompiled in this process.
pub var process_gen: u32 = 0;
var disabled: ?bool = null;

pub fn enabled() bool {
    if (builtin.cpu.arch != .aarch64) return false;
    if (process_gen == 0) {
        const pid: u64 = @intCast(std.os.linux.getpid());
        const ns: u64 = @truncate(@as(u128, @bitCast(sys.nanoTimestamp())));
        const g: u32 = @truncate((pid *% 0x9E37_79B9) ^ ns ^ (ns >> 32));
        process_gen = if (g == 0) 1 else g;
    }
    if (disabled == null) {
        disabled = std.c.getenv("FBB_NO_JIT") != null;
    }
    return !disabled.?;
}

// ---------------------------------------------------------------- W^X slab allocator

const slab_bytes: usize = 256 << 10; // 256 KB per slab (memcap-friendly)
const max_slabs = 32;

var slabs: [max_slabs]?[]align(std.heap.page_size_min) u8 = @splat(null);
var cur_slab: usize = 0;
var cur_off: usize = 0;

fn flushIcache(start: usize, len: usize) void {
    if (builtin.cpu.arch != .aarch64) return;
    // Read minimum D-cache and I-cache line sizes from CTR_EL0.
    var ctr: u64 = 0;
    asm volatile ("mrs %[ctr], ctr_el0"
        : [ctr] "=r" (ctr),
    );
    const dmin = @as(usize, 4) << @intCast((ctr >> 16) & 0xF);
    const imin = @as(usize, 4) << @intCast(ctr & 0xF);
    const end = start + len;
    var p = start & ~(dmin - 1);
    while (p < end) : (p += dmin) {
        asm volatile ("dc cvau, %[p]"
            :
            : [p] "r" (p),
            : .{ .memory = true });
    }
    asm volatile ("dsb ish" ::: .{ .memory = true });
    p = start & ~(imin - 1);
    while (p < end) : (p += imin) {
        asm volatile ("ic ivau, %[p]"
            :
            : [p] "r" (p),
            : .{ .memory = true });
    }
    asm volatile ("dsb ish\nisb" ::: .{ .memory = true });
}

fn installCode(words: []const u32) ?JitFn {
    const byte_len = std.mem.alignForward(usize, words.len * 4, 16);
    if (byte_len > slab_bytes) return null;
    if (slabs[cur_slab] == null or cur_off + byte_len > slab_bytes) {
        if (slabs[cur_slab] != null) {
            if (cur_slab + 1 >= max_slabs) return null;
            cur_slab += 1;
        }
        const mem = posix.mmap(
            null,
            slab_bytes,
            .{ .READ = true, .WRITE = true },
            .{ .TYPE = .PRIVATE, .ANONYMOUS = true },
            -1,
            0,
        ) catch return null;
        slabs[cur_slab] = mem;
        cur_off = 0;
    }
    const slab = slabs[cur_slab].?;
    // W^X: make RW while writing, then RX after icache flush.
    sys.mprotect(slab, .{ .READ = true, .WRITE = true }) catch return null;
    const dst = slab[cur_off .. cur_off + words.len * 4];
    @memcpy(dst, std.mem.sliceAsBytes(words));
    flushIcache(@intFromPtr(dst.ptr), words.len * 4);
    sys.mprotect(slab, .{ .READ = true, .EXEC = true }) catch return null;
    cur_off += byte_len;
    return @ptrCast(@alignCast(dst.ptr));
}

// ---------------------------------------------------------------- C-ABI runtime stubs

fn stubPrim1(v: *value.Var, a: Value) callconv(.c) Value {
    return eval.primSlowPub(v, &.{a}) catch return .thrown;
}

fn stubPrim2(v: *value.Var, a: Value, b: Value) callconv(.c) Value {
    return eval.primSlowPub(v, &.{ a, b }) catch return .thrown;
}

fn stubJmpCmp(v: *value.Var, a: Value, b: Value, want_kind: u32) callconv(.c) u64 {
    const r = eval.primSlowPub(v, &.{ a, b }) catch return 2; // 2 = thrown
    const orig_op = eval.primOpOfVar(v);
    const orig_kind: u32 = switch (orig_op) {
        .lt => 0,
        .le => 1,
        .gt => 2,
        .ge => 3,
        else => want_kind,
    };
    const take = if (orig_kind == want_kind) r.truthy() else !r.truthy();
    return if (take) 1 else 0;
}

fn stubTick(cl: ?*value.Fn) callconv(.c) u64 {
    eval.tickForcePub(cl) catch return 1;
    return 0;
}

fn stubDerefVar(v: *value.Var) callconv(.c) Value {
    return eval.derefVarPub(v) catch return .thrown;
}

fn stubKwGet(node: *eval.Node, c: Value, nf: Value) callconv(.c) Value {
    const x = node.kw_get;
    if (c.is(.shape_map)) {
        const sm = c.as(value.ShapeMap);
        if (sm.shape == x.ic.shape) return sm.vals()[x.ic.idx];
        const idx_opt = coll.shapeIndex(sm.shape, x.kw) catch return .thrown;
        if (idx_opt) |idx| {
            x.ic.shape = sm.shape;
            x.ic.idx = @intCast(idx);
            return sm.vals()[idx];
        }
        return nf;
    }
    return rt.get(c, x.kw, nf) catch return .thrown;
}

fn stubShapeMap(shape: *value.Shape, vals: [*]const Value, n: usize) callconv(.c) Value {
    return coll.shapeMap(shape, vals[0..n], .nil) catch return .thrown;
}

fn stubCallVar(v: *value.Var, fr: [*]Value, packed_bc: u64, base_regs: u32) callconv(.c) Value {
    const f = if (v.bound_count == 0 and v.root != .unbound) v.root else (eval.derefVarPub(v) catch return .thrown);
    const b: u8 = @truncate(packed_bc);
    const c: u8 = @truncate(packed_bc >> 8);
    return vm.callFromFrame(f, fr, b, c, base_regs) catch return .thrown;
}

fn stubCallVar1(v: *value.Var, fr: [*]Value, b: u8, base_regs: u32) callconv(.c) Value {
    const f = if (v.bound_count == 0 and v.root != .unbound) v.root else (eval.derefVarPub(v) catch return .thrown);
    return vm.callFromFrame(f, fr, b, 1, base_regs) catch return .thrown;
}

fn stubCallFn1(f: *value.Fn, fr: [*]Value, b: u8, base_regs: u32) callconv(.c) Value {
    return vm.callFromFrame(Value.fromObj(f), fr, b, 1, base_regs) catch return .thrown;
}

fn stubCallReg(fr: [*]Value, b: u8, c: u8, base_regs: u32) callconv(.c) Value {
    const f = fr[b];
    if (b >= base_regs) fr[b] = .nil;
    return vm.callFromFrame(f, fr, b + 1, c, base_regs) catch return .thrown;
}

fn stubEvalNode(node: *eval.Node, fr: [*]Value, cl: ?*value.Fn) callconv(.c) Value {
    return eval.ev(node, fr, cl) catch return .thrown;
}

fn stubOverflow() callconv(.c) Value {
    _ = err.throwf(.StackOverflowError, "", .{}) catch {};
    return .thrown;
}

// ---------------------------------------------------------------- ARM64 assembler

const R = struct {
    const x0: u5 = 0;
    const x1: u5 = 1;
    const x2: u5 = 2;
    const x3: u5 = 3;
    const x9: u5 = 9;
    const x10: u5 = 10;
    const x11: u5 = 11;
    const x12: u5 = 12;
    const x13: u5 = 13;
    const x14: u5 = 14;
    const x15: u5 = 15;
    const x16: u5 = 16;
    const x17: u5 = 17;
    // Callee-saved pinned VM state:
    const fr: u5 = 19; // [*]Value
    const cl: u5 = 20; // ?*value.Fn
    const code: u5 = 21; // *const vm.Code
    const prims_ptr: u5 = 22; // *const bool (&eval.prims_intact)
    const ticks: u5 = 23; // preemption countdown
    // Cached frame slots r0..r4:
    const r0: u5 = 24;
    const r1: u5 = 25;
    const r2: u5 = 26;
    const r3: u5 = 27;
    const r4: u5 = 28;
    const fp: u5 = 29;
    const lr: u5 = 30;
    const sp: u5 = 31;
    const xzr: u5 = 31;
};

const Cond = enum(u4) {
    eq = 0,
    ne = 1,
    lo = 3,
    vs = 6,
    vc = 7,
    ge = 10,
    lt = 11,
    gt = 12,
    le = 13,
};

const cached_slots: u32 = 5;

const PatchKind = enum { b, b_cond, cbz, cbnz, bl };
const Patch = struct {
    at: u32,
    target_bc: u32,
    kind: PatchKind,
    cond: Cond = .eq,
    reg: u5 = 0,
};

const Asm = struct {
    buf: [8192]u32 = undefined,
    len: u32 = 0,
    failed: bool = false,

    fn emit(self: *Asm, insn: u32) u32 {
        if (self.len >= self.buf.len) {
            self.failed = true;
            return 0;
        }
        const i = self.len;
        self.buf[i] = insn;
        self.len += 1;
        return i;
    }

    fn mov(self: *Asm, rd: u5, rm: u5) void {
        if (rd == rm) return;
        _ = self.emit(0xAA00_03E0 | (@as(u32, rm) << 16) | rd);
    }

    fn movImm64(self: *Asm, rd: u5, imm: u64) void {
        const w0: u32 = @truncate(imm & 0xFFFF);
        const w1: u32 = @truncate((imm >> 16) & 0xFFFF);
        const w2: u32 = @truncate((imm >> 32) & 0xFFFF);
        const w3: u32 = @truncate((imm >> 48) & 0xFFFF);
        // MOVZ rd, w0, lsl #0
        _ = self.emit(0xD280_0000 | (w0 << 5) | rd);
        if (w1 != 0) _ = self.emit(0xF2A0_0000 | (w1 << 5) | rd);
        if (w2 != 0) _ = self.emit(0xF2C0_0000 | (w2 << 5) | rd);
        if (w3 != 0) _ = self.emit(0xF2E0_0000 | (w3 << 5) | rd);
    }

    fn addImm(self: *Asm, rd: u5, rn: u5, imm12: u12) void {
        _ = self.emit(0x9100_0000 | (@as(u32, imm12) << 10) | (@as(u32, rn) << 5) | rd);
    }
    fn addsImm(self: *Asm, rd: u5, rn: u5, imm12: u12) void {
        _ = self.emit(0xB100_0000 | (@as(u32, imm12) << 10) | (@as(u32, rn) << 5) | rd);
    }
    fn subImm(self: *Asm, rd: u5, rn: u5, imm12: u12) void {
        _ = self.emit(0xD100_0000 | (@as(u32, imm12) << 10) | (@as(u32, rn) << 5) | rd);
    }
    fn subsImm(self: *Asm, rd: u5, rn: u5, imm12: u12) void {
        _ = self.emit(0xF100_0000 | (@as(u32, imm12) << 10) | (@as(u32, rn) << 5) | rd);
    }
    fn cmpImm(self: *Asm, rn: u5, imm12: u12) void {
        self.subsImm(R.xzr, rn, imm12);
    }

    fn addsReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0xAB00_0000 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn subsReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0xEB00_0000 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn cmpReg(self: *Asm, rn: u5, rm: u5) void {
        self.subsReg(R.xzr, rn, rm);
    }

    fn andReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0x8A00_0000 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn orrReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0xAA00_0000 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn eorReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0xCA00_0000 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }

    /// AND rd, rn, #7
    fn andImm7(self: *Asm, rd: u5, rn: u5) void {
        _ = self.emit(0x9240_0800 | (@as(u32, rn) << 5) | rd);
    }
    /// TST rn, #7 (ANDS xzr, rn, #7)
    fn tstImm7(self: *Asm, rn: u5) void {
        _ = self.emit(0xF240_081F | (@as(u32, rn) << 5));
    }
    /// EOR rd, rn, #1
    fn eorImm1(self: *Asm, rd: u5, rn: u5) void {
        _ = self.emit(0xD240_0000 | (@as(u32, rn) << 5) | rd);
    }
    /// ORR rd, rn, #1
    fn orrImm1(self: *Asm, rd: u5, rn: u5) void {
        _ = self.emit(0xB240_0000 | (@as(u32, rn) << 5) | rd);
    }
    /// AND rd, rn, #~8 (clears bit 3; for Value.truthy: (v & ~8) != 3)
    fn andImmNot8(self: *Asm, rd: u5, rn: u5) void {
        // N=1, immr=60 (0b111100), imms=62 (0b111110)
        _ = self.emit(0x927C_F800 | (@as(u32, rn) << 5) | rd);
    }

    fn mulReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0x9B00_7C00 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn smulhReg(self: *Asm, rd: u5, rn: u5, rm: u5) void {
        _ = self.emit(0x9B40_7C00 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn asrImm(self: *Asm, rd: u5, rn: u5, sh: u6) void {
        _ = self.emit(0x9340_FC00 | (@as(u32, sh) << 16) | (@as(u32, rn) << 5) | rd);
    }
    fn lslImm(self: *Asm, rd: u5, rn: u5, sh: u6) void {
        const immr: u32 = @intCast((64 - @as(u32, sh)) & 63);
        const imms: u32 = @intCast(63 - @as(u32, sh));
        _ = self.emit(0xD340_0000 | (immr << 16) | (imms << 10) | (@as(u32, rn) << 5) | rd);
    }

    fn ldr64(self: *Asm, reg: u5, rn: u5, off_bytes: u32) void {
        std.debug.assert(off_bytes % 8 == 0 and off_bytes / 8 < 4096);
        _ = self.emit(0xF940_0000 | ((off_bytes / 8) << 10) | (@as(u32, rn) << 5) | reg);
    }
    fn str64(self: *Asm, reg: u5, rn: u5, off_bytes: u32) void {
        std.debug.assert(off_bytes % 8 == 0 and off_bytes / 8 < 4096);
        _ = self.emit(0xF900_0000 | ((off_bytes / 8) << 10) | (@as(u32, rn) << 5) | reg);
    }
    fn ldr32(self: *Asm, reg: u5, rn: u5, off_bytes: u32) void {
        std.debug.assert(off_bytes % 4 == 0 and off_bytes / 4 < 4096);
        _ = self.emit(0xB940_0000 | ((off_bytes / 4) << 10) | (@as(u32, rn) << 5) | reg);
    }
    fn str32(self: *Asm, reg: u5, rn: u5, off_bytes: u32) void {
        std.debug.assert(off_bytes % 4 == 0 and off_bytes / 4 < 4096);
        _ = self.emit(0xB900_0000 | ((off_bytes / 4) << 10) | (@as(u32, rn) << 5) | reg);
    }
    fn ldrb(self: *Asm, reg: u5, rn: u5, off_bytes: u12) void {
        _ = self.emit(0x3940_0000 | (@as(u32, off_bytes) << 10) | (@as(u32, rn) << 5) | reg);
    }

    fn stpPre(self: *Asm, r1: u5, r2: u5, rn: u5, off_bytes: i32) void {
        const imm7: u32 = @bitCast(@as(i32, @divExact(off_bytes, 8)));
        _ = self.emit(0xA980_0000 | ((imm7 & 0x7F) << 15) | (@as(u32, r2) << 10) | (@as(u32, rn) << 5) | r1);
    }
    fn ldpPost(self: *Asm, r1: u5, r2: u5, rn: u5, off_bytes: i32) void {
        const imm7: u32 = @bitCast(@as(i32, @divExact(off_bytes, 8)));
        _ = self.emit(0xA8C0_0000 | ((imm7 & 0x7F) << 15) | (@as(u32, r2) << 10) | (@as(u32, rn) << 5) | r1);
    }
    fn stpOff(self: *Asm, r1: u5, r2: u5, rn: u5, off_bytes: i32) void {
        const imm7: u32 = @bitCast(@as(i32, @divExact(off_bytes, 8)));
        _ = self.emit(0xA900_0000 | ((imm7 & 0x7F) << 15) | (@as(u32, r2) << 10) | (@as(u32, rn) << 5) | r1);
    }
    fn ldpOff(self: *Asm, r1: u5, r2: u5, rn: u5, off_bytes: i32) void {
        const imm7: u32 = @bitCast(@as(i32, @divExact(off_bytes, 8)));
        _ = self.emit(0xA940_0000 | ((imm7 & 0x7F) << 15) | (@as(u32, r2) << 10) | (@as(u32, rn) << 5) | r1);
    }

    fn b(self: *Asm, rel_words: i32) u32 {
        const imm26: u32 = @bitCast(rel_words);
        return self.emit(0x1400_0000 | (imm26 & 0x03FF_FFFF));
    }
    fn bl(self: *Asm, rel_words: i32) u32 {
        const imm26: u32 = @bitCast(rel_words);
        return self.emit(0x9400_0000 | (imm26 & 0x03FF_FFFF));
    }
    fn bCond(self: *Asm, cond: Cond, rel_words: i32) u32 {
        const imm19: u32 = @bitCast(rel_words);
        return self.emit(0x5400_0000 | ((imm19 & 0x7FFFF) << 5) | @backingInt(cond));
    }
    fn cbz(self: *Asm, reg: u5, rel_words: i32) u32 {
        const imm19: u32 = @bitCast(rel_words);
        return self.emit(0xB400_0000 | ((imm19 & 0x7FFFF) << 5) | reg);
    }
    fn cbnz(self: *Asm, reg: u5, rel_words: i32) u32 {
        const imm19: u32 = @bitCast(rel_words);
        return self.emit(0xB500_0000 | ((imm19 & 0x7FFFF) << 5) | reg);
    }
    fn blr(self: *Asm, rn: u5) void {
        _ = self.emit(0xD63F_0000 | (@as(u32, rn) << 5));
    }
    fn ret(self: *Asm) void {
        _ = self.emit(0xD65F_03C0);
    }

    fn patchB(self: *Asm, at: u32, target: u32) void {
        const rel: i32 = @as(i32, @intCast(target)) - @as(i32, @intCast(at));
        const imm26: u32 = @bitCast(rel);
        self.buf[at] = (self.buf[at] & 0xFC00_0000) | (imm26 & 0x03FF_FFFF);
    }

    fn patchB19(self: *Asm, at: u32, target: u32) void {
        const rel: i32 = @as(i32, @intCast(target)) - @as(i32, @intCast(at));
        if (rel < -(1 << 18) or rel >= (1 << 18)) {
            self.failed = true;
            return;
        }
        const imm19: u32 = @bitCast(rel);
        self.buf[at] = (self.buf[at] & 0xFF00_001F) | ((imm19 & 0x7FFFF) << 5);
    }
};

// ---------------------------------------------------------------- compiler

const JitGen = struct {
    a: Asm = .{},
    code: *const vm.Code,
    n_cached: u32,
    may_redef_prims: bool,
    bc_offs: [4096]u32 = undefined,
    patches: [2048]Patch = undefined,
    patches_len: u32 = 0,
    epilogue_patches: [512]u32 = undefined,
    epilogue_len: u32 = 0,
    entry_idx: u32 = 0,

    fn slotReg(self: *const JitGen, slot: u8) ?u5 {
        if (slot < self.n_cached) return @intCast(@as(u32, R.r0) + slot);
        return null;
    }

    /// Read VM register `slot` into an ARM64 register (zero-cost if cached).
    fn readSlot(self: *JitGen, slot: u8, scratch: u5) u5 {
        if (self.slotReg(slot)) |r| return r;
        self.a.ldr64(scratch, R.fr, @as(u32, slot) * 8);
        return scratch;
    }

    /// Copy VM register `slot` into a specific ARM64 register `dst`.
    fn loadSlotInto(self: *JitGen, dst: u5, slot: u8) void {
        if (self.slotReg(slot)) |r| {
            self.a.mov(dst, r);
        } else {
            self.a.ldr64(dst, R.fr, @as(u32, slot) * 8);
        }
    }

    /// Write ARM64 register `src` into VM register `slot`.
    fn writeSlot(self: *JitGen, slot: u8, src: u5) void {
        if (self.slotReg(slot)) |r| {
            self.a.mov(r, src);
        } else {
            self.a.str64(src, R.fr, @as(u32, slot) * 8);
        }
    }

    fn dstReg(self: *const JitGen, slot: u8, scratch: u5) u5 {
        return self.slotReg(slot) orelse scratch;
    }

    fn commitDst(self: *JitGen, slot: u8, reg: u5) void {
        if (self.slotReg(slot) == null) self.a.str64(reg, R.fr, @as(u32, slot) * 8);
    }

    fn flushCached(self: *JitGen) void {
        var i: u32 = 0;
        while (i < self.n_cached) : (i += 1) {
            self.a.str64(@intCast(@as(u32, R.r0) + i), R.fr, i * 8);
        }
    }

    fn reloadCached(self: *JitGen) void {
        var i: u32 = 0;
        while (i < self.n_cached) : (i += 1) {
            self.a.ldr64(@intCast(@as(u32, R.r0) + i), R.fr, i * 8);
        }
    }

    fn callStub(self: *JitGen, ptr: usize) void {
        self.a.movImm64(R.x16, ptr);
        self.a.blr(R.x16);
    }

    fn jumpEpilogue(self: *JitGen) void {
        if (self.epilogue_len >= self.epilogue_patches.len) {
            self.a.failed = true;
            return;
        }
        self.epilogue_patches[self.epilogue_len] = self.a.b(0);
        self.epilogue_len += 1;
    }

    /// If x0 == Value.thrown, jump to epilogue returning Value.thrown.
    fn checkThrown(self: *JitGen) void {
        self.a.cmpImm(R.x0, @intCast(Value.thrown.bits()));
        const j_ok = self.a.bCond(.ne, 0);
        self.jumpEpilogue();
        self.a.patchB19(j_ok, self.a.len);
    }

    fn addPatch(self: *JitGen, at: u32, target_bc: u32, kind: PatchKind, cond: Cond, reg: u5) void {
        if (self.patches_len >= self.patches.len) {
            self.a.failed = true;
            return;
        }
        self.patches[self.patches_len] = .{ .at = at, .target_bc = target_bc, .kind = kind, .cond = cond, .reg = reg };
        self.patches_len += 1;
    }

    /// Emit fast direct native `bl` self-recursion for a fixed 1-arg arity.
    fn emitSelfCall1(self: *JitGen, dst_slot: u8, arg_slot: u8) void {
        // Preemption countdown so tight self-recursion yields to other fibers.
        self.a.subsImm(R.ticks, R.ticks, 1);
        const j_tick_ok = self.a.bCond(.ne, 0);
        self.flushCached();
        self.a.mov(R.x0, R.cl);
        self.callStub(@intFromPtr(&stubTick));
        const j_tick_no_err = self.a.cbz(R.x0, 0);
        self.a.movImm64(R.x0, Value.thrown.bits());
        self.jumpEpilogue();
        self.a.patchB19(j_tick_no_err, self.a.len);
        self.a.movImm64(R.ticks, 4096);
        self.a.patchB19(j_tick_ok, self.a.len);

        self.a.movImm64(R.x11, @intFromPtr(&eval.depth));
        self.a.ldr32(R.x12, R.x11, 0);
        self.a.addImm(R.x12, R.x12, 1);
        self.a.movImm64(R.x13, limits.call_depth_max);
        self.a.cmpReg(R.x12, R.x13);
        const j_ovf1 = self.a.bCond(.gt, 0);

        self.a.movImm64(R.x13, @intFromPtr(&eval.stack_top));
        self.a.ldr32(R.x14, R.x13, 0);
        self.a.addImm(R.x15, R.x14, @intCast(self.code.frame_size));
        self.a.movImm64(R.x16, @intFromPtr(&eval.stack_slots));
        self.a.ldr32(R.x16, R.x16, 0);
        self.a.cmpReg(R.x15, R.x16);
        const j_ovf2 = self.a.bCond(.ge, 0);

        self.a.movImm64(R.x16, @intFromPtr(&eval.native_floor));
        self.a.ldr64(R.x16, R.x16, 0);
        self.a.cmpReg(R.fp, R.x16);
        const j_ovf3 = self.a.bCond(.lo, 0);

        self.a.str32(R.x12, R.x11, 0);
        self.a.str32(R.x15, R.x13, 0);
        // Record active FnProto in call_frames[depth - 1] for stack traces.
        self.a.ldr64(R.x9, R.cl, @offsetOf(value.Fn, "proto"));
        self.a.subImm(R.x10, R.x12, 1);
        self.a.lslImm(R.x10, R.x10, 3);
        self.a.movImm64(R.x16, @intFromPtr(&eval.call_frames));
        self.a.addsReg(R.x16, R.x16, R.x10);
        self.a.str64(R.x9, R.x16, 0);
        self.flushCached();
        self.a.movImm64(R.x16, @intFromPtr(&eval.stack));
        self.a.ldr64(R.x16, R.x16, 0);
        self.a.lslImm(R.x14, R.x14, 3);
        self.a.addsReg(R.x0, R.x16, R.x14);
        self.loadSlotInto(R.x9, arg_slot);
        self.a.str64(R.x9, R.x0, 0);
        if (self.code.self_slot) |ss| {
            self.a.str64(R.cl, R.x0, ss * 8);
        }
        self.a.mov(R.x1, R.cl);
        self.a.mov(R.x2, R.code);
        const rel: i32 = @as(i32, @intCast(self.entry_idx)) - @as(i32, @intCast(self.a.len));
        _ = self.a.bl(rel);

        self.a.movImm64(R.x11, @intFromPtr(&eval.depth));
        self.a.ldr32(R.x12, R.x11, 0);
        self.a.subImm(R.x12, R.x12, 1);
        self.a.str32(R.x12, R.x11, 0);
        self.a.movImm64(R.x13, @intFromPtr(&eval.stack_top));
        self.a.ldr32(R.x14, R.x13, 0);
        self.a.subImm(R.x14, R.x14, @intCast(self.code.frame_size));
        self.a.str32(R.x14, R.x13, 0);

        self.checkThrown();
        self.writeSlot(dst_slot, R.x0);
        const j_after = self.a.b(0);

        const ovf = self.a.len;
        self.a.patchB19(j_ovf1, ovf);
        self.a.patchB19(j_ovf2, ovf);
        self.a.patchB19(j_ovf3, ovf);
        self.flushCached();
        self.callStub(@intFromPtr(&stubOverflow));
        self.jumpEpilogue();
        self.a.patchB(j_after, self.a.len);
    }

    /// If may_redef_prims is true, emit a branch to `slow` if !eval.prims_intact.
    fn guardPrimsIntact(self: *JitGen) ?u32 {
        if (!self.may_redef_prims) return null;
        self.a.ldrb(R.x15, R.prims_ptr, 0);
        return self.a.cbz(R.x15, 0);
    }

    fn compile(self: *JitGen) ?JitFn {
        if (self.code.insns.len > self.bc_offs.len) return null;
        self.entry_idx = 0;

        // Prologue: save fp, lr, x19..x28 (12 regs = 96 bytes, 16-byte aligned).
        self.a.stpPre(R.fp, R.lr, R.sp, -96);
        self.a.addImm(R.fp, R.sp, 0);
        self.a.stpOff(R.fr, R.cl, R.sp, 16);
        self.a.stpOff(R.code, R.prims_ptr, R.sp, 32);
        self.a.stpOff(R.ticks, R.r0, R.sp, 48);
        self.a.stpOff(R.r1, R.r2, R.sp, 64);
        self.a.stpOff(R.r3, R.r4, R.sp, 80);

        self.a.mov(R.fr, R.x0);
        self.a.mov(R.cl, R.x1);
        self.a.mov(R.code, R.x2);
        if (self.may_redef_prims) {
            self.a.movImm64(R.prims_ptr, @intFromPtr(&eval.prims_intact));
        }
        self.a.movImm64(R.ticks, 4096);

        // Load initial parameters (and self_slot if cached) into x24..x28.
        var ci: u32 = 0;
        while (ci < self.n_cached) : (ci += 1) {
            self.a.ldr64(@intCast(@as(u32, R.r0) + ci), R.fr, ci * 8);
        }

        for (self.code.insns, 0..) |inst, idx| {
            self.bc_offs[idx] = self.a.len;
            self.emitInst(inst, @intCast(idx));
            if (self.a.failed) return null;
        }

        // Epilogue (return value already in x0):
        const epi = self.a.len;
        for (self.epilogue_patches[0..self.epilogue_len]) |p| self.a.patchB(p, epi);
        self.a.ldpOff(R.r3, R.r4, R.sp, 80);
        self.a.ldpOff(R.r1, R.r2, R.sp, 64);
        self.a.ldpOff(R.ticks, R.r0, R.sp, 48);
        self.a.ldpOff(R.code, R.prims_ptr, R.sp, 32);
        self.a.ldpOff(R.fr, R.cl, R.sp, 16);
        self.a.ldpPost(R.fp, R.lr, R.sp, 96);
        self.a.ret();

        // Patch bytecode branch targets.
        for (self.patches[0..self.patches_len]) |p| {
            const target = self.bc_offs[p.target_bc];
            switch (p.kind) {
                .b, .bl => self.a.patchB(p.at, target),
                .b_cond, .cbz, .cbnz => self.a.patchB19(p.at, target),
            }
        }
        if (self.a.failed) return null;
        return installCode(self.a.buf[0..self.a.len]);
    }

    fn emitInst(self: *JitGen, inst: vm.Inst, idx: u32) void {
        switch (inst.op) {
            .ret => {
                self.loadSlotInto(R.x0, inst.a);
                self.jumpEpilogue();
            },
            .mov => {
                const s = self.readSlot(inst.b, R.x9);
                self.writeSlot(inst.a, s);
            },
            .load_const => {
                const v = self.code.consts[@intCast(inst.d)];
                const dst = self.dstReg(inst.a, R.x9);
                self.a.movImm64(dst, v.bits());
                self.commitDst(inst.a, dst);
            },
            .load_closed => {
                const dst = self.dstReg(inst.a, R.x9);
                // closed() starts at @sizeOf(value.Fn)
                self.a.ldr64(dst, R.cl, @sizeOf(value.Fn) + @as(u32, inst.b) * 8);
                self.commitDst(inst.a, dst);
            },
            .load_var => {
                const v = self.code.vars[@intCast(inst.d)];
                self.a.movImm64(R.x9, @intFromPtr(v));
                self.a.ldr32(R.x10, R.x9, @offsetOf(value.Var, "bound_count"));
                const j_slow1 = self.a.cbnz(R.x10, 0);
                self.a.ldr64(R.x10, R.x9, @offsetOf(value.Var, "root"));
                self.a.cmpImm(R.x10, @intCast(Value.unbound.bits()));
                const j_slow2 = self.a.bCond(.eq, 0);
                self.writeSlot(inst.a, R.x10);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                self.a.patchB19(j_slow1, slow);
                self.a.patchB19(j_slow2, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(v));
                self.callStub(@intFromPtr(&stubDerefVar));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .load_the_var => {
                const v = self.code.vars[@intCast(inst.d)];
                const dst = self.dstReg(inst.a, R.x9);
                self.a.movImm64(dst, Value.fromObj(v).bits());
                self.commitDst(inst.a, dst);
            },
            .clear_reg => {
                const dst = self.dstReg(inst.a, R.x9);
                self.a.movImm64(dst, Value.nil.bits());
                self.commitDst(inst.a, dst);
            },
            .add_rr, .sub_rr => {
                const is_add = inst.op == .add_rr;
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                const rb = self.readSlot(inst.c, R.x10);
                self.a.eorImm1(R.x11, ra);
                self.a.eorImm1(R.x12, rb);
                self.a.orrReg(R.x13, R.x11, R.x12);
                self.a.tstImm7(R.x13);
                const j_slow1 = self.a.bCond(.ne, 0);
                if (is_add) {
                    self.a.addsReg(R.x13, ra, R.x12);
                } else {
                    self.a.subsReg(R.x13, ra, R.x12);
                }
                const j_slow2 = self.a.bCond(.vs, 0);
                self.writeSlot(inst.a, R.x13);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow1, slow);
                self.a.patchB19(j_slow2, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.loadSlotInto(R.x2, inst.c);
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .mul_rr => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                const rb = self.readSlot(inst.c, R.x10);
                self.a.eorImm1(R.x11, ra);
                self.a.eorImm1(R.x12, rb);
                self.a.orrReg(R.x13, R.x11, R.x12);
                self.a.tstImm7(R.x13);
                const j_slow1 = self.a.bCond(.ne, 0);
                self.a.asrImm(R.x11, ra, 3);
                self.a.asrImm(R.x12, rb, 3);
                self.a.mulReg(R.x13, R.x11, R.x12);
                self.a.smulhReg(R.x14, R.x11, R.x12);
                self.a.asrImm(R.x15, R.x13, 63);
                self.a.cmpReg(R.x14, R.x15);
                const j_slow2 = self.a.bCond(.ne, 0);
                self.a.lslImm(R.x14, R.x13, 3);
                self.a.asrImm(R.x15, R.x14, 3);
                self.a.cmpReg(R.x15, R.x13);
                const j_slow3 = self.a.bCond(.ne, 0);
                self.a.orrImm1(R.x14, R.x14);
                self.writeSlot(inst.a, R.x14);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow1, slow);
                self.a.patchB19(j_slow2, slow);
                self.a.patchB19(j_slow3, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.loadSlotInto(R.x2, inst.c);
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .add_ri, .sub_ri => {
                const j_redef = self.guardPrimsIntact();
                const delta: i64 = if (inst.op == .add_ri) @as(i64, inst.d) else -@as(i64, inst.d);
                const ra = self.readSlot(inst.b, R.x9);
                self.a.andImm7(R.x10, ra);
                self.a.cmpImm(R.x10, 1);
                const j_slow1 = self.a.bCond(.ne, 0);
                if (delta >= 0 and delta * 8 < 4096) {
                    self.a.addsImm(R.x11, ra, @intCast(delta * 8));
                } else if (delta < 0 and (-delta) * 8 < 4096) {
                    self.a.subsImm(R.x11, ra, @intCast((-delta) * 8));
                } else {
                    const shifted: u64 = @bitCast(delta << 3);
                    self.a.movImm64(R.x12, shifted);
                    self.a.addsReg(R.x11, ra, R.x12);
                }
                const j_slow2 = self.a.bCond(.vs, 0);
                self.writeSlot(inst.a, R.x11);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow1, slow);
                self.a.patchB19(j_slow2, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[inst.c]));
                self.loadSlotInto(R.x1, inst.b);
                self.a.movImm64(R.x2, Value.makeFix(inst.d).bits());
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .inc_r, .dec_r => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                self.a.andImm7(R.x10, ra);
                self.a.cmpImm(R.x10, 1);
                const j_slow1 = self.a.bCond(.ne, 0);
                if (inst.op == .inc_r) {
                    self.a.addsImm(R.x11, ra, 8);
                } else {
                    self.a.subsImm(R.x11, ra, 8);
                }
                const j_slow2 = self.a.bCond(.vs, 0);
                self.writeSlot(inst.a, R.x11);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow1, slow);
                self.a.patchB19(j_slow2, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.callStub(@intFromPtr(&stubPrim1));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .bit_and_rr, .bit_or_rr, .bit_xor_rr => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                const rb = self.readSlot(inst.c, R.x10);
                self.a.eorImm1(R.x11, ra);
                self.a.eorImm1(R.x12, rb);
                self.a.orrReg(R.x13, R.x11, R.x12);
                self.a.tstImm7(R.x13);
                const j_slow = self.a.bCond(.ne, 0);
                switch (inst.op) {
                    .bit_and_rr => self.a.andReg(R.x13, ra, rb),
                    .bit_or_rr => self.a.orrReg(R.x13, ra, rb),
                    .bit_xor_rr => {
                        self.a.eorReg(R.x13, ra, rb);
                        self.a.orrImm1(R.x13, R.x13);
                    },
                    else => unreachable,
                }
                self.writeSlot(inst.a, R.x13);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.loadSlotInto(R.x2, inst.c);
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .bit_and_ri => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                self.a.andImm7(R.x10, ra);
                self.a.cmpImm(R.x10, 1);
                const j_slow = self.a.bCond(.ne, 0);
                const mask: u64 = Value.makeFix(inst.d).bits();
                self.a.movImm64(R.x11, mask);
                self.a.andReg(R.x11, ra, R.x11);
                self.writeSlot(inst.a, R.x11);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[inst.c]));
                self.loadSlotInto(R.x1, inst.b);
                self.a.movImm64(R.x2, mask);
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .zero_p, .pos_p, .neg_p => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                self.a.andImm7(R.x10, ra);
                self.a.cmpImm(R.x10, 1);
                const j_slow = self.a.bCond(.ne, 0);
                // fixnum 0 is 1: cmp ra, #1!
                self.a.cmpImm(ra, 1);
                const cond: Cond = switch (inst.op) {
                    .zero_p => .eq,
                    .pos_p => .gt,
                    .neg_p => .lt,
                    else => unreachable,
                };
                const j_true = self.a.bCond(cond, 0);
                self.a.movImm64(R.x11, Value.false.bits());
                const j_set = self.a.b(0);
                self.a.patchB19(j_true, self.a.len);
                self.a.movImm64(R.x11, Value.true.bits());
                self.a.patchB(j_set, self.a.len);
                self.writeSlot(inst.a, R.x11);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.callStub(@intFromPtr(&stubPrim1));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .nil_p, .some_p, .not_r => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                var j_true: u32 = 0;
                switch (inst.op) {
                    .nil_p => {
                        self.a.cmpImm(ra, @intCast(Value.nil.bits()));
                        j_true = self.a.bCond(.eq, 0);
                    },
                    .some_p => {
                        self.a.cmpImm(ra, @intCast(Value.nil.bits()));
                        j_true = self.a.bCond(.ne, 0);
                    },
                    .not_r => {
                        self.a.andImmNot8(R.x10, ra);
                        self.a.cmpImm(R.x10, 3);
                        j_true = self.a.bCond(.eq, 0);
                    },
                    else => unreachable,
                }
                self.a.movImm64(R.x11, Value.false.bits());
                const j_set = self.a.b(0);
                self.a.patchB19(j_true, self.a.len);
                self.a.movImm64(R.x11, Value.true.bits());
                self.a.patchB(j_set, self.a.len);
                self.writeSlot(inst.a, R.x11);
                if (j_redef) |jr| {
                    const j_done = self.a.b(0);
                    self.a.patchB19(jr, self.a.len);
                    self.flushCached();
                    self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                    self.loadSlotInto(R.x1, inst.b);
                    self.callStub(@intFromPtr(&stubPrim1));
                    self.checkThrown();
                    self.writeSlot(inst.a, R.x0);
                    self.a.patchB(j_done, self.a.len);
                }
            },
            .lt_rr, .le_rr, .gt_rr, .ge_rr, .num_eq_rr => {
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                const rb = self.readSlot(inst.c, R.x10);
                self.a.eorImm1(R.x11, ra);
                self.a.eorImm1(R.x12, rb);
                self.a.orrReg(R.x13, R.x11, R.x12);
                self.a.tstImm7(R.x13);
                const j_slow = self.a.bCond(.ne, 0);
                self.a.cmpReg(ra, rb);
                const cond: Cond = switch (inst.op) {
                    .lt_rr => .lt,
                    .le_rr => .le,
                    .gt_rr => .gt,
                    .ge_rr => .ge,
                    .num_eq_rr => .eq,
                    else => unreachable,
                };
                const j_true = self.a.bCond(cond, 0);
                self.a.movImm64(R.x11, Value.false.bits());
                const j_set = self.a.b(0);
                self.a.patchB19(j_true, self.a.len);
                self.a.movImm64(R.x11, Value.true.bits());
                self.a.patchB(j_set, self.a.len);
                self.writeSlot(inst.a, R.x11);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                self.loadSlotInto(R.x2, inst.c);
                self.callStub(@intFromPtr(&stubPrim2));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .eq_rr, .identical_rr => {
                // Delegate general eq to stub, fast-path fixnum/identical.
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.b, R.x9);
                const rb = self.readSlot(inst.c, R.x10);
                if (inst.op == .identical_rr) {
                    self.a.cmpReg(ra, rb);
                    const j_true = self.a.bCond(.eq, 0);
                    self.a.movImm64(R.x11, Value.false.bits());
                    const j_set = self.a.b(0);
                    self.a.patchB19(j_true, self.a.len);
                    self.a.movImm64(R.x11, Value.true.bits());
                    self.a.patchB(j_set, self.a.len);
                    self.writeSlot(inst.a, R.x11);
                    if (j_redef) |jr| {
                        const j_done = self.a.b(0);
                        self.a.patchB19(jr, self.a.len);
                        self.flushCached();
                        self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                        self.loadSlotInto(R.x1, inst.b);
                        self.loadSlotInto(R.x2, inst.c);
                        self.callStub(@intFromPtr(&stubPrim2));
                        self.checkThrown();
                        self.writeSlot(inst.a, R.x0);
                        self.a.patchB(j_done, self.a.len);
                    }
                } else {
                    self.a.eorImm1(R.x11, ra);
                    self.a.eorImm1(R.x12, rb);
                    self.a.orrReg(R.x13, R.x11, R.x12);
                    self.a.tstImm7(R.x13);
                    const j_slow = self.a.bCond(.ne, 0);
                    self.a.cmpReg(ra, rb);
                    const j_true = self.a.bCond(.eq, 0);
                    self.a.movImm64(R.x11, Value.false.bits());
                    const j_set = self.a.b(0);
                    self.a.patchB19(j_true, self.a.len);
                    self.a.movImm64(R.x11, Value.true.bits());
                    self.a.patchB(j_set, self.a.len);
                    self.writeSlot(inst.a, R.x11);
                    const j_done = self.a.b(0);

                    const slow = self.a.len;
                    if (j_redef) |jr| self.a.patchB19(jr, slow);
                    self.a.patchB19(j_slow, slow);
                    self.flushCached();
                    self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                    self.loadSlotInto(R.x1, inst.b);
                    self.loadSlotInto(R.x2, inst.c);
                    self.callStub(@intFromPtr(&stubPrim2));
                    self.checkThrown();
                    self.writeSlot(inst.a, R.x0);
                    self.a.patchB(j_done, self.a.len);
                }
            },
            .jmp => {
                const tgt: u32 = @intCast(@as(i32, @intCast(idx)) + inst.d);
                self.addPatch(self.a.b(0), tgt, .b, .eq, 0);
            },
            .tick_jmp => {
                const tgt: u32 = @intCast(@as(i32, @intCast(idx)) + inst.d);
                self.a.subsImm(R.ticks, R.ticks, 1);
                const j_ok = self.a.bCond(.ne, 0);
                self.flushCached();
                self.a.mov(R.x0, R.cl);
                self.callStub(@intFromPtr(&stubTick));
                const j_no_err = self.a.cbz(R.x0, 0);
                self.a.movImm64(R.x0, Value.thrown.bits());
                self.jumpEpilogue();
                self.a.patchB19(j_no_err, self.a.len);
                self.a.movImm64(R.ticks, 4096);
                self.a.patchB19(j_ok, self.a.len);
                self.addPatch(self.a.b(0), tgt, .b, .eq, 0);
            },
            .jmp_false, .jmp_true => {
                const tgt: u32 = @intCast(@as(i32, @intCast(idx)) + inst.d);
                const ra = self.readSlot(inst.a, R.x9);
                self.a.andImmNot8(R.x10, ra);
                self.a.cmpImm(R.x10, 3);
                const cond: Cond = if (inst.op == .jmp_false) .eq else .ne;
                self.addPatch(self.a.bCond(cond, 0), tgt, .b_cond, cond, 0);
            },
            .jmp_lt_rr, .jmp_le_rr, .jmp_gt_rr, .jmp_ge_rr, .jmp_lt_rk, .jmp_le_rk, .jmp_gt_rk, .jmp_ge_rk => {
                const tgt: u32 = @intCast(@as(i32, @intCast(idx)) + inst.d);
                const is_const = switch (inst.op) {
                    .jmp_lt_rk, .jmp_le_rk, .jmp_gt_rk, .jmp_ge_rk => true,
                    else => false,
                };
                const cond: Cond = switch (inst.op) {
                    .jmp_lt_rr, .jmp_lt_rk => .lt,
                    .jmp_le_rr, .jmp_le_rk => .le,
                    .jmp_gt_rr, .jmp_gt_rk => .gt,
                    .jmp_ge_rr, .jmp_ge_rk => .ge,
                    else => unreachable,
                };
                const want_kind: u32 = switch (cond) {
                    .lt => 0,
                    .le => 1,
                    .gt => 2,
                    .ge => 3,
                    else => unreachable,
                };
                const j_redef = self.guardPrimsIntact();
                const ra = self.readSlot(inst.a, R.x9);
                var j_slow: u32 = 0;
                if (is_const) {
                    const kv = self.code.consts[inst.b];
                    self.a.andImm7(R.x10, ra);
                    self.a.cmpImm(R.x10, 1);
                    j_slow = self.a.bCond(.ne, 0);
                    const kb = kv.bits();
                    if (kb < 4096) {
                        self.a.cmpImm(ra, @intCast(kb));
                    } else {
                        self.a.movImm64(R.x11, kb);
                        self.a.cmpReg(ra, R.x11);
                    }
                } else {
                    const rb = self.readSlot(inst.b, R.x10);
                    self.a.eorImm1(R.x11, ra);
                    self.a.eorImm1(R.x12, rb);
                    self.a.orrReg(R.x13, R.x11, R.x12);
                    self.a.tstImm7(R.x13);
                    j_slow = self.a.bCond(.ne, 0);
                    self.a.cmpReg(ra, rb);
                }
                self.addPatch(self.a.bCond(cond, 0), tgt, .b_cond, cond, 0);
                const j_done = self.a.b(0);

                const slow = self.a.len;
                if (j_redef) |jr| self.a.patchB19(jr, slow);
                self.a.patchB19(j_slow, slow);
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[inst.c]));
                self.loadSlotInto(R.x1, inst.a);
                if (is_const) {
                    self.a.movImm64(R.x2, self.code.consts[inst.b].bits());
                } else {
                    self.loadSlotInto(R.x2, inst.b);
                }
                self.a.movImm64(R.x3, want_kind);
                self.callStub(@intFromPtr(&stubJmpCmp));
                self.a.cmpImm(R.x0, 2);
                const j_ok = self.a.bCond(.ne, 0);
                self.a.movImm64(R.x0, Value.thrown.bits());
                self.jumpEpilogue();
                self.a.patchB19(j_ok, self.a.len);
                self.addPatch(self.a.cbnz(R.x0, 0), tgt, .cbnz, .eq, R.x0);
                self.a.patchB(j_done, self.a.len);
            },
            .kw_get_ic => {
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.nodes[@intCast(inst.d)]));
                self.loadSlotInto(R.x1, inst.b);
                if (inst.c != 255) {
                    self.loadSlotInto(R.x2, inst.c);
                } else {
                    self.a.movImm64(R.x2, Value.nil.bits());
                }
                self.callStub(@intFromPtr(&stubKwGet));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .shape_map => {
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.shapes[@intCast(inst.d)]));
                self.a.addImm(R.x1, R.fr, @intCast(@as(u32, inst.b) * 8));
                self.a.movImm64(R.x2, inst.c);
                self.callStub(@intFromPtr(&stubShapeMap));
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .call_self1 => {
                if (self.code.nparams == 1 and !self.code.variadic) {
                    self.emitSelfCall1(inst.a, inst.b);
                    return;
                }
                self.flushCached();
                self.a.mov(R.x0, R.cl);
                self.a.mov(R.x1, R.fr);
                self.a.movImm64(R.x2, inst.b);
                self.a.movImm64(R.x3, self.code.base_regs);
                self.callStub(@intFromPtr(&stubCallFn1));
                self.reloadCached();
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .call_var1 => {
                const v = self.code.vars[@intCast(inst.d)];
                // Fast native self-recursion path when calling our own fixed 1-arg arity!
                if (self.code.nparams == 1 and !self.code.variadic) {
                    // Check v.bound_count == 0 and v.root == Value.fromObj(cl)
                    self.a.movImm64(R.x9, @intFromPtr(v));
                    self.a.ldr32(R.x10, R.x9, @offsetOf(value.Var, "bound_count"));
                    const j_not_self1 = self.a.cbnz(R.x10, 0);
                    self.a.ldr64(R.x10, R.x9, @offsetOf(value.Var, "root"));
                    self.a.cmpReg(R.x10, R.cl);
                    const j_not_self2 = self.a.bCond(.ne, 0);
                    const j_not_self3 = self.a.cbz(R.cl, 0);

                    self.emitSelfCall1(inst.a, inst.b);
                    const j_done = self.a.b(0);

                    const not_self = self.a.len;
                    self.a.patchB19(j_not_self1, not_self);
                    self.a.patchB19(j_not_self2, not_self);
                    self.a.patchB19(j_not_self3, not_self);
                    self.flushCached();
                    self.a.movImm64(R.x0, @intFromPtr(v));
                    self.a.mov(R.x1, R.fr);
                    self.a.movImm64(R.x2, inst.b);
                    self.a.movImm64(R.x3, self.code.base_regs);
                    self.callStub(@intFromPtr(&stubCallVar1));
                    self.reloadCached();
                    self.checkThrown();
                    self.writeSlot(inst.a, R.x0);
                    self.a.patchB(j_done, self.a.len);
                    return;
                }
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(v));
                self.a.mov(R.x1, R.fr);
                self.a.movImm64(R.x2, inst.b);
                self.a.movImm64(R.x3, self.code.base_regs);
                self.callStub(@intFromPtr(&stubCallVar1));
                self.reloadCached();
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .call_var => {
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.vars[@intCast(inst.d)]));
                self.a.mov(R.x1, R.fr);
                self.a.movImm64(R.x2, @as(u64, inst.b) | (@as(u64, inst.c) << 8));
                self.a.movImm64(R.x3, self.code.base_regs);
                self.callStub(@intFromPtr(&stubCallVar));
                self.reloadCached();
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .call_reg => {
                self.flushCached();
                self.a.mov(R.x0, R.fr);
                self.a.movImm64(R.x1, inst.b);
                self.a.movImm64(R.x2, inst.c);
                self.a.movImm64(R.x3, self.code.base_regs);
                self.callStub(@intFromPtr(&stubCallReg));
                self.reloadCached();
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
            .eval_node => {
                self.flushCached();
                self.a.movImm64(R.x0, @intFromPtr(self.code.nodes[@intCast(inst.d)]));
                self.a.mov(R.x1, R.fr);
                self.a.mov(R.x2, R.cl);
                self.callStub(@intFromPtr(&stubEvalNode));
                self.reloadCached();
                self.checkThrown();
                self.writeSlot(inst.a, R.x0);
            },
        }
    }
};

fn mayMutatePrims(code: *const vm.Code) bool {
    // Only need per-op prims_intact guards if a call/eval_node appears
    // before some subsequent primitive op (either earlier in linear order, or
    // inside a loop that jumps back over it).
    var last_prim: i32 = -1;
    var max_back_src: i32 = -1;
    for (code.insns, 0..) |i, idx| {
        const ii: i32 = @intCast(idx);
        switch (i.op) {
            .add_rr, .sub_rr, .mul_rr, .add_ri, .sub_ri, .bit_and_rr, .bit_or_rr, .bit_xor_rr, .bit_and_ri, .inc_r, .dec_r, .zero_p, .pos_p, .neg_p, .nil_p, .some_p, .not_r, .lt_rr, .le_rr, .gt_rr, .ge_rr, .eq_rr, .num_eq_rr, .identical_rr, .jmp_lt_rr, .jmp_le_rr, .jmp_gt_rr, .jmp_ge_rr, .jmp_lt_rk, .jmp_le_rk, .jmp_gt_rk, .jmp_ge_rk => last_prim = ii,
            .jmp, .tick_jmp => if (i.d < 0) {
                if (ii > max_back_src) max_back_src = ii;
            },
            else => {},
        }
    }
    const cutoff = @max(last_prim, max_back_src);
    for (code.insns, 0..) |i, idx| {
        if (@as(i32, @intCast(idx)) > cutoff) break;
        switch (i.op) {
            .call_var, .call_var1, .call_self1, .call_reg, .eval_node, .tick_jmp, .kw_get_ic, .eq_rr => return true,
            else => {},
        }
    }
    return false;
}

pub fn compile(code: *const vm.Code) ?JitFn {
    if (!enabled()) return null;
    if (code.frame_size > 240 or code.insns.len == 0 or code.insns.len > 4096) return null;
    var gen = JitGen{
        .code = code,
        .n_cached = @min(code.frame_size, cached_slots),
        .may_redef_prims = mayMutatePrims(code),
    };
    return gen.compile();
}
