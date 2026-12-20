//! zlib's deflate at its default level (6), ported from deflate.c and
//! trees.c of zlib 1.3.1: lazy matching (deflate_slow) over a 32 KiB window
//! with memLevel 8, and zlib's Huffman tree construction, so the raw deflate
//! bytes are the ones Java's Deflater (and so GZIPOutputStream) writes.
const std = @import("std");

const w_bits = 15;
const w_size: u32 = 1 << w_bits;
const w_mask: u32 = w_size - 1;
const window_size: u32 = 2 * w_size;
const hash_bits = 8 + 7; // memLevel 8
const hash_size: u32 = 1 << hash_bits;
const hash_mask: u32 = hash_size - 1;
const hash_shift: u5 = (hash_bits + min_match - 1) / min_match;
const lit_bufsize: u32 = 1 << (8 + 6);
const sym_end: u32 = (lit_bufsize - 1) * 3;

const min_match = 3;
const max_match = 258;
const min_lookahead: u32 = max_match + min_match + 1;
const max_dist: u32 = w_size - min_lookahead;
const too_far = 4096;

// Level 6 of configuration_table.
const good_match = 8;
const max_lazy_match = 16;
const nice_match = 128;
const max_chain_length = 128;

const length_codes = 29;
const literals = 256;
const l_codes = literals + 1 + length_codes;
const d_codes = 30;
const bl_codes = 19;
const heap_size = 2 * l_codes + 1;
const max_bits = 15;
const max_bl_bits = 7;
const end_block = 256;
const rep_3_6 = 16;
const repz_3_10 = 17;
const repz_11_138 = 18;

const extra_lbits = [length_codes]u8{ 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0 };
const extra_dbits = [d_codes]u8{ 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13 };
const extra_blbits = [bl_codes]u8{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 3, 7 };
const bl_order = [bl_codes]u8{ 16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15 };

const Tables = struct {
    length_code: [256]u8,
    base_length: [length_codes]u16,
    dist_code: [512]u8,
    base_dist: [d_codes]u16,
    static_lcode: [l_codes + 2]u16,
    static_llen: [l_codes + 2]u8,
    static_dcode: [d_codes]u16,
};

fn biReverse(code: u32, len: u32) u16 {
    var c = code;
    var r: u32 = 0;
    var l = len;
    while (l > 0) : (l -= 1) {
        r = (r << 1) | (c & 1);
        c >>= 1;
    }
    return @intCast(r);
}

fn genCodes(lens: []const u8, codes: []u16, max_code: usize, bl_count: *const [max_bits + 1]u16) void {
    var next_code: [max_bits + 1]u16 = undefined;
    var code: u32 = 0;
    var bits: usize = 1;
    while (bits <= max_bits) : (bits += 1) {
        code = (code + bl_count[bits - 1]) << 1;
        next_code[bits] = @truncate(code);
    }
    for (0..max_code + 1) |n| {
        const len = lens[n];
        if (len == 0) continue;
        codes[n] = biReverse(next_code[len], len);
        next_code[len] +%= 1;
    }
}

const tables: Tables = blk: {
    @setEvalBranchQuota(100000);
    var t: Tables = undefined;
    var length: usize = 0;
    var code: usize = 0;
    while (code < length_codes - 1) : (code += 1) {
        t.base_length[code] = length;
        for (0..(1 << extra_lbits[code])) |_| {
            t.length_code[length] = code;
            length += 1;
        }
    }
    t.base_length[length_codes - 1] = 0;
    t.length_code[length - 1] = code;
    var dist: usize = 0;
    code = 0;
    while (code < 16) : (code += 1) {
        t.base_dist[code] = dist;
        for (0..(1 << extra_dbits[code])) |_| {
            t.dist_code[dist] = code;
            dist += 1;
        }
    }
    dist >>= 7;
    while (code < d_codes) : (code += 1) {
        t.base_dist[code] = dist << 7;
        for (0..(1 << (extra_dbits[code] - 7))) |_| {
            t.dist_code[256 + dist] = code;
            dist += 1;
        }
    }
    var bl_count: [max_bits + 1]u16 = @splat(0);
    for (0..l_codes + 2) |n| {
        const len: u8 = if (n <= 143) 8 else if (n <= 255) 9 else if (n <= 279) 7 else 8;
        t.static_llen[n] = len;
        bl_count[len] += 1;
    }
    genCodes(&t.static_llen, &t.static_lcode, l_codes + 1, &bl_count);
    for (0..d_codes) |n| t.static_dcode[n] = biReverse(n, 5);
    break :blk t;
};

fn dCode(dist: u32) u8 {
    return if (dist < 256) tables.dist_code[dist] else tables.dist_code[256 + (dist >> 7)];
}

/// One Huffman tree under construction: trees.c's ct_data split into its
/// two unions (freq/code and dad/len).
fn Tree(comptime n: usize) type {
    return struct {
        freq: [n]u16 = @splat(0),
        code: [n]u16 = @splat(0),
        dad: [n]u16 = @splat(0),
        len: [n]u16 = @splat(0),
        max_code: i32 = 0,
    };
}

const Desc = struct {
    elems: usize,
    extra: []const u8,
    base: usize,
    max_length: u16,
    static_len: ?[]const u8,
};

const l_desc = Desc{ .elems = l_codes, .extra = &extra_lbits, .base = literals + 1, .max_length = max_bits, .static_len = &tables.static_llen };
const d_desc = Desc{ .elems = d_codes, .extra = &extra_dbits, .base = 0, .max_length = max_bits, .static_len = &@as([d_codes]u8, @splat(5)) };
const bl_desc = Desc{ .elems = bl_codes, .extra = &extra_blbits, .base = 0, .max_length = max_bl_bits, .static_len = null };

pub const State = struct {
    window: [window_size]u8 = @splat(0),
    prev: [w_size]u16 = @splat(0),
    head: [hash_size]u16 = @splat(0),
    sym_buf: [lit_bufsize * 3]u8 = undefined,
    sym_next: u32 = 0,

    input: []const u8 = &.{},
    out: *std.ArrayList(u8) = undefined,
    alloc: std.mem.Allocator = undefined,

    ins_h: u32 = 0,
    block_start: i64 = 0,
    match_length: u32 = min_match - 1,
    prev_match: u32 = 0,
    match_available: bool = false,
    strstart: u32 = 0,
    match_start: u32 = 0,
    lookahead: u32 = 0,
    prev_length: u32 = min_match - 1,
    insert: u32 = 0,

    ltree: Tree(heap_size) = .{},
    dtree: Tree(2 * d_codes + 1) = .{},
    bltree: Tree(2 * bl_codes + 1) = .{},
    heap: [heap_size]u16 = undefined,
    heap_len: usize = 0,
    heap_max: usize = 0,
    depth: [heap_size]u8 = undefined,
    bl_count: [max_bits + 1]u16 = undefined,
    opt_len: i64 = 0,
    static_len: i64 = 0,

    bi_buf: u64 = 0,
    bi_valid: u6 = 0,

    // ---- bit output ----

    fn sendBits(s: *State, value: u32, length: u32) error{OutOfMemory}!void {
        s.bi_buf |= @as(u64, value) << s.bi_valid;
        s.bi_valid += @intCast(length);
        while (s.bi_valid >= 8) {
            try s.out.append(s.alloc, @truncate(s.bi_buf));
            s.bi_buf >>= 8;
            s.bi_valid -= 8;
        }
    }

    fn biWindup(s: *State) error{OutOfMemory}!void {
        if (s.bi_valid > 0) try s.out.append(s.alloc, @truncate(s.bi_buf));
        s.bi_buf = 0;
        s.bi_valid = 0;
    }

    // ---- trees.c ----

    fn initBlock(s: *State) void {
        @memset(s.ltree.freq[0..l_codes], 0);
        @memset(s.dtree.freq[0..d_codes], 0);
        @memset(s.bltree.freq[0..bl_codes], 0);
        s.ltree.freq[end_block] = 1;
        s.opt_len = 0;
        s.static_len = 0;
        s.sym_next = 0;
    }

    fn smaller(s: *State, freq: []const u16, n: u16, m: u16) bool {
        return freq[n] < freq[m] or (freq[n] == freq[m] and s.depth[n] <= s.depth[m]);
    }

    fn pqdownheap(s: *State, freq: []const u16, k0: usize) void {
        var k = k0;
        const v = s.heap[k];
        var j = k << 1;
        while (j <= s.heap_len) {
            if (j < s.heap_len and s.smaller(freq, s.heap[j + 1], s.heap[j])) j += 1;
            if (s.smaller(freq, v, s.heap[j])) break;
            s.heap[k] = s.heap[j];
            k = j;
            j <<= 1;
        }
        s.heap[k] = v;
    }

    fn genBitlen(s: *State, t: anytype, desc: Desc) void {
        const max_code: usize = @intCast(t.max_code);
        @memset(&s.bl_count, 0);
        t.len[s.heap[s.heap_max]] = 0;
        var overflow: i32 = 0;
        var h = s.heap_max + 1;
        while (h < heap_size) : (h += 1) {
            const n = s.heap[h];
            var bits = t.len[t.dad[n]] + 1;
            if (bits > desc.max_length) {
                bits = desc.max_length;
                overflow += 1;
            }
            t.len[n] = bits;
            if (n > max_code) continue;
            s.bl_count[bits] += 1;
            var xbits: i64 = 0;
            if (n >= desc.base) xbits = desc.extra[n - desc.base];
            const f: i64 = t.freq[n];
            s.opt_len += f * (bits + xbits);
            if (desc.static_len) |sl| s.static_len += f * (sl[n] + xbits);
        }
        if (overflow == 0) return;
        while (true) {
            var bits: usize = desc.max_length - 1;
            while (s.bl_count[bits] == 0) bits -= 1;
            s.bl_count[bits] -= 1;
            s.bl_count[bits + 1] += 2;
            s.bl_count[desc.max_length] -= 1;
            overflow -= 2;
            if (overflow <= 0) break;
        }
        var bits: usize = desc.max_length;
        while (bits != 0) : (bits -= 1) {
            var n: usize = s.bl_count[bits];
            while (n != 0) {
                h -= 1;
                const m = s.heap[h];
                if (m > max_code) continue;
                if (t.len[m] != bits) {
                    s.opt_len += (@as(i64, @intCast(bits)) - t.len[m]) * t.freq[m];
                    t.len[m] = @intCast(bits);
                }
                n -= 1;
            }
        }
    }

    fn buildTree(s: *State, t: anytype, desc: Desc) void {
        const elems = desc.elems;
        var max_code: i32 = -1;
        s.heap_len = 0;
        s.heap_max = heap_size;
        for (0..elems) |n| {
            if (t.freq[n] != 0) {
                s.heap_len += 1;
                s.heap[s.heap_len] = @intCast(n);
                max_code = @intCast(n);
                s.depth[n] = 0;
            } else {
                t.len[n] = 0;
            }
        }
        while (s.heap_len < 2) {
            var node: u16 = 0;
            if (max_code < 2) {
                max_code += 1;
                node = @intCast(max_code);
            }
            s.heap_len += 1;
            s.heap[s.heap_len] = node;
            t.freq[node] = 1;
            s.depth[node] = 0;
            s.opt_len -= 1;
            if (desc.static_len) |sl| s.static_len -= sl[node];
        }
        t.max_code = max_code;
        var k = s.heap_len / 2;
        while (k >= 1) : (k -= 1) s.pqdownheap(&t.freq, k);
        var node: u16 = @intCast(elems);
        while (true) {
            const n = s.heap[1];
            s.heap[1] = s.heap[s.heap_len];
            s.heap_len -= 1;
            s.pqdownheap(&t.freq, 1);
            const m = s.heap[1];
            s.heap_max -= 1;
            s.heap[s.heap_max] = n;
            s.heap_max -= 1;
            s.heap[s.heap_max] = m;
            t.freq[node] = t.freq[n] + t.freq[m];
            s.depth[node] = @max(s.depth[n], s.depth[m]) + 1;
            t.dad[n] = node;
            t.dad[m] = node;
            s.heap[1] = node;
            node += 1;
            s.pqdownheap(&t.freq, 1);
            if (s.heap_len < 2) break;
        }
        s.heap_max -= 1;
        s.heap[s.heap_max] = s.heap[1];
        s.genBitlen(t, desc);
        var lens: [heap_size]u8 = undefined;
        for (0..@as(usize, @intCast(max_code)) + 1) |i| lens[i] = @intCast(t.len[i]);
        genCodes(&lens, &t.code, @intCast(max_code), &s.bl_count);
    }

    fn scanTree(s: *State, t: anytype) void {
        const max_code: usize = @intCast(t.max_code);
        var prevlen: i32 = -1;
        var nextlen: i32 = t.len[0];
        var count: i32 = 0;
        var max_count: i32 = 7;
        var min_count: i32 = 4;
        if (nextlen == 0) {
            max_count = 138;
            min_count = 3;
        }
        t.len[max_code + 1] = 0xffff;
        for (0..max_code + 1) |n| {
            const curlen = nextlen;
            nextlen = t.len[n + 1];
            count += 1;
            if (count < max_count and curlen == nextlen) {
                continue;
            } else if (count < min_count) {
                s.bltree.freq[@intCast(curlen)] += @intCast(count);
            } else if (curlen != 0) {
                if (curlen != prevlen) s.bltree.freq[@intCast(curlen)] += 1;
                s.bltree.freq[rep_3_6] += 1;
            } else if (count <= 10) {
                s.bltree.freq[repz_3_10] += 1;
            } else {
                s.bltree.freq[repz_11_138] += 1;
            }
            count = 0;
            prevlen = curlen;
            if (nextlen == 0) {
                max_count = 138;
                min_count = 3;
            } else if (curlen == nextlen) {
                max_count = 6;
                min_count = 3;
            } else {
                max_count = 7;
                min_count = 4;
            }
        }
    }

    fn sendCode(s: *State, c: usize, t: anytype) !void {
        try s.sendBits(t.code[c], t.len[c]);
    }

    fn sendTree(s: *State, t: anytype, max_code: usize) !void {
        var prevlen: i32 = -1;
        var nextlen: i32 = t.len[0];
        var count: i32 = 0;
        var max_count: i32 = 7;
        var min_count: i32 = 4;
        if (nextlen == 0) {
            max_count = 138;
            min_count = 3;
        }
        for (0..max_code + 1) |n| {
            const curlen = nextlen;
            nextlen = t.len[n + 1];
            count += 1;
            if (count < max_count and curlen == nextlen) {
                continue;
            } else if (count < min_count) {
                while (count != 0) : (count -= 1) try s.sendCode(@intCast(curlen), &s.bltree);
            } else if (curlen != 0) {
                if (curlen != prevlen) {
                    try s.sendCode(@intCast(curlen), &s.bltree);
                    count -= 1;
                }
                try s.sendCode(rep_3_6, &s.bltree);
                try s.sendBits(@intCast(count - 3), 2);
            } else if (count <= 10) {
                try s.sendCode(repz_3_10, &s.bltree);
                try s.sendBits(@intCast(count - 3), 3);
            } else {
                try s.sendCode(repz_11_138, &s.bltree);
                try s.sendBits(@intCast(count - 11), 7);
            }
            count = 0;
            prevlen = curlen;
            if (nextlen == 0) {
                max_count = 138;
                min_count = 3;
            } else if (curlen == nextlen) {
                max_count = 6;
                min_count = 3;
            } else {
                max_count = 7;
                min_count = 4;
            }
        }
    }

    fn buildBlTree(s: *State) usize {
        s.scanTree(&s.ltree);
        s.scanTree(&s.dtree);
        s.buildTree(&s.bltree, bl_desc);
        var max_blindex: usize = bl_codes - 1;
        while (max_blindex >= 3) : (max_blindex -= 1) {
            if (s.bltree.len[bl_order[max_blindex]] != 0) break;
        }
        s.opt_len += 3 * (@as(i64, @intCast(max_blindex)) + 1) + 5 + 5 + 4;
        return max_blindex;
    }

    fn sendAllTrees(s: *State, lcodes: usize, dcodes: usize, blcodes: usize) !void {
        try s.sendBits(@intCast(lcodes - 257), 5);
        try s.sendBits(@intCast(dcodes - 1), 5);
        try s.sendBits(@intCast(blcodes - 4), 4);
        for (0..blcodes) |rank| try s.sendBits(s.bltree.len[bl_order[rank]], 3);
        try s.sendTree(&s.ltree, lcodes - 1);
        try s.sendTree(&s.dtree, dcodes - 1);
    }

    fn compressBlock(s: *State, comptime static: bool) !void {
        var sx: usize = 0;
        while (sx < s.sym_next) {
            var dist: u32 = s.sym_buf[sx];
            dist |= @as(u32, s.sym_buf[sx + 1]) << 8;
            var lc: u32 = s.sym_buf[sx + 2];
            sx += 3;
            if (dist == 0) {
                try s.sendL(lc, static);
            } else {
                var code: u32 = tables.length_code[lc];
                try s.sendL(code + literals + 1, static);
                var extra: u32 = extra_lbits[code];
                if (extra != 0) {
                    lc -= tables.base_length[code];
                    try s.sendBits(lc, extra);
                }
                dist -= 1;
                code = dCode(dist);
                if (static) try s.sendBits(tables.static_dcode[code], 5) else try s.sendCode(code, &s.dtree);
                extra = extra_dbits[code];
                if (extra != 0) {
                    dist -= tables.base_dist[code];
                    try s.sendBits(dist, extra);
                }
            }
        }
        try s.sendL(end_block, static);
    }

    fn sendL(s: *State, c: u32, comptime static: bool) !void {
        if (static) try s.sendBits(tables.static_lcode[c], tables.static_llen[c]) else try s.sendCode(c, &s.ltree);
    }

    fn storedBlock(s: *State, buf: []const u8, last: bool) !void {
        try s.sendBits(@as(u32, @intFromBool(last)), 3);
        try s.biWindup();
        const len: u16 = @intCast(buf.len);
        try s.out.appendSlice(s.alloc, &.{ @truncate(len), @truncate(len >> 8), @truncate(~len), @truncate(~len >> 8) });
        try s.out.appendSlice(s.alloc, buf);
    }

    fn flushBlock(s: *State, last: bool) !void {
        const stored_len: u64 = @intCast(@as(i64, s.strstart) - s.block_start);
        const buf: ?[]const u8 = if (s.block_start >= 0)
            s.window[@intCast(s.block_start)..][0..@intCast(stored_len)]
        else
            null;
        s.buildTree(&s.ltree, l_desc);
        s.buildTree(&s.dtree, d_desc);
        const max_blindex = s.buildBlTree();
        var opt_lenb: u64 = @intCast((s.opt_len + 3 + 7) >> 3);
        const static_lenb: u64 = @intCast((s.static_len + 3 + 7) >> 3);
        if (static_lenb <= opt_lenb) opt_lenb = static_lenb;
        const l: u32 = @intFromBool(last);
        if (stored_len + 4 <= opt_lenb and buf != null) {
            try s.storedBlock(buf.?, last);
        } else if (static_lenb == opt_lenb) {
            try s.sendBits((1 << 1) + l, 3);
            try s.compressBlock(true);
        } else {
            try s.sendBits((2 << 1) + l, 3);
            try s.sendAllTrees(@as(usize, @intCast(s.ltree.max_code)) + 1, @as(usize, @intCast(s.dtree.max_code)) + 1, max_blindex + 1);
            try s.compressBlock(false);
        }
        s.initBlock();
        if (last) try s.biWindup();
        s.block_start = s.strstart;
    }

    fn tallyLit(s: *State, c: u8) bool {
        s.sym_buf[s.sym_next] = 0;
        s.sym_buf[s.sym_next + 1] = 0;
        s.sym_buf[s.sym_next + 2] = c;
        s.sym_next += 3;
        s.ltree.freq[c] += 1;
        return s.sym_next == sym_end;
    }

    fn tallyDist(s: *State, dist0: u32, len: u32) bool {
        s.sym_buf[s.sym_next] = @truncate(dist0);
        s.sym_buf[s.sym_next + 1] = @truncate(dist0 >> 8);
        s.sym_buf[s.sym_next + 2] = @intCast(len);
        s.sym_next += 3;
        const dist = dist0 - 1;
        s.ltree.freq[@as(usize, tables.length_code[len]) + literals + 1] += 1;
        s.dtree.freq[dCode(dist)] += 1;
        return s.sym_next == sym_end;
    }

    // ---- deflate.c ----

    fn updateHash(h: u32, c: u8) u32 {
        return ((h << hash_shift) ^ c) & hash_mask;
    }

    fn insertString(s: *State, str: u32) u32 {
        s.ins_h = updateHash(s.ins_h, s.window[str + (min_match - 1)]);
        const head = s.head[s.ins_h];
        s.prev[str & w_mask] = head;
        s.head[s.ins_h] = @intCast(str);
        return head;
    }

    fn slideHash(s: *State) void {
        for (&s.head) |*p| p.* = if (p.* >= w_size) @intCast(p.* - w_size) else 0;
        for (&s.prev) |*p| p.* = if (p.* >= w_size) @intCast(p.* - w_size) else 0;
    }

    fn fillWindow(s: *State) void {
        while (true) {
            var more: u32 = window_size - s.lookahead - s.strstart;
            if (s.strstart >= w_size + max_dist) {
                std.mem.copyForwards(u8, s.window[0 .. w_size - more], s.window[w_size..][0 .. w_size - more]);
                s.match_start -%= w_size;
                s.strstart -= w_size;
                s.block_start -= w_size;
                if (s.insert > s.strstart) s.insert = s.strstart;
                s.slideHash();
                more += w_size;
            }
            if (s.input.len == 0) break;
            const n: u32 = @intCast(@min(s.input.len, more));
            @memcpy(s.window[s.strstart + s.lookahead ..][0..n], s.input[0..n]);
            s.input = s.input[n..];
            s.lookahead += n;
            if (s.lookahead + s.insert >= min_match) {
                var str = s.strstart - s.insert;
                s.ins_h = s.window[str];
                s.ins_h = updateHash(s.ins_h, s.window[str + 1]);
                while (s.insert != 0) {
                    s.ins_h = updateHash(s.ins_h, s.window[str + min_match - 1]);
                    s.prev[str & w_mask] = s.head[s.ins_h];
                    s.head[s.ins_h] = @intCast(str);
                    str += 1;
                    s.insert -= 1;
                    if (s.lookahead + s.insert < min_match) break;
                }
            }
            if (!(s.lookahead < min_lookahead and s.input.len != 0)) break;
        }
    }

    fn longestMatch(s: *State, cur_match0: u32) u32 {
        var cur_match = cur_match0;
        var chain_length: u32 = max_chain_length;
        const scan = s.strstart;
        var best_len: u32 = s.prev_length;
        var nice: u32 = nice_match;
        const limit: u32 = if (s.strstart > max_dist) s.strstart - max_dist else 0;
        const w = &s.window;
        var scan_end1 = w[scan + best_len - 1];
        var scan_end = w[scan + best_len];
        if (s.prev_length >= good_match) chain_length >>= 2;
        if (nice > s.lookahead) nice = s.lookahead;
        while (true) {
            const match = cur_match;
            if (!(w[match + best_len] != scan_end or w[match + best_len - 1] != scan_end1 or
                w[match] != w[scan] or w[match + 1] != w[scan + 1]))
            {
                // scan[2] equals match[2] when the hashes and two bytes match.
                var len: u32 = 3;
                while (len < max_match and w[scan + len] == w[match + len]) len += 1;
                if (len > best_len) {
                    s.match_start = cur_match;
                    best_len = len;
                    if (len >= nice) break;
                    scan_end1 = w[scan + best_len - 1];
                    scan_end = w[scan + best_len];
                }
            }
            cur_match = s.prev[cur_match & w_mask];
            if (!(cur_match > limit)) break;
            chain_length -= 1;
            if (chain_length == 0) break;
        }
        return if (best_len <= s.lookahead) best_len else s.lookahead;
    }

    /// deflate_slow, called once with all the input and Z_FINISH.
    fn deflateSlow(s: *State) !void {
        while (true) {
            if (s.lookahead < min_lookahead) {
                s.fillWindow();
                if (s.lookahead == 0) break;
            }
            var hash_head: u32 = 0;
            if (s.lookahead >= min_match) hash_head = s.insertString(s.strstart);
            s.prev_length = s.match_length;
            s.prev_match = s.match_start;
            s.match_length = min_match - 1;
            if (hash_head != 0 and s.prev_length < max_lazy_match and s.strstart - hash_head <= max_dist) {
                s.match_length = s.longestMatch(hash_head);
                if (s.match_length <= 5 and s.match_length == min_match and s.strstart - s.match_start > too_far) {
                    s.match_length = min_match - 1;
                }
            }
            if (s.prev_length >= min_match and s.match_length <= s.prev_length) {
                const max_insert = s.strstart + s.lookahead - min_match;
                const bflush = s.tallyDist(s.strstart - 1 - s.prev_match, s.prev_length - min_match);
                s.lookahead -= s.prev_length - 1;
                s.prev_length -= 2;
                while (true) {
                    s.strstart += 1;
                    if (s.strstart <= max_insert) _ = s.insertString(s.strstart);
                    s.prev_length -= 1;
                    if (s.prev_length == 0) break;
                }
                s.match_available = false;
                s.match_length = min_match - 1;
                s.strstart += 1;
                if (bflush) try s.flushBlock(false);
            } else if (s.match_available) {
                if (s.tallyLit(s.window[s.strstart - 1])) try s.flushBlock(false);
                s.strstart += 1;
                s.lookahead -= 1;
            } else {
                s.match_available = true;
                s.strstart += 1;
                s.lookahead -= 1;
            }
        }
        if (s.match_available) {
            _ = s.tallyLit(s.window[s.strstart - 1]);
            s.match_available = false;
        }
        try s.flushBlock(true);
    }
};

/// Appends the raw deflate stream of input to out, as zlib writes it at
/// level 6 given all the input and Z_FINISH.
pub fn deflateRaw(alloc: std.mem.Allocator, input: []const u8, out: *std.ArrayList(u8)) error{OutOfMemory}!void {
    const s = try alloc.create(State);
    defer alloc.destroy(s);
    s.* = .{};
    s.input = input;
    s.out = out;
    s.alloc = alloc;
    s.initBlock();
    try s.deflateSlow();
}

// Property: inflating what deflateRaw writes gives the input back, for
// seeded swarm inputs: empty to 300 KB (several blocks and window slides),
// alphabets of 1 to 256 bytes, runs, and words with lines. std's inflater
// is the oracle; that the bytes are zlib's is corpus/effects.edn's
// effects-gzip-output-is-javas, against Java's.
test "deflateRaw round-trips through inflate for swarm inputs" {
    const a = std.testing.allocator;
    const seed: u64 = 0x7668;
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var input: std.ArrayList(u8) = .empty;
    defer input.deinit(a);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(a);
    const window = try a.alloc(u8, std.compress.flate.max_window_len);
    defer a.free(window);
    for (0..60) |case| {
        input.clearRetainingCapacity();
        out.clearRetainingCapacity();
        const len = r.uintLessThan(usize, switch (case % 4) {
            0 => 64,
            1 => 5000,
            2 => 70000,
            else => 300000,
        });
        const alpha = 1 + r.uintLessThan(u16, if (r.boolean()) 4 else 256);
        const run_bias = r.uintLessThan(u8, 4);
        while (input.items.len < len) {
            const b: u8 = @intCast(r.uintLessThan(u16, alpha));
            const reps = if (run_bias == 0) 1 + r.uintLessThan(usize, 300) else 1;
            try input.appendNTimes(a, b, @min(reps, len - input.items.len));
            if (run_bias == 1 and input.items.len > 8 and r.uintLessThan(u8, 8) == 0) {
                // Copy an earlier stretch, as text repeats words.
                const from = r.uintLessThan(usize, input.items.len - 4);
                const n = @min(1 + r.uintLessThan(usize, 600), input.items.len - from, len - input.items.len);
                try input.ensureUnusedCapacity(a, n);
                for (0..n) |k| input.appendAssumeCapacity(input.items[from + k]);
            }
        }
        try deflateRaw(a, input.items, &out);
        var reader = std.Io.Reader.fixed(out.items);
        var dec = std.compress.flate.Decompress.init(&reader, .raw, window);
        const back = dec.reader.allocRemaining(a, .unlimited) catch |e| {
            std.debug.print("seed {x} case {d}: inflate failed: {t}\n", .{ seed, case, e });
            return e;
        };
        defer a.free(back);
        std.testing.expectEqualSlices(u8, input.items, back) catch |e| {
            std.debug.print("seed {x} case {d} (len {d})\n", .{ seed, case, len });
            return e;
        };
    }
}
