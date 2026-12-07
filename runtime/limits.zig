//! Every bound of the runtime, in one place (docs/style.md: limits are named).
//! Exceeding one is a Clojure error that names it, never a crash.

/// Address space reserved for the value heap. Reserved, not committed:
/// pages cost memory only when touched, so a short script pays for what it
/// allocates.
pub const heap_bytes_max: usize = 4 << 30;

/// Address space for analysed code (nodes, fn prototypes): grows with the
/// amount of source loaded, about 40 bytes of node per byte of source.
pub const code_bytes_max: usize = 1 << 30;

// Under a memory cap (memcap.zig) the four regions above and below are
// sized to fit it, down to these floors; a cap that cannot hold them is
// refused at start with a message naming the cap.

/// The smallest heap: the core image's permanent part (up to 128 MB,
/// image.zig refuses to save a bigger one) and 32 MB to run in. An embedder's
/// image (Tern's, with its Clojure compiled in) counts against it.
pub const heap_bytes_min: usize = 160 << 20;
/// The heap's block, here so memcap can size the heap's tables (heap.zig).
pub const heap_block_bytes: usize = 32 << 10;
/// The collector's mark stack has one entry per this many heap bytes; a
/// full one is not an error (gc.zig rescans), so it covers 1/8 of the
/// heap's address space instead of all of it.
pub const mark_stack_bytes_per_slot: usize = 64;
/// The smallest code arena: the image's 15 MB and a script's analysis.
pub const code_bytes_min: usize = 32 << 20;
/// The smallest native stacks, evaluator's and each fiber's: deep Clojure
/// recursion ends in StackOverflowError at stack_guard_bytes from the end,
/// so a small stack costs call depth (about 8 KB a call), never a crash.
pub const eval_stack_bytes_min: usize = 16 << 20;
pub const fiber_stack_bytes_min: usize = 4 << 20;
/// Native stack below the evaluator's stack check, for what runs between
/// two calls: the printer, reader and equality at their own depth bounds.
pub const stack_guard_bytes: usize = 1 << 20;
/// Address space snabb maps besides the sized regions: the binary (8 MB),
/// libc, PCRE2's JIT, the value and binding stacks (8 MB), the threads of
/// lib_net. An idle script measured 18 MB.
pub const as_overhead_bytes: usize = 48 << 20;
/// Under an address-space cap, the part of it kept for fibers' stacks,
/// reserved as they start: 1/3. Each fiber's native stack is 1/512 of the
/// cap, at least fiber_stack_bytes_min, and its value stack 1/8 of that:
/// under 2 GB a fiber takes 4.6 MB and runs about 700 calls deep, and 140
/// run at once (pmap over 120 shells, 50 futures on a latch: corpus/effects.edn).
pub const as_fiber_share: usize = 3;
pub const as_fiber_stack_part: usize = 512;
/// Levels of cgroup read for memory.max, from the process's own up.
pub const cgroup_depth_max: u32 = 64;

/// Clojure call depth before StackOverflowError. JVM Clojure overflows near
/// 10k frames of simple recursion with a 1 MB stack; bb near 6k to 15k.
pub const call_depth_max: u32 = 20_000;

/// Native stack of the evaluator thread. Each Clojure call nests a few eval
/// frames of a few hundred bytes, so this covers call_depth_max with room.
pub const eval_stack_bytes: usize = 1 << 30;

/// Bytes allocated between collections at the least; past that, as many as
/// the last collection found live, so the heap grows to twice the live
/// data. A script that allocates less than this never collects: the
/// budgeted workloads allocate up to about 120 MB, and bb's peak RSS on
/// them is 110 to 145 MB, so a short script's memory stays near bb's.
/// Long-running processes pay it as idle heap; stage 5 measures them.
pub const gc_budget_bytes_min: usize = 128 << 20;

/// A process about to wait at least idle_gc_wait_ms (or with no deadline)
/// with every fiber parked collects first, when it allocated at least
/// idle_gc_bytes_min since the last collection, and gives the blocks left
/// empty back to the system (gc.idle): a server, REPL or watcher then sits
/// at its live data, not at the budget above.
pub const idle_gc_wait_ms: i32 = 100;
pub const idle_gc_bytes_min: usize = 8 << 20;

/// Value stack slots past its top that the collector scans too: a frame
/// being built writes there before it moves the top.
pub const gc_stack_margin_slots: u32 = 64;

/// Writable segments of the binary the collector scans as roots.
pub const gc_segments_max: u32 = 16;

/// Green threads at once (lib_fiber.zig): the main one, futures, Threads
/// and watched-descriptor handlers.
pub const fibers_max: usize = 256;
/// How long a busy fiber runs before the ready ones get a turn (lib_fiber.preempt).
pub const fiber_slice_ms: i64 = 10;
/// babashka.ffi callbacks alive at once (lib_ffi.zig's stub pool).
pub const ffi_callbacks_max: usize = 64;
/// The longest a babashka.ffi waitpid parks between looks while other
/// fibers run (lib_ffi.waitpidAmongFibers): how late a child's exit or stop
/// is seen at worst.
pub const ffi_waitpid_poll_ms: i64 = 20;
/// Integer arguments of a C call past the 8 in registers.
pub const ffi_stack_args_max: usize = 4;
/// Monitors (locking) held at once.
pub const monitors_max: usize = 1024;
/// Native stack reserved per fiber besides the main one; pages are taken
/// as it grows and given back when it ends.
pub const fiber_stack_bytes: usize = 256 << 20;

/// Value stack slots for locals of active frames.
pub const value_stack_slots: u32 = 1 << 20;

/// Dynamic bindings active at once (binding forms nested in active frames).
pub const binding_stack_max: u32 = 4096;

/// Reader nesting depth; deeper is a reader error, as in Clojure.
pub const reader_depth_max: u32 = 1024;
/// Child processes running at once (effects.qnt: Procs, TooManyProcs).
pub const procs_max: u32 = 256;
/// Process streams pumped at once: :in fed, :out and :err collected.
/// Three per child, so procs_max children can each have all three.
pub const pumps_max: usize = 3 * procs_max;
/// How long a pump waits for a free one before it fails (lib_proc.pumpSlot).
pub const pump_wait_ms: i64 = 60_000;
/// Sockets a server in the script watches at once (lib_proc.zig): its
/// listening sockets and open connections.
pub const watch_fds_max: usize = 256;
/// io_uring ring capacities (uring.zig): SQ flushes automatically when full,
/// and 1024 CQEs cover concurrent fibers, pumps and watched sockets without
/// overflowing in typical workloads while keeping ring memory small (~48 KB).
pub const uring_sq_entries: u16 = 256;
pub const uring_cq_entries: u32 = 1024;
/// What one pump may collect from a child's output.
pub const capture_bytes_max: usize = 1 << 30;
/// Arguments, or environment variables, of one child process.
pub const proc_args_max: usize = 1 << 16;
/// Bytes of the paths added to the classpath at run time (add-classpath).
pub const classpath_added_bytes_max: usize = 16 << 10;
/// Feature and form pairs in one #? form.
pub const reader_cond_pairs_max: u32 = 256;

/// Printer nesting depth before it gives up with an error.
pub const printer_depth_max: u32 = 4096;

/// Macroexpansion steps for one form: a macro that expands to itself forever.
pub const macroexpand_steps_max: u32 = 10_000;

/// Interned symbols and keywords (open addressing, load factor 1/2).
pub const intern_slots: u32 = 1 << 17;

/// Locals in one fn frame (params, lets, loop bindings).
pub const frame_locals_max: u32 = 4096;

/// Positional arguments of one call; apply beyond this is an error.
pub const call_args_max: u32 = 1 << 16;

/// Arguments of an interface method call on a deftype or reify instance.
pub const method_args_max: u32 = 64;

/// Native stack for PCRE2's JIT matcher; deeper backtracking is an error.
pub const regex_jit_stack_bytes: usize = 1 << 20;

/// Backtracking steps of one regex match before it gives up (pcre2's match
/// limit), so a catastrophic pattern ends in an error, not a hang.
pub const regex_match_steps_max: u32 = 10_000_000;

/// Capture groups of one pattern.
pub const regex_groups_max: u32 = 255;

/// Distinct patterns (source and flags) whose compiled code is shared by
/// every Regex of that pattern (regex.zig, interned); past it, a pattern is
/// compiled for itself.
pub const regex_interned_max: u32 = 65_536;

/// Split pieces trimmed on the stack before falling back to conj.
pub const regex_split_inline: u32 = 256;

/// Keys in one update-in path; a deeper path is an error that names it.
pub const update_in_depth_max: u32 = 256;

/// Directory levels below the root of one native glob walk (file-glob*).
pub const fs_walk_depth_max: u32 = 4096;

/// Arguments of one recur (the loop's or fn's bindings).
pub const recur_args_max: u32 = 64;

/// Arguments of one Java method or constructor call, as Java's own limit
/// of 255 parameters. Up to host_args_inline are evaluated in the calling
/// frame; a longer call (a record of many fields) takes a frame of its own.
pub const host_args_max: u32 = 255;
pub const host_args_inline: u32 = 16;

/// Java classes written in Clojure (clj/host.clj, classes.hosts). The
/// shim has about a hundred; scripts cannot add more.
pub const host_classes_max: u32 = 1024;

/// Elements of one Java array.
pub const array_len_max: usize = 1 << 28;

/// Dimensions of make-array, and indexes of one aget or aset.
pub const array_dims_max: usize = 8;

/// Request and response headers of one HTTP exchange (lib_net.zig).
pub const http_headers_max: u32 = 256;

/// Bytes of one HTTP response body, read whole (lib_net.zig).
pub const http_body_max: usize = 256 << 20;
