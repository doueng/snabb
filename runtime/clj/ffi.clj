;; babashka.ffi over lib_ffi.zig: C functions linked into snabb (SQLite and
;; part of libc), called by name or by function pointer, native memory in
;; arenas, and callbacks. snabb is a static binary and cannot dlopen, so
;; load-library accepts the libraries it links and refuses the rest.
;; A pointer is a java.lang.foreign.MemorySegment: an address, a size that
;; read and write check, and the arena that owns it, if any. Struct and
;; union layouts are not supported.
(ns babashka.ffi
  (:refer-clojure :exclude [read with-open])
  (:require [clojure.string :as str]
            [snabb.host :refer [defhost new*]]))

(declare arena-open?)

(defhost MemorySegment "java.lang.foreign.MemorySegment" [addr size arena]
  {:pr (fn [s] (str "MemorySegment{ address: 0x" (Long/toHexString (snabb.impl/field* s 0))
                    ", byteSize: " (snabb.impl/field* s 1) " }"))
   :statics {"ofAddress" (fn [a] (new* MemorySegment (long a) 0 nil))}}
  (address [_] addr)
  (byteSize [_] size)
  (isNative [_] true)
  (equals [_ o] (and (instance? MemorySegment o) (= addr (.address o)) (= size (.byteSize o))))
  (hashCode [_] (hash addr))
  (toString [this] (str "MemorySegment{ address: 0x" (Long/toHexString addr) ", byteSize: " size " }")))

(defhost Arena "java.lang.foreign.Arena" [kind state]
  {:ifaces [java.lang.AutoCloseable]}
  (close [this]
    (when (#{:global :auto} kind)
      (throw (UnsupportedOperationException. "Attempted to close a non-closeable session")))
    (when-not (:open? @state)
      (throw (IllegalStateException. "Already closed")))
    (let [{:keys [addrs cbs cleanups]} @state]
      (vswap! state assoc :open? false)
      (doseq [f (reverse cleanups)] (f))
      (doseq [c cbs] (snabb.impl/ffi-callback-free* c))
      (doseq [a addrs] (snabb.impl/ffi-free* a)))
    nil))

(defn- arena-open? [a] (or (nil? a) (:open? @(snabb.impl/field* a 1))))

(defn- own! [arena k x]
  (when-not (arena-open? arena)
    (throw (IllegalStateException. "Already closed")))
  (vswap! (snabb.impl/field* arena 1) update k conj x)
  x)

(defn- seg [addr size arena] (new* MemorySegment (long addr) (long size) arena))

(def null "The NULL pointer." (seg 0 0 nil))

(defn- native-segment? [p]
  (and (instance? MemorySegment p) (arena-open? (snabb.impl/field* p 2))))

(defn- pointer-ex [p]
  (ex-info (if (instance? MemorySegment p)
             (str "babashka.ffi: the pointer at address " (.address p) " belongs to a closed arena")
             (str "babashka.ffi: expected a pointer (a MemorySegment), got " (pr-str p)
                  ". Wrap a raw address with (ffi/segment addr)"))
           {:value p}))

(defn- as-pointer [p] (if (native-segment? p) p (throw (pointer-ex p))))

(defn- pointer-address [p]
  (cond (nil? p) 0
        (native-segment? p) (.address p)
        :else (throw (pointer-ex p))))

(defn- accessible [p]
  ;; as the JDK does for memory of a closed arena
  (when (and (instance? MemorySegment p) (not (native-segment? p)))
    (throw (IllegalStateException. "Already closed")))
  (let [p (as-pointer p)]
    (if (pos? (.byteSize p))
      p
      (throw (ex-info (str "babashka.ffi: the pointer at address " (.address p)
                           " has size 0; give it a size with reinterpret")
                      {:pointer p})))))

(defn- accessible-n [p n] (if (and (zero? n) (instance? MemorySegment p)) p (accessible p)))

(defn- check-bounds! [p off n]
  (let [size (.byteSize p)]
    (when (or (neg? off) (> (+ off n) size))
      (throw (IndexOutOfBoundsException.
              (str "Out of bound access on segment " p "; new offset = " off "; new length = " n))))))

;; ---------------------------------------------------------------- pointers

(defn segment
  "Returns a pointer to addr. The default size is zero.
  A specified nonzero size enables bounds checks."
  ([addr] (seg addr 0 nil))
  ([addr size] (seg addr size nil)))

(defn reinterpret
  "Returns a view of segment seg with byte size size. With an arena, the view
  is valid only while that arena is open, and the arena calls the optional
  cleanup function with the view when it closes."
  ([p size] (let [p (as-pointer p)] (seg (.address p) size (snabb.impl/field* p 2))))
  ([p size arena] (reinterpret p size arena nil))
  ([p size arena cleanup]
   (let [v (seg (.address (as-pointer p)) size arena)]
     (when cleanup (own! arena :cleanups #(cleanup v)))
     v)))

(declare sizeof alignof)

(defn slice
  "Returns a slice of seg at byte offset. By default, the slice ends with seg.
  len is an integer byte count, a type keyword, or a layout."
  ([p offset] (let [p (as-pointer p)] (slice p offset (- (.byteSize p) offset))))
  ([p offset len]
   (let [p (as-pointer p)
         n (long (if (integer? len) len (sizeof len)))]
     (check-bounds! p offset n)
     (seg (+ (.address p) offset) n (snabb.impl/field* p 2)))))

(defn address "Returns the native address of pointer p as a long." [p] (.address (as-pointer p)))
(defn size "Returns the size of pointer p in bytes. A pointer that C returned has size 0." [p] (.byteSize (as-pointer p)))
(defn pointer? "Returns true when x is a pointer." [x] (native-segment? x))
(defn null? "Returns true for a NULL pointer." [p] (zero? (.address (as-pointer p))))

(defn ptr->string
  "Reads a NUL-terminated UTF-8 string at pointer p. Returns nil for NULL.
  With limit, reads at most limit bytes and throws without a NUL in them."
  ([p]
   (let [p (as-pointer p)]
     (when-not (zero? (.address p))
       (if (zero? (.byteSize p))
         (snabb.impl/ffi-string-at* (.address p) -1)
         (or (snabb.impl/ffi-string-at* (.address p) (.byteSize p))
             (throw (IndexOutOfBoundsException. (str "No NUL byte in segment " p))))))))
  ([p limit]
   (let [p (as-pointer p)
         size (.byteSize p)
         limit (if (zero? size) (long limit) (min (long limit) size))]
     (when-not (zero? (.address p))
       (or (snabb.impl/ffi-string-at* (.address p) limit)
           (throw (ex-info (str "babashka.ffi: no NUL byte in the first " limit
                                " bytes at address " (.address p))
                           {:limit limit})))))))

;; ---------------------------------------------------------------- types

(def ^:private scalars
  ;; type -> [size code], codes as lib_ffi.Code: i8 u8 i16 u16 i32 u32 i64 f32 f64 bool
  {:int [4 4] :int32 [4 4] :uint [4 5] :uint32 [4 5]
   :long [8 6] :ulong [8 6] :int64 [8 6] :uint64 [8 6] :size_t [8 6] :ssize_t [8 6]
   :pointer [8 6] :string [8 6]
   :int16 [2 2] :uint16 [2 3] :int8 [1 0] :byte [1 0] :char [1 0] :uint8 [1 1]
   :bool [1 9] :double [8 8] :float [4 7]})

(defn- unsupported-layout [t]
  (ex-info (str "babashka.ffi: snabb does not support the layout " (pr-str t)) {:type t}))

(defn sizeof
  "Returns the size of a type keyword or layout, in bytes."
  [t]
  (cond (scalars t) (long (first (scalars t)))
        (and (vector? t) (= :array (first t))) (* (sizeof (nth t 1)) (long (nth t 2)))
        :else (throw (if (vector? t) (unsupported-layout t)
                         (ex-info (str "babashka.ffi: unknown type " t) {:type t})))))

(defn alignof
  "Returns the alignment of a type keyword or layout, in bytes."
  [t]
  (if (and (vector? t) (= :array (first t))) (alignof (nth t 1)) (sizeof t)))

(defn- code [t]
  (or (second (scalars t))
      (throw (ex-info (str "babashka.ffi: cannot read type " t) {:type t}))))

;; ---------------------------------------------------------------- arenas

(defn confined-arena "Returns an arena for one thread." [] (new* Arena :confined (volatile! {:open? true})))
(defn shared-arena "Returns an arena for multiple threads." [] (new* Arena :shared (volatile! {:open? true})))
(defn auto-arena "Returns an arena that is never released here (snabb has no finalizers)." [] (new* Arena :auto (volatile! {:open? true})))
(def ^:private the-global-arena (new* Arena :global (volatile! {:open? true})))
(defn global-arena "Returns the global arena." [] the-global-arena)

(defmacro with-open
  "Evaluates body with each name bound to its value. Calls .close on each
  value in reverse order when body returns or throws."
  [bindings & body]
  `(clojure.core/with-open ~bindings ~@body))

(defn- malloc! [arena n align]
  (when-not (instance? Arena arena)
    (throw (ex-info (str "babashka.ffi: expected an arena, got " (pr-str arena)) {:arena arena})))
  (when-not (arena-open? arena) (throw (IllegalStateException. "Already closed")))
  (let [a (snabb.impl/ffi-malloc* n align)]
    (own! arena :addrs a)
    (seg a n arena)))

(defn alloc
  "Allocates zeroed native memory in arena and returns its pointer.
  n is an integer byte count, a type keyword, or a layout. An integer byte
  count uses alignment 16."
  ([arena n] (if (integer? n) (malloc! arena n 16) (malloc! arena (sizeof n) (alignof n))))
  ([arena n alignment]
   (when-not (integer? alignment)
     (throw (ex-info (str "babashka.ffi: alloc takes an integer alignment, got " (pr-str alignment))
                     {:alignment alignment})))
   (malloc! arena (if (integer? n) n (sizeof n)) alignment)))

(defn string->ptr
  "Copies s into arena as a NUL-terminated UTF-8 string and returns its pointer."
  [arena s]
  (let [a (snabb.impl/ffi-cstr* s)
        n (inc (alength (.getBytes s "UTF-8")))]
    (own! arena :addrs a)
    (seg a n arena)))

;; ---------------------------------------------------------------- memory

(defn- array-read [p t n off]
  (let [elems (snabb.impl/ffi-read-vec* (+ (.address p) off) (code t) n)]
    (case t
      (:byte :char :int8 :uint8 :bool) elems
      (:int :uint :int32 :uint32) (int-array elems)
      (:int16 :uint16) (short-array elems)
      :double (double-array elems)
      :float (float-array elems)
      (long-array elems))))

(defn read
  "Reads a value of type t from p at byte offset (default 0). t is a type
  keyword or an [:array t n] layout, read as a vector."
  ([p t] (read p t 0))
  ([p t offset]
   (let [p (accessible p)
         off (long offset)]
     (cond
       (and (vector? t) (= :array (first t)))
       (let [[_ et n] t]
         (check-bounds! p off (sizeof t))
         (mapv #(read p et (+ off (* % (sizeof et)))) (range n)))
       (vector? t) (throw (unsupported-layout t))
       :else
       (do (check-bounds! p off (sizeof t))
           (let [v (snabb.impl/ffi-read* (+ (.address p) off) (code t))]
             (case t
               :pointer (seg v 0 nil)
               :string (when-not (zero? v) (snabb.impl/ffi-string-at* v -1))
               v)))))))

(defn write
  "Writes v as type t to p at byte offset (default 0). Returns nil."
  ([p t v] (write p t v 0))
  ([p t v offset]
   (let [p (accessible p)
         off (long offset)]
     (cond
       (and (vector? t) (= :array (first t)))
       (let [[_ et n] t]
         (check-bounds! p off (sizeof t))
         (doseq [[i x] (map-indexed vector (take n v))]
           (write p et x (+ off (* i (sizeof et))))))
       (vector? t) (throw (unsupported-layout t))
       (= :string t) (throw (ex-info "babashka.ffi: cannot write type :string; use write-string or string->ptr" {:type t}))
       :else
       (do (check-bounds! p off (sizeof t))
           (snabb.impl/ffi-write* (+ (.address p) off) (code t)
                                   (if (= :pointer t) (pointer-address v) v))))
     nil)))

(defn read-array
  "Copies n elements of type t from pointer p, at byte offset (default 0),
  into a new Java array: byte[] for the one-byte types, int[] for the
  four-byte integers, long[] for the eight-byte ones and pointers."
  ([p t n] (read-array p t n 0))
  ([p t n offset]
   (let [p (accessible-n p n)
         bytes-n (* (long n) (sizeof t))]
     (when (pos? n) (check-bounds! p offset bytes-n))
     (array-read p t n offset))))

(defn write-array
  "Copies array arr into memory at pointer p, at byte offset (default 0),
  as elements of type t. Returns nil."
  ([p t arr] (write-array p t arr 0))
  ([p t arr offset]
   (when (nil? arr)
     (throw (ex-info (str "babashka.ffi: " t " needs an array, got nil") {:type t :array arr})))
   (let [n (alength arr)
         p (accessible-n p n)]
     (when (pos? n)
       (check-bounds! p offset (* n (sizeof t)))
       (snabb.impl/ffi-write-seq* (+ (.address p) offset) (code t) arr))
     nil)))

(def ^:private memmove (delay (snabb.impl/ffi-sym* "memmove")))

(defn copy
  "Copies bytes from pointer src to pointer dst. Without n, copies the byte
  size of src. Supports overlapping regions, as with memmove. Returns nil."
  ([src dst] (let [s (accessible src)] (copy s dst (.byteSize s))))
  ([src dst n]
   (let [n (long n)
         s (accessible-n src n)
         d (accessible-n dst n)]
     (when (pos? n)
       (check-bounds! s 0 n)
       (check-bounds! d 0 n)
       (snabb.impl/ffi-call* @memmove "iii" "i" [(.address d) (.address s) n]))
     nil)))

(defn write-string
  "Writes s to p as a NUL-terminated UTF-8 string at byte offset (default 0).
  Returns nil."
  ([p s] (write-string p s 0))
  ([p s offset]
   (let [bs (.getBytes s "UTF-8")
         n (alength bs)
         p (accessible p)]
     (check-bounds! p offset (inc n))
     (snabb.impl/ffi-write-seq* (+ (.address p) offset) 0 bs)
     (snabb.impl/ffi-write* (+ (.address p) offset n) 0 0)
     nil)))

;; ---------------------------------------------------------------- libraries

(def ^:private linked
  ;; the libraries snabb links: a candidate naming one of them loads
  #"(?:^|/)(?:lib)?(?:sqlite3|c|m|pthread|dl)(?:[.-].*)?$")

(defn- os-key [] :linux)

(defn load-library
  "Loads a shared library and adds it to the symbol search. snabb is static
  and cannot load libraries: a candidate naming one it links (SQLite, libc)
  loads, and any other throws. lib can be a path, a vector of candidates, or
  a map of :mac, :linux and :windows to candidates."
  [lib]
  (let [paths (cond
                (map? lib) (let [v (or (get lib (os-key))
                                       (throw (ex-info (str "babashka.ffi: no library for OS " (os-key)) {:libs lib})))]
                             (mapv str (if (vector? v) v [v])))
                (vector? lib) (mapv str lib)
                :else [(str lib)])]
    (or (some (fn [p] (when (re-find linked p) {:path p})) paths)
        (throw (ex-info (str "babashka.ffi: cannot load library: " (str/join ", " paths)
                             " (snabb is a static executable and links only SQLite and libc)")
                        {:library lib})))))

(defn load-system-library
  "Loads a shared library by its short name, as load-library does."
  [name]
  (load-library (str "lib" name ".so")))

(defn find-symbol
  "Finds sym and returns a pointer to it. Returns nil for an unknown symbol."
  ([sym] (find-symbol nil sym))
  ([_lib sym] (some-> (snabb.impl/ffi-sym* (str sym)) (seg 0 nil))))

;; ---------------------------------------------------------------- calls

(def ^:private int-types
  #{:int :uint :long :ulong :int8 :uint8 :int16 :uint16 :int32 :uint32
    :int64 :uint64 :size_t :ssize_t :char :byte :bool :pointer :string})

(defn- check-type! [t ret? argtypes]
  (cond (vector? t) (throw (unsupported-layout t))
        (and (= :void t) (not ret?))
        (throw (ex-info (str "babashka.ffi: :void is not an argument type: " (pr-str argtypes)) {:argtypes argtypes}))
        (or (int-types t) (#{:double :float} t) (= :void t)) t
        :else (throw (ex-info (str "babashka.ffi: unknown type " (pr-str t)) {:type t}))))

(defn- kind [t] (case t :double "d" :float "f" "i"))

(defn- narrow
  "The value of type t in the low bits of raw, as Java's FFM gives it."
  [t raw]
  (case t
    (:int :int32) (let [x (bit-and raw 0xFFFFFFFF)] (if (>= x 0x80000000) (- x 0x100000000) x))
    (:uint :uint32) (bit-and raw 0xFFFFFFFF)
    (:int16) (let [x (bit-and raw 0xFFFF)] (if (>= x 0x8000) (- x 0x10000) x))
    (:uint16) (bit-and raw 0xFFFF)
    (:int8 :byte :char) (let [x (bit-and raw 0xFF)] (if (>= x 0x80) (- x 0x100) x))
    (:uint8) (bit-and raw 0xFF)
    :bool (not (zero? (bit-and raw 0xFF)))
    :pointer (seg raw 0 nil)
    :string (when-not (zero? raw) (snabb.impl/ffi-string-at* raw -1))
    :void nil
    raw))

(defn- arg-value
  "One argument as ffi-call* takes it; a string becomes a malloc'd copy
  that tmp collects, to free after the call."
  [t a tmp]
  (case t
    :pointer (pointer-address a)
    :string (cond (nil? a) 0
                  (string? a) (let [c (snabb.impl/ffi-cstr* a)] (vswap! tmp conj c) c)
                  :else (pointer-address a))
    :bool (if a 1 0)
    (:double :float) (double a)
    (if (instance? MemorySegment a) (.address a) (long a))))

(defn- tail-type [v]
  (cond (string? v) :string
        (or (nil? v) (instance? MemorySegment v)) :pointer
        (float? v) :double
        (boolean? v) :int
        :else :long))

(defn- arity-ex [sym expects got]
  (ex-info (str "babashka.ffi: " sym " expects " expects " args, got " got)
           {:symbol sym}))

(defn- resolve-fn [sym]
  (if (instance? MemorySegment sym)
    (.address sym)
    (or (snabb.impl/ffi-sym* sym)
        (throw (ex-info (str "babashka.ffi: symbol not found: " sym
                             " (snabb links SQLite and part of libc, and cannot load libraries)")
                        {:sym sym})))))

(defn- invoke [addr argtypes rettype args]
  (let [tmp (volatile! [])]
    (try
      (narrow rettype
              (snabb.impl/ffi-call* addr (apply str (map kind argtypes))
                                     (case rettype :void "v" :double "d" :float "f" "i")
                                     (mapv #(arg-value %1 %2 tmp) argtypes args)))
      (finally (doseq [c @tmp] (snabb.impl/ffi-free* c))))))

(defn cfn
  "Creates a Clojure function that calls the C function sym, a C symbol name
  or a function pointer. argtypes is a vector of argument types; a :& in it
  declares a variadic function. rettype is the return type."
  ([sym argtypes rettype] (cfn nil sym argtypes rettype))
  ([_lib sym argtypes rettype]
   (when-not (or (string? sym) (native-segment? sym))
     (throw (ex-info (str "babashka.ffi: C symbol must be a string or a pointer: " (pr-str sym)) {:sym sym})))
   (when (and (instance? MemorySegment sym) (zero? (.address sym)))
     (throw (ex-info "babashka.ffi: cannot bind the null address" {:sym sym})))
   (let [[fixed [_ & tail] :as split] (split-with #(not= :& %) argtypes)
         variadic? (some #(= :& %) argtypes)
         fixed (vec fixed)
         _ (doseq [t (concat fixed tail)] (check-type! t false argtypes))
         _ (check-type! rettype true argtypes)
         addr (delay (resolve-fn sym))
         n (count fixed)]
     (if-not variadic?
       (fn [& args]
         (when-not (= n (count args))
           (throw (arity-ex sym n (count args))))
         (invoke @addr fixed rettype args))
       (fn [& args]
         (when (< (count args) n)
           (throw (arity-ex sym (str "at least " n) (count args))))
         (let [extra (drop n args)
               tail-ts (if (seq tail)
                         (take (count extra) (cycle (map #(case % :float :double %) tail)))
                         (map tail-type extra))]
           (invoke @addr (into fixed tail-ts) rettype args)))))))

(defmacro defcfn
  "Defines name as a C function binding created by cfn:

      (defcfn sqlite3-open \"sqlite3_open\" [:string :pointer] :int)

  An optional docstring and attribute map can precede the C symbol. The
  wrapper form names the raw binding after the return type, then gives a fn
  tail that can call it."
  [name & args]
  (when (< (count args) 3)
    (throw (ex-info "babashka.ffi: defcfn needs a C symbol, argtypes and a return type" {:name name})))
  (let [[doc args] (if (and (string? (first args)) (string? (second args))) [(first args) (rest args)] [nil args])
        [attrs args] (if (map? (first args)) [(first args) (rest args)] [nil args])
        [csym argtypes rettype & more] args
        lib (:library attrs)
        m (cond-> (merge (meta name) (dissoc attrs :library))
            doc (assoc :doc doc))
        binding `(cfn ~(when lib `(let [l# ~lib] (if (fn? l#) (l#) (if (instance? clojure.lang.IDeref l#) @l# l#))))
                      ~csym ~argtypes ~rettype)]
    (if (seq more)
      (let [[raw & tail] more]
        `(def ~(with-meta name m)
           (let [~raw ~binding] (fn ~@tail))))
      `(def ~(with-meta name m) ~binding))))

;; ---------------------------------------------------------------- callbacks

(defn- cb-arg [t x]
  (case t
    :double x
    (narrow t x)))

(defn- cb-ret [t v]
  (case t
    :void 0
    :double (double (or v 0))
    :pointer (pointer-address v)
    :bool (if v 1 0)
    (long (or v 0))))

(defn callback
  "Creates a C function pointer that invokes f. arena owns the pointer, which
  is valid until the arena closes. f receives :pointer arguments as zero-size
  pointers and :bool arguments as booleans. Catch exceptions inside f: one
  that escapes is printed and the callback returns zero."
  [arena f argtypes rettype]
  (doseq [t argtypes] (check-type! t false argtypes))
  (check-type! rettype true argtypes)
  (when (some #{:float} (cons rettype argtypes))
    (throw (ex-info "babashka.ffi: callbacks do not support :float" {:argtypes argtypes :rettype rettype})))
  (when-not (arena-open? arena) (throw (IllegalStateException. "Already closed")))
  (let [g (fn [& xs]
            (try
              (cb-ret rettype (apply f (map cb-arg argtypes xs)))
              (catch Throwable e
                (binding [*out* *err*]
                  (println "babashka.ffi: uncaught exception in a callback:" (ex-message e)))
                0)))
        a (snabb.impl/ffi-callback* g (apply str (map #(if (= :double %) "d" "i") argtypes))
                                     (case rettype :void "v" :double "d" "i"))]
    (own! arena :cbs a)
    (seg a 0 arena)))
