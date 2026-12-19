;; The mutable JDK classes scripts make: java.util collections and the
;; java.io byte streams, as host classes (host.clj) over a volatile holding
;; a Clojure value. Collections print as that value, as bb prints them.
(ns snabb.jdk
  (:require [snabb.host :refer [defhost defenum new*]]))

(declare stream*)

(defn- state [this] (snabb.impl/field* this 0))

(defn- call-fn
  "A Clojure fn or a functional interface object (Function, Consumer...)."
  [f & args]
  (if-let [m (and (not (fn? f)) (some #(snabb.impl/method* f %) [:apply :accept :test :compare :run :call :get :applyAsInt :applyAsLong :applyAsDouble :applyAsBoolean]))]
    (apply m f args)
    (apply f args)))

(defn- join-str [open xs close]
  (str open (clojure.string/join ", " (map #(if (identical? % ::self) "(this Collection)" (str %)) xs)) close))

(defn- out-of-bounds [i n]
  (throw (IndexOutOfBoundsException. (str "Index " i " out of bounds for length " n))))

(defn- check-index [i n] (when-not (and (>= i 0) (< i n)) (out-of-bounds i n)))

(defn- vec-remove [v i] (into (subvec v 0 i) (subvec v (inc i))))

(defn- vec-insert [v i x] (into (conj (subvec v 0 i) x) (subvec v i)))

;; ---------------------------------------------------------------- Iterator

(defhost Iterator "java.util.Iterator" [s pos remove-fn]
  {}
  ;; pos: [elements returned, elements removed, the last one or ::none]
  (hasNext [_] (some? (seq @s)))
  (next [_] (if-let [xs (seq @s)]
              (do (vreset! s (rest xs)) (vswap! pos (fn [[n r _]] [(inc n) r (first xs)])) (first xs))
              (throw (java.util.NoSuchElementException.))))
  (remove [_]
    (let [[n r x] @pos]
      (cond (nil? remove-fn) (throw (UnsupportedOperationException. "remove"))
            (= x ::none) (throw (IllegalStateException.))
            :else (do (remove-fn x (- n r 1)) (vreset! pos [n (inc r) ::none]) nil))))
  (forEachRemaining [this f] (while (.hasNext this) (call-fn f (.next this)))))

(defn iterator*
  "An Iterator over xs; remove-fn, given the last element and its index
  in the collection, makes Iterator.remove work."
  ([xs] (iterator* xs nil))
  ([xs remove-fn] (new* Iterator (volatile! (seq xs)) (volatile! [0 0 ::none]) remove-fn)))

;; ---------------------------------------------------------------- lists

(defmacro ^:private deflist
  "A list class over a volatile vector. as is how it prints: :vector,
  :list, or nil for #object. vname's metadata may name :fields after the
  vector and the :new that fills them."
  [vname cname ifaces as & extra]
  `(defhost ~(with-meta vname nil) ~cname [~'a ~@(:fields (meta vname))]
     ~(merge {:ifaces `[~@ifaces java.util.Collection java.lang.Iterable]
              :new (or (:new (meta vname))
                       `(fn ([] (new* ~vname (volatile! [])))
                          ([x#] (new* ~vname (volatile! (if (number? x#) [] (vec x#)))))))}
             (case as
               :vector {:as `(fn [this#] (deref (state this#)))}
               :list {:as `(fn [this#] (apply list (deref (state this#))))}
               nil))
     (~'add [~'_ ~'x] (vswap! ~'a conj ~'x) true)
     (~'add [~'_ ~'i ~'x] (check-index ~'i (inc (count @~'a))) (vswap! ~'a vec-insert ~'i ~'x) nil)
     (~'addAll [~'_ ~'c] (let [n# (count @~'a)] (vswap! ~'a into ~'c) (not= n# (count @~'a))))
     (~'get [~'_ ~'i] (check-index ~'i (count @~'a)) (nth @~'a ~'i))
     (~'set [~'_ ~'i ~'x] (check-index ~'i (count @~'a)) (let [old# (nth @~'a ~'i)] (vswap! ~'a assoc ~'i ~'x) old#))
     (~'remove [~'_ ~'x]
      (if (integer? ~'x)
        (do (check-index ~'x (count @~'a)) (let [old# (nth @~'a ~'x)] (vswap! ~'a vec-remove ~'x) old#))
        (let [i# (.indexOf ^java.util.List @~'a ~'x)]
          (if (neg? i#) false (do (vswap! ~'a vec-remove i#) true)))))
     (~'removeIf [~'_ ~'p] (let [n# (count @~'a)] (vswap! ~'a #(vec (remove (fn [x#] (call-fn ~'p x#)) %))) (not= n# (count @~'a))))
     (~'size [~'_] (count @~'a))
     (~'count [~'_] (count @~'a))
     (~'isEmpty [~'_] (empty? @~'a))
     (~'clear [~'_] (vreset! ~'a []) nil)
     (~'contains [~'_ ~'x] (boolean (some #(= ~'x %) @~'a)))
     (~'indexOf [~'_ ~'x] (or (first (keep-indexed #(when (= ~'x %2) %1) @~'a)) -1))
     (~'lastIndexOf [~'_ ~'x] (or (last (keep-indexed #(when (= ~'x %2) %1) @~'a)) -1))
     (~'subList [~'_ ~'from ~'to] (new* ~vname (volatile! (subvec @~'a ~'from ~'to))))
     (~'sort [~'_ ~'cmp] (vswap! ~'a #(vec (if ~'cmp (sort (fn [x# y#] (call-fn ~'cmp x# y#)) %) (sort %)))) nil)
     (~'forEach [~'_ ~'f] (run! #(call-fn ~'f %) @~'a))
     (~'toArray [~'_] (object-array @~'a))
     (~'toArray [~'_ ~'_arr] (into-array (or (some-> (first @~'a) class) Object) @~'a))
     (~'iterator [~'_] (iterator* @~'a (fn [_# i#] (vswap! ~'a vec-remove i#))))
     (~'stream [~'_] (stream* @~'a))
     (~'seq [~'_] (seq @~'a))
     (~'nth [~'_ ~'i] (nth @~'a ~'i))
     (~'toString [~'_] (join-str "[" @~'a "]"))
     (~'equals [~'_ ~'o] (and (instance? java.util.List ~'o) (= @~'a (vec ~'o))))
     (~'hashCode [~'_] (reduce #(unchecked-int (+ (unchecked-multiply-int 31 %1) (hash %2))) 1 @~'a))
     ~@extra))

(deflist ArrayList "java.util.ArrayList" [java.util.List java.util.RandomAccess] :vector)

(deflist LinkedList "java.util.LinkedList" [java.util.List] :list
  (addFirst [_ x] (vswap! a #(into [x] %)) nil)
  (addLast [_ x] (vswap! a conj x) nil)
  (push [_ x] (vswap! a #(into [x] %)) nil)
  (offer [_ x] (vswap! a conj x) true)
  (getFirst [_] (if (seq @a) (first @a) (throw (java.util.NoSuchElementException.))))
  (getLast [_] (if (seq @a) (peek @a) (throw (java.util.NoSuchElementException.))))
  (peek [_] (first @a))
  (peekFirst [_] (first @a))
  (peekLast [_] (peek @a))
  (poll [_] (when-let [x (first @a)] (vswap! a subvec 1) x))
  (pollFirst [_] (when-let [x (first @a)] (vswap! a subvec 1) x))
  (pollLast [_] (when (seq @a) (let [x (peek @a)] (vswap! a pop) x)))
  (pop [_] (if (seq @a) (let [x (first @a)] (vswap! a subvec 1) x) (throw (java.util.NoSuchElementException.))))
  (removeFirst [_] (if (seq @a) (let [x (first @a)] (vswap! a subvec 1) x) (throw (java.util.NoSuchElementException.))))
  (removeLast [_] (if (seq @a) (let [x (peek @a)] (vswap! a pop) x) (throw (java.util.NoSuchElementException.)))))

(deflist ArrayDeque "java.util.ArrayDeque" [] nil
  (addFirst [_ x] (vswap! a #(into [x] %)) nil)
  (addLast [_ x] (vswap! a conj x) nil)
  (push [_ x] (vswap! a #(into [x] %)) nil)
  (offer [_ x] (vswap! a conj x) true)
  (offerFirst [_ x] (vswap! a #(into [x] %)) true)
  (offerLast [_ x] (vswap! a conj x) true)
  (getFirst [_] (if (seq @a) (first @a) (throw (java.util.NoSuchElementException.))))
  (getLast [_] (if (seq @a) (peek @a) (throw (java.util.NoSuchElementException.))))
  (peek [_] (first @a))
  (peekFirst [_] (first @a))
  (peekLast [_] (peek @a))
  (poll [_] (when-let [x (first @a)] (vswap! a subvec 1) x))
  (pollFirst [_] (when-let [x (first @a)] (vswap! a subvec 1) x))
  (pollLast [_] (when (seq @a) (let [x (peek @a)] (vswap! a pop) x)))
  (pop [_] (if (seq @a) (let [x (first @a)] (vswap! a subvec 1) x) (throw (java.util.NoSuchElementException.))))
  (removeFirst [_] (if (seq @a) (let [x (first @a)] (vswap! a subvec 1) x) (throw (java.util.NoSuchElementException.))))
  (removeLast [_] (if (seq @a) (let [x (peek @a)] (vswap! a pop) x) (throw (java.util.NoSuchElementException.)))))

;; ---------------------------------------------------------------- maps
;; State: {:m map, :ks key order or nil}. LinkedHashMap and TreeMap keep
;; an order; HashMap iterates in the Clojure map's order.

(defn- map-keys [{:keys [m ks]}] (or ks (keys m)))

(defn- map-entries [st] (map (fn [k] (clojure.lang.MapEntry/create k (get (:m st) k))) (map-keys st)))

(defn- map-put [{:keys [m ks] :as st} k v]
  (if (and ks (not (contains? m k)))
    (assoc st :m (assoc m k v) :ks (conj ks k))
    (assoc st :m (assoc m k v))))

(defn- map-del [st k]
  (-> st
      (update :m dissoc k)
      (update :ks #(when % (vec (remove (fn [x] (= x k)) %))))))

(defmacro ^:private defmap [vname cname ordered?]
  `(defhost ~vname ~cname [~'st]
     {:ifaces [java.util.Map]
      :new (fn ([] (new* ~vname (volatile! {:m {} :ks ~(when ordered? [])})))
             ([x#] (new* ~vname (volatile! (reduce (fn [s# [k# v#]] (map-put s# k# v#))
                                                   {:m {} :ks ~(when ordered? [])}
                                                   (if (map? x#) x# (when (instance? java.util.Map x#) (seq x#)))))))
             ([x# _lf#] (new* ~vname (volatile! {:m {} :ks ~(when ordered? [])})))
             ([x# _lf# _ao#] (new* ~vname (volatile! {:m {} :ks ~(when ordered? [])}))))
      :as (fn [this#] (let [s# (deref (state this#))] (if (:ks s#) (apply array-map (mapcat identity (map-entries s#))) (:m s#))))}
     (~'put [~'_ ~'k ~'v] (let [old# (get (:m @~'st) ~'k)] (vswap! ~'st map-put ~'k ~'v) old#))
     (~'putAll [~'_ ~'m] (doseq [[k# v#] ~'m] (vswap! ~'st map-put k# v#)))
     (~'putIfAbsent [~'_ ~'k ~'v] (let [old# (get (:m @~'st) ~'k)] (when (nil? old#) (vswap! ~'st map-put ~'k ~'v)) old#))
     (~'get [~'_ ~'k] (get (:m @~'st) ~'k))
     (~'valAt [~'_ ~'k] (get (:m @~'st) ~'k))
     (~'valAt [~'_ ~'k ~'nf] (get (:m @~'st) ~'k ~'nf))
     (~'getOrDefault [~'_ ~'k ~'d] (get (:m @~'st) ~'k ~'d))
     (~'containsKey [~'_ ~'k] (contains? (:m @~'st) ~'k))
     (~'containsValue [~'_ ~'v] (boolean (some #(= ~'v %) (vals (:m @~'st)))))
     (~'remove [~'_ ~'k] (let [old# (get (:m @~'st) ~'k)] (vswap! ~'st map-del ~'k) old#))
     (~'computeIfAbsent [~'_ ~'k ~'f]
      (if-let [v# (get (:m @~'st) ~'k)]
        v#
        (let [v# (call-fn ~'f ~'k)] (when (some? v#) (vswap! ~'st map-put ~'k v#)) v#)))
     (~'computeIfPresent [~'_ ~'k ~'f]
      (when-let [v# (get (:m @~'st) ~'k)]
        (let [nv# (call-fn ~'f ~'k v#)] (if (nil? nv#) (vswap! ~'st map-del ~'k) (vswap! ~'st map-put ~'k nv#)) nv#)))
     (~'compute [~'_ ~'k ~'f]
      (let [nv# (call-fn ~'f ~'k (get (:m @~'st) ~'k))] (if (nil? nv#) (vswap! ~'st map-del ~'k) (vswap! ~'st map-put ~'k nv#)) nv#))
     (~'merge [~'_ ~'k ~'v ~'f]
      (let [old# (get (:m @~'st) ~'k)
            nv# (if (nil? old#) ~'v (call-fn ~'f old# ~'v))]
        (if (nil? nv#) (vswap! ~'st map-del ~'k) (vswap! ~'st map-put ~'k nv#))
        nv#))
     (~'size [~'_] (count (:m @~'st)))
     (~'count [~'_] (count (:m @~'st)))
     (~'isEmpty [~'_] (empty? (:m @~'st)))
     (~'clear [~'_] (vreset! ~'st {:m {} :ks ~(when ordered? [])}) nil)
     (~'keySet [~'_] (set (map-keys @~'st)))
     (~'values [~'_] (mapv #(get (:m @~'st) %) (map-keys @~'st)))
     (~'entrySet [~'_] (set (map-entries @~'st)))
     (~'forEach [~'_ ~'f] (doseq [[k# v#] (map-entries @~'st)] (call-fn ~'f k# v#)))
     (~'seq [~'_] (seq (map-entries @~'st)))
     (~'iterator [~'_] (iterator* (map-entries @~'st)))
     (~'toString [~'_] (join-str "{" (map (fn [[k# v#]] (str k# "=" v#)) (map-entries @~'st)) "}"))
     (~'equals [~'_ ~'o] (and (instance? java.util.Map ~'o) (= (:m @~'st) (into {} ~'o))))
     (~'hashCode [~'_] (reduce + 0 (map (fn [[k# v#]] (bit-xor (hash k#) (hash v#))) (:m @~'st))))))

(defmap HashMap "java.util.HashMap" false)
(defmap ConcurrentHashMap "java.util.concurrent.ConcurrentHashMap" false)
;; Its keys are held strongly: no collector here sees a weak reference.
(defmap WeakHashMap "java.util.WeakHashMap" false)

(def ^:private Comparator (snabb.host/interface* "java.util.Comparator"))

;; ---------------------------------------------------------------- sets

(defmacro ^:private defset [vname cname ordered?]
  `(defhost ~vname ~cname [~'st]
     {:ifaces [java.util.Set java.util.Collection java.lang.Iterable]
      :new (fn ([] (new* ~vname (volatile! {:m {} :ks ~(when ordered? [])})))
             ([~'init] (new* ~vname (volatile! ~(if ordered?
                                                  `(reduce (fn [s# k#] (map-put s# k# true)) {:m {} :ks []} (when-not (number? ~'init) ~'init))
                                                  `{:m (persistent! (reduce (fn [m# k#] (assoc! m# k# true)) (transient {}) (when-not (number? ~'init) ~'init))) :ks nil})))))
      :as (fn [this#] (set (map-keys (deref (state this#)))))}
     (~'add [~'_ ~'x] (if (contains? (:m @~'st) ~'x) false (do (vswap! ~'st map-put ~'x true) true)))
     (~'addAll [~'_ ~'c] (let [n# (count (:m @~'st))] (doseq [x# ~'c] (vswap! ~'st map-put x# true)) (not= n# (count (:m @~'st)))))
     (~'contains [~'_ ~'x] (contains? (:m @~'st) ~'x))
     (~'remove [~'_ ~'x] (if (contains? (:m @~'st) ~'x) (do (vswap! ~'st map-del ~'x) true) false))
     (~'size [~'_] (count (:m @~'st)))
     (~'count [~'_] (count (:m @~'st)))
     (~'isEmpty [~'_] (empty? (:m @~'st)))
     (~'clear [~'_] (vreset! ~'st {:m {} :ks ~(when ordered? [])}) nil)
     (~'forEach [~'_ ~'f] (run! #(call-fn ~'f %) (map-keys @~'st)))
     (~'seq [~'_] (seq (map-keys @~'st)))
     (~'iterator [~'_] (iterator* (map-keys @~'st) (fn [x# _#] (vswap! ~'st map-del x#))))
     (~'stream [~'_] (stream* (map-keys @~'st)))
     (~'toArray [~'_] (object-array (map-keys @~'st)))
     (~'toString [~'_] (join-str "[" (map-keys @~'st) "]"))
     (~'equals [~'_ ~'o] (and (instance? java.util.Set ~'o) (= (set (keys (:m @~'st))) (set ~'o))))
     (~'hashCode [~'_] (reduce + 0 (map hash (keys (:m @~'st)))))))

(defset HashSet "java.util.HashSet" false)
(defset LinkedHashSet "java.util.LinkedHashSet" true)

;; ---------------------------------------------------------------- byte streams

(defn- signed-byte [n] (let [b (bit-and (long n) 0xff)] (if (> b 127) (- b 256) b)))

(defhost InputStream "java.io.InputStream" [] {:ifaces [java.io.Closeable]})
(defhost OutputStream "java.io.OutputStream" [] {:ifaces [java.io.Closeable]})

(defn- write-bytes [buf b off len]
  (vswap! buf into (map signed-byte) (take len (drop off (seq b)))))

(declare byte-range)

;; Its bytes are a byte[] that doubles as it fills, as Java's: a 30 MB
;; snapshot written whole costs 30 MB and a copy, not a vector of boxes.
(defn- baos-room [st len]
  (let [{:keys [a n]} @st
        need (+ n len)]
    (if (<= need (alength a))
      a
      (let [grown (byte-array (max need (* 2 (alength a)) 32))]
        (System/arraycopy a 0 grown 0 n)
        grown))))

(defn- baos-write [st b off len]
  (when (or (neg? off) (neg? len) (> (+ off len) (alength b))) (throw (IndexOutOfBoundsException.)))
  (let [a (baos-room st len) n (:n @st)]
    (System/arraycopy b off a n len)
    (vreset! st {:a a :n (+ n len)})))

(defn- baos-write1 [st b]
  (let [a (baos-room st 1) n (:n @st)]
    (aset-byte a n (signed-byte b))
    (vreset! st {:a a :n (inc n)})))

(defn- baos-bytes [st] (let [{:keys [a n]} @st] (byte-range a 0 n)))

(defhost ByteArrayOutputStream "java.io.ByteArrayOutputStream" [st]
  {:super OutputStream
   :ifaces [java.io.Closeable]
   :new (fn ([] (new* ByteArrayOutputStream (volatile! {:a (byte-array 32) :n 0})))
          ([n] (when (neg? n) (throw (IllegalArgumentException. (str "Negative initial size: " n))))
           (new* ByteArrayOutputStream (volatile! {:a (byte-array n) :n 0}))))}
  (write [_ b] (if (integer? b) (baos-write1 st b) (baos-write st b 0 (alength b))) nil)
  (write [_ b off len] (baos-write st b off len) nil)
  (writeBytes [_ b] (baos-write st b 0 (alength b)) nil)
  (writeTo [_ out] (.write out (baos-bytes st)) nil)
  (toByteArray [_] (baos-bytes st))
  (toString [_] (String. (baos-bytes st) "UTF-8"))
  (toString [_ charset] (String. (baos-bytes st) (str charset)))
  (size [_] (:n @st))
  (reset [_] (vswap! st assoc :n 0) nil)
  (flush [_] nil)
  (close [_] nil))

(defn- read-into [bs pos arr off len]
  (let [avail (- (count bs) @pos)]
    (cond (zero? len) 0
          (<= avail 0) -1
          :else (let [n (min len avail)]
                  (if (vector? bs)
                    (dotimes [i n] (aset-byte arr (+ off i) (nth bs (+ @pos i))))
                    (System/arraycopy bs @pos arr off n))
                  (vswap! pos + n)
                  n))))

(defn- bytes-between
  "BS's bytes from A to B as a fresh byte[]: BS a vector of bytes (a pipe's
  buffer) or a byte[] (ByteArrayInputStream's)."
  [bs a b]
  (if (vector? bs) (byte-array (subvec bs a b)) (byte-range bs a (- b a))))

(defn- input-methods
  "The reads of a stream over bs (a form over this's fields) with its read
  position pos."
  [bs]
  `[(~'read [~'_] (let [bs# ~bs] (if (< @~'pos (count bs#)) (let [b# (nth bs# @~'pos)] (vswap! ~'pos inc) (bit-and b# 0xff)) -1)))
    (~'read [~'_ ~'arr] (read-into ~bs ~'pos ~'arr 0 (alength ~'arr)))
    (~'read [~'_ ~'arr ~'off ~'len] (read-into ~bs ~'pos ~'arr ~'off ~'len))
    (~'readAllBytes [~'_] (let [bs# ~bs r# (bytes-between bs# (min @~'pos (count bs#)) (count bs#))] (vreset! ~'pos (count bs#)) r#))
    (~'readNBytes [~'_ ~'n] (let [bs# ~bs e# (min (count bs#) (+ @~'pos ~'n)) r# (bytes-between bs# (min @~'pos e#) e#)] (vreset! ~'pos e#) r#))
    (~'available [~'_] (max 0 (- (count ~bs) @~'pos)))
    (~'skip [~'_ ~'n] (let [k# (max 0 (min ~'n (- (count ~bs) @~'pos)))] (vswap! ~'pos + k#) k#))
    (~'transferTo [~'_ ~'out] (let [bs# ~bs r# (bytes-between bs# (min @~'pos (count bs#)) (count bs#))] (vreset! ~'pos (count bs#)) (.write ~'out r#) (alength r#)))
    (~'close [~'_] nil)])

(defmacro ^:private definput [vname cname fields opts bs & more]
  `(defhost ~vname ~cname ~fields ~opts ~@(input-methods bs) ~@more))

(definput ByteArrayInputStream "java.io.ByteArrayInputStream" [bs pos mark]
  {:super InputStream
   :ifaces [java.io.Closeable]
   ;; Its bytes are a byte[], as Java's buf: a 30 MB stream is 30 MB.
   :new (fn ([arr] (new* ByteArrayInputStream (byte-range arr 0 (alength arr)) (volatile! 0) (volatile! 0)))
          ([arr off len] (let [end (min (alength arr) (+ off len))]
                           (new* ByteArrayInputStream (byte-range arr 0 end) (volatile! off) (volatile! off)))))}
  bs
  (markSupported [_] true)
  (mark [_ _limit] (vreset! mark @pos) nil)
  (reset [_] (vreset! pos @mark) nil))

;; A pipe: the output stream's buffer, which the input stream reads.
(defhost PipedOutputStream "java.io.PipedOutputStream" [buf]
  {:super OutputStream
   :ifaces [java.io.Closeable]
   :new (fn ([] (new* PipedOutputStream (volatile! [])))
          ([in] (let [o (new* PipedOutputStream (volatile! []))] (.connect in o) o)))}
  (write [_ b] (if (integer? b) (vswap! buf conj (signed-byte b)) (write-bytes buf b 0 (alength b))) nil)
  (write [_ b off len] (write-bytes buf b off len) nil)
  (flush [_] nil)
  (close [_] nil))

(definput PipedInputStream "java.io.PipedInputStream" [src pos]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn ([] (new* PipedInputStream (volatile! nil) (volatile! 0)))
          ([out] (new* PipedInputStream (volatile! (snabb.impl/field* out 0)) (volatile! 0)))
          ([out _size] (new* PipedInputStream (volatile! (snabb.impl/field* out 0)) (volatile! 0))))}
  (if-let [b @src] @b [])
  (connect [_ out] (vreset! src (snabb.impl/field* out 0)) nil))

;; Files: a regular file's input stream holds its bytes from when it
;; opened (up to whole-file-max; a larger one reads through its
;; descriptor), and its output stream writes through, as Java's unbuffered one
;; does. Anything else, a pipe, a FIFO, a device or /proc/self/fd/N, is
;; opened once and read or written through that descriptor, as Java does
;; every file: a stream that never ends reads in part, and the stream
;; outlives the name it was opened by.
(defn- path-of-file [f] (if (string? f) f (.getPath f)))

(def ^:private whole-file-max
  "A regular file larger than this is read through its descriptor, as a
  special file is, not held whole: a script may list a 200 MB file from its head."
  (* 4 1024 1024))

(defn- special-file? [abs] (= :other (first (snabb.impl/file-stat* abs true))))

(defn- read-by-fd? [abs]
  (let [[kind size] (snabb.impl/file-stat* abs true)]
    (or (= :other kind) (and (= :file kind) (> size whole-file-max)))))

;; An fd field: the descriptor, -2 once readAllBytes has read it to its end
;; (and the pump closed it), -1 once closed.
(defn- fd-read-into [fd arr off len]
  (cond (zero? len) 0
        (= -2 @fd) -1
        (neg? @fd) (throw (java.io.IOException. "Stream Closed"))
        :else (loop []
                (let [c (snabb.impl/fd-read* @fd len)]
                  (cond (nil? c) -1
                        (zero? (alength c)) (recur)
                        :else (do (System/arraycopy c 0 arr off (alength c)) (alength c)))))))

(defn- byte-range [a off len]
  (let [r (byte-array len)] (System/arraycopy a off r 0 len) r))

(defn- concat-bytes [chunks total]
  (let [r (byte-array total)]
    (reduce (fn [off c] (System/arraycopy c 0 r off (alength c)) (+ off (alength c))) 0 chunks)
    r))

(defn- fd-read-n [fd n]
  (loop [chunks [] got 0]
    (if (>= got n)
      (concat-bytes chunks got)
      (let [a (byte-array (min 65536 (- n got)))
            k (fd-read-into fd a 0 (alength a))]
        (if (neg? k)
          (concat-bytes chunks got)
          (recur (conj chunks (byte-range a 0 k)) (+ got k)))))))

(defn- fd-read-all [fd]
  (cond (= -2 @fd) (byte-array 0)
        (neg? @fd) (throw (java.io.IOException. "Stream Closed"))
        :else (let [id (snabb.impl/pump-capture* @fd)]
                (vreset! fd -2)
                (snabb.impl/pump-take* id))))

(defn- fd-close [fd]
  (when (and @fd (>= @fd 0)) (snabb.impl/fd-close* @fd))
  (vreset! fd -1)
  nil)

(def ^:private fd-input-bodies
  {['read 1] `(let [a# (byte-array 1) n# (fd-read-into ~'fd a# 0 1)] (if (pos? n#) (bit-and (aget a# 0) 0xff) -1))
   ['read 2] `(fd-read-into ~'fd ~'arr 0 (alength ~'arr))
   ['read 4] `(fd-read-into ~'fd ~'arr ~'off ~'len)
   ['readAllBytes 1] `(fd-read-all ~'fd)
   ['readNBytes 2] `(fd-read-n ~'fd ~'n)
   ['available 1] `(if (neg? @~'fd) 0 (snabb.impl/fd-available* @~'fd))
   ['skip 2] `(long (alength (fd-read-n ~'fd ~'n)))
   ['transferTo 2] `(let [b# (fd-read-all ~'fd)] (.write ~'out b#) (long (alength b#)))
   ['close 1] `(fd-close ~'fd)})

(defmacro ^:private deffile-input []
  `(defhost ~'FileInputStream "java.io.FileInputStream" [~'bs ~'pos ~'path ~'fd]
     {:super InputStream
      :ifaces [java.io.Closeable]
      :new (fn [f#] (new-file-input f#))}
     ~@(for [[nm args body] (input-methods 'bs)]
         (if (= 'close nm)
           ;; A closed file's reads throw, as Java's do: fd -1 sends them
           ;; to the descriptor reads, which say Stream Closed.
           `(~nm ~args (fd-close ~'fd))
           `(~nm ~args (if @~'fd ~(fd-input-bodies [nm (count args)]) ~body))))))

(declare new-file-input)

(deffile-input)

(defn- new-file-input [f]
  (let [p (path-of-file f)
        abs (snabb.host/absolute* p)]
    (if (read-by-fd? abs)
      (new* FileInputStream [] (volatile! 0) p (volatile! (snabb.impl/fd-open* abs 0)))
      (let [b (when-not (.isDirectory (java.io.File. p)) (snabb.impl/file-read-bytes* abs))]
        (when-not b
          (throw (java.io.FileNotFoundException. (str p (if (.isDirectory (java.io.File. p)) " (Is a directory)" " (No such file or directory)")))))
        (new* FileInputStream (vec b) (volatile! 0) p (volatile! nil))))))

(declare new-file-output)

(defhost FileOutputStream "java.io.FileOutputStream" [path fd]
  {:super OutputStream
   :ifaces [java.io.Closeable]
   :new (fn ([f] (new-file-output f false))
          ([f append] (new-file-output f append)))}
  (write [this b] (if (integer? b) (.write this (byte-array [(signed-byte b)]) 0 1) (.write this b 0 (alength b))) nil)
  (write [_ b off len]
    (let [bs (if (and (zero? off) (= len (alength b))) b (byte-range b off len))]
      (if-let [d @fd]
        (if (neg? d)
          (throw (java.io.IOException. "Stream Closed"))
          (when (pos? len) (snabb.impl/fd-write* d bs)))
        (snabb.impl/file-write-bytes* path bs true)))
    nil)
  (flush [_] nil)
  (close [_] (when @fd (fd-close fd)) nil))

(defn- new-file-output [f append]
  (let [p (snabb.host/absolute* (path-of-file f))]
    (if (special-file? p)
      (new* FileOutputStream p (volatile! (snabb.impl/fd-open* p (if append 2 1))))
      (do (snabb.impl/file-write-bytes* p (byte-array 0) (boolean append))
          (new* FileOutputStream p (volatile! nil))))))

;; Buffered and filter streams pass through to the stream they wrap.
(defmacro ^:private defwrap-in [vname cname]
  `(defhost ~vname ~cname [~'in]
     {:super InputStream
      :ifaces [java.io.Closeable]
      :new (fn ([in#] (new* ~vname in#)) ([in# _size#] (new* ~vname in#)))}
     (~'read [~'_] (.read ~'in))
     (~'read [~'_ ~'arr] (.read ~'in ~'arr))
     (~'read [~'_ ~'arr ~'off ~'len] (.read ~'in ~'arr ~'off ~'len))
     (~'readAllBytes [~'_] (.readAllBytes ~'in))
     (~'readNBytes [~'_ ~'n] (.readNBytes ~'in ~'n))
     (~'available [~'_] (.available ~'in))
     (~'skip [~'_ ~'n] (.skip ~'in ~'n))
     (~'transferTo [~'_ ~'out] (.transferTo ~'in ~'out))
     (~'markSupported [~'_] (boolean (try (.markSupported ~'in) (catch Exception _# false))))
     (~'mark [~'_ ~'n] (.mark ~'in ~'n))
     (~'reset [~'_] (.reset ~'in))
     (~'close [~'_] (.close ~'in))))

(defwrap-in BufferedInputStream "java.io.BufferedInputStream")

(defn read-fully
  "DataInput.readFully: reads until arr[off, off+len) is full, or throws
  EOFException."
  ([in arr] (read-fully in arr 0 (alength arr)))
  ([in arr off len]
   (loop [got 0]
     (when (< got len)
       (let [n (.read in arr (+ off got) (- len got))]
         (when (neg? n) (throw (java.io.EOFException.)))
         (recur (+ got n)))))
   nil))

(defn- read-be
  "n bytes of in, big-endian, as a long."
  [in n]
  (loop [i 0 v 0]
    (if (< i n)
      (let [b (.read in)]
        (when (neg? b) (throw (java.io.EOFException.)))
        (recur (inc i) (bit-or (bit-shift-left v 8) b)))
      v)))

(defhost DataInputStream "java.io.DataInputStream" [in]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn [in] (new* DataInputStream in))}
  (read [_] (.read in))
  (read [_ arr] (.read in arr))
  (read [_ arr off len] (.read in arr off len))
  (readAllBytes [_] (.readAllBytes in))
  (readNBytes [_ n] (.readNBytes in n))
  (available [_] (.available in))
  (skip [_ n] (.skip in n))
  (transferTo [_ out] (.transferTo in out))
  (readFully [this arr] (read-fully this arr))
  (readFully [this arr off len] (read-fully this arr off len))
  (readByte [this] (unchecked-byte (read-be this 1)))
  (readUnsignedByte [this] (read-be this 1))
  (readBoolean [this] (not (zero? (read-be this 1))))
  (readShort [this] (unchecked-short (read-be this 2)))
  (readUnsignedShort [this] (read-be this 2))
  (readChar [this] (char (read-be this 2)))
  (readInt [this] (unchecked-int (read-be this 4)))
  (readLong [this] (read-be this 8))
  (close [_] (.close in)))

(defmacro ^:private defwrap-out [vname cname]
  `(defhost ~vname ~cname [~'out]
     {:super OutputStream
      :ifaces [java.io.Closeable]
      :new (fn ([out#] (new* ~vname out#)) ([out# _size#] (new* ~vname out#)))}
     (~'write [~'_ ~'b] (.write ~'out ~'b) nil)
     (~'write [~'_ ~'b ~'off ~'len] (.write ~'out ~'b ~'off ~'len) nil)
     (~'flush [~'_] (.flush ~'out) nil)
     (~'close [~'_] (.close ~'out) nil)))

;; Writers over a byte stream and over another writer. Both pass every write
;; through at once: flush and close reach what they wrap.
(defn- chars-of [x off len]
  (if (string? x) (subs x off (+ off len)) (String. ^chars x (int off) (int len))))

(defn- text-of [x]
  (cond (integer? x) (str (char x)) (string? x) x (char? x) (str x) :else (String. ^chars x)))

(defhost OutputStreamWriter "java.io.OutputStreamWriter" [out enc]
  {:super java.io.Writer
   :ifaces [java.io.Closeable]
   :new (fn ([out] (new* OutputStreamWriter out "UTF-8"))
          ([out enc] (new* OutputStreamWriter out (str enc))))}
  (write [_ x] (.write out (.getBytes ^String (text-of x) ^String enc)) nil)
  (write [_ x off len] (.write out (.getBytes ^String (chars-of x off len) ^String enc)) nil)
  (append [this x] (.write out (.getBytes (str x) ^String enc)) this)
  (getEncoding [_] (clojure.string/replace (clojure.string/upper-case enc) "-" ""))
  (flush [_] (.flush out) nil)
  (close [_] (.flush out) (.close out) nil))

(defhost BufferedWriter "java.io.BufferedWriter" [w]
  {:super java.io.Writer
   :ifaces [java.io.Closeable]
   :new (fn ([w] (new* BufferedWriter w)) ([w _size] (new* BufferedWriter w)))}
  (write [_ x] (.write w ^String (text-of x)) nil)
  (write [_ x off len] (.write w ^String (chars-of x off len)) nil)
  (newLine [_] (.write w "\n") nil)
  (append [this x] (.write w (str x)) this)
  (flush [_] (.flush w) nil)
  (close [_] (.flush w) (.close w) nil))

(defwrap-out BufferedOutputStream "java.io.BufferedOutputStream")
(defwrap-out DataOutputStream "java.io.DataOutputStream")

;; java.util.zip: the whole compressed stream is read when the stream
;; opens and inflated at once; output collects and is framed on finish.
(definput GZIPInputStream "java.util.zip.GZIPInputStream" [bs pos]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn ([in] (new* GZIPInputStream (vec (snabb.impl/zip-inflate* (.readAllBytes in) :gzip)) (volatile! 0)))
          ([in _size] (new* GZIPInputStream (vec (snabb.impl/zip-inflate* (.readAllBytes in) :gzip)) (volatile! 0))))}
  bs)

;; An Inflater only says which framing to expect: zlib, or raw deflate
;; when nowrap.
(defhost Inflater "java.util.zip.Inflater" [nowrap]
  {:new (fn ([] (new* Inflater false)) ([nowrap] (new* Inflater (boolean nowrap))))}
  (end [_] nil))

;; Unlike GZIPInputStream, which reads its header when it opens, this reads
;; and inflates its stream at the first read, so bad data throws there, as
;; Java's does (babashka.http-client tries zlib, then raw deflate).
(definput InflaterInputStream "java.util.zip.InflaterInputStream" [src pos]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn ([in] (new* InflaterInputStream (delay (vec (snabb.impl/zip-inflate* (.readAllBytes in) :zlib))) (volatile! 0)))
          ([in inflater] (let [kind (if (snabb.impl/field* inflater 0) :raw :zlib)]
                           (new* InflaterInputStream (delay (vec (snabb.impl/zip-inflate* (.readAllBytes in) kind))) (volatile! 0))))
          ([in inflater _size] (let [kind (if (snabb.impl/field* inflater 0) :raw :zlib)]
                                 (new* InflaterInputStream (delay (vec (snabb.impl/zip-inflate* (.readAllBytes in) kind))) (volatile! 0)))))}
  (force src))

(defmacro ^:private defzip-out [vname cname container]
  `(defhost ~vname ~cname [~'out ~'buf ~'done]
     {:super OutputStream
      :ifaces [java.io.Closeable]
      :new (fn ([out#] (new* ~vname out# (volatile! []) (volatile! false)))
             ([out# _x#] (new* ~vname out# (volatile! []) (volatile! false)))
             ([out# _x# _y#] (new* ~vname out# (volatile! []) (volatile! false))))}
     (~'write [~'_ ~'b] (if (integer? ~'b) (vswap! ~'buf conj (signed-byte ~'b)) (write-bytes ~'buf ~'b 0 (alength ~'b))) nil)
     (~'write [~'_ ~'b ~'off ~'len] (write-bytes ~'buf ~'b ~'off ~'len) nil)
     (~'flush [~'_] nil)
     (~'finish [~'_] (when-not @~'done (vreset! ~'done true) (.write ~'out (snabb.impl/zip-deflate* (byte-array @~'buf) ~container))) nil)
     (~'close [~'this] (.finish ~'this) (.close ~'out) nil)))

(defzip-out GZIPOutputStream "java.util.zip.GZIPOutputStream" :gzip)
(defzip-out DeflaterOutputStream "java.util.zip.DeflaterOutputStream" :zlib)

;; java.util.zip.CRC32 (PNG chunks): the value goes on from update to update.
(defhost CRC32 "java.util.zip.CRC32" [v]
  {:new (fn [] (new* CRC32 (volatile! 0)))}
  (update [_ b]
    (vreset! v (if (integer? b)
                 (snabb.impl/zip-crc32* @v (byte-array [(unchecked-byte b)]) 0 1)
                 (snabb.impl/zip-crc32* @v b 0 (alength b))))
    nil)
  (update [_ b off len] (vreset! v (snabb.impl/zip-crc32* @v b off len)) nil)
  (getValue [_] @v)
  (reset [_] (vreset! v 0) nil))

;; Pushback over any InputStream: unread bytes come back first.
(defhost PushbackInputStream "java.io.PushbackInputStream" [in back size]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn ([in] (new* PushbackInputStream in (volatile! ()) 1))
          ([in n] (when-not (pos? n) (throw (IllegalArgumentException. "size <= 0")))
                  (new* PushbackInputStream in (volatile! ()) n)))}
  (read [_] (if-let [b (first @back)] (do (vswap! back rest) (bit-and b 0xff)) (.read in)))
  (read [this arr] (.read this arr 0 (alength arr)))
  (read [this arr off len]
    (if (zero? len)
      0
      (loop [i 0]
        (if (< i len)
          (let [b (if (and (pos? i) (empty? @back) (<= (.available in) 0)) -1 (.read this))]
            (if (neg? b)
              (if (zero? i) -1 i)
              (do (aset-byte arr (+ off i) (unchecked-byte b)) (recur (inc i)))))
          i))))
  (unread [this x]
    (if (integer? x)
      (do (when (>= (count @back) size) (throw (java.io.IOException. "Push back buffer is full")))
          (vswap! back conj (unchecked-byte x)) nil)
      (.unread this x 0 (alength x))))
  (unread [_ arr off len]
    (when (> (+ len (count @back)) size) (throw (java.io.IOException. "Push back buffer is full")))
    (vswap! back #(concat (map (fn [i] (aget arr (+ off i))) (range len)) %)) nil)
  (available [_] (+ (count @back) (.available in)))
  (readAllBytes [_] (let [pre @back] (vreset! back ()) (byte-array (concat pre (seq (.readAllBytes in))))))
  (skip [_ n] (let [k (min n (count @back))] (vswap! back #(drop k %)) (+ k (.skip in (- n k)))))
  (markSupported [_] false)
  (close [_] (.close in)))

;; Streams read one after another, each closed when it runs out, as Java's.
(defhost SequenceInputStream "java.io.SequenceInputStream" [ins]
  {:super InputStream
   :ifaces [java.io.Closeable]
   :new (fn ([a b] (new* SequenceInputStream (volatile! (list a b))))
          ([e] (new* SequenceInputStream (volatile! (seq (iterator-seq e))))))}
  (read [_]
    (loop []
      (if-let [in (first @ins)]
        (let [b (.read in)]
          (if (neg? b) (do (.close in) (vswap! ins rest) (recur)) b))
        -1)))
  (read [this arr] (.read this arr 0 (alength arr)))
  (read [_ arr off len]
    (if (zero? len)
      0
      (loop []
        (if-let [in (first @ins)]
          (let [n (.read in arr off len)]
            (if (neg? n) (do (.close in) (vswap! ins rest) (recur)) n))
          -1))))
  (readAllBytes [_]
    (let [bs (mapcat #(seq (.readAllBytes %)) @ins)]
      (run! #(.close %) @ins)
      (vreset! ins ())
      (byte-array bs)))
  (available [_] (if-let [in (first @ins)] (.available in) 0))
  (close [_] (run! #(.close %) @ins) (vreset! ins ()) nil))

;; ---------------------------------------------------------------- threads
;; snabb runs one thread (docs/index.html#threads): a Thread runs its body when
;; started, an executor when a task is submitted, so join and get find the
;; work done. Code that waits on a thread that never finishes cannot run.

(defn- run-task
  "Run a Runnable, Callable or fn; its value."
  [t]
  (cond (fn? t) (t)
        (snabb.impl/method* t :call) (.call t)
        (snabb.impl/method* t :run) (.run t)
        (snabb.impl/method* t :get) (.get t)
        :else (t)))

(declare Thread)

(def ^:private thread-ids (volatile! 1))

(defn- new-thread [f nm]
  (let [id (vswap! thread-ids inc)]
    (new* Thread (volatile! {:f f :name (or nm (str "Thread-" (- id 2))) :id id :state :new :daemon false :interrupted false}))))

(def ^:private main-thread (delay (new* Thread (volatile! {:name "main" :id 1 :state :runnable :daemon false :interrupted false}))))

;; Each started Thread by the id of the fiber running it (lib_fiber.zig).
(def ^:private by-fiber (volatile! {}))

;; The main fiber's id (slot 0, generation 1: lib_fiber.zig's init).
(def ^:private main-fiber (snabb.impl/fiber-current*))

(declare adopt)

(defn- current []
  (let [id (snabb.impl/fiber-current*)]
    (or (get @by-fiber id)
        (if (= id main-fiber) @main-thread (adopt id)))))

(def ^:private default-handler (volatile! nil))

(def ^:private pool-ids (volatile! 0))

(defn- adopt
  "The Thread of fiber id, which runs a future or an executor's task and no
  Thread of its own: one made on first ask, as bb's pool thread, so
  Thread/currentThread there is not main's and interrupting it interrupts
  that fiber (a shell's Ctrl+C interrupted the main thread). Ones whose fiber
  ended are dropped first."
  [id]
  (vswap! by-fiber (fn [m] (into {} (filter (fn [[k t]] (or (not (:adopted @(state t))) (snabb.impl/fiber-alive?* k)))) m)))
  (let [t (new* Thread (volatile! {:name (str "CLI-agent-send-off-pool-" (dec (vswap! pool-ids inc)))
                                   :id (vswap! thread-ids inc) :state :runnable :daemon true
                                   :interrupted false :fiber id :adopted true}))]
    (vswap! by-fiber assoc id t)
    t))

(defn- uncaught [t e]
  (binding [*out* *err*]
    (println (str "Exception in thread \"" (:name @(state t)) "\" " (.getName (class e)) (when (ex-message e) (str ": " (ex-message e)))))))

(defhost Thread "java.lang.Thread" [st]
  {:ifaces [java.lang.Runnable]
   :new (fn ([] (new-thread nil nil))
          ([a] (if (string? a) (new-thread nil a) (new-thread a nil)))
          ([a b] (if (string? b) (new-thread a b) (new-thread b nil)))
          ([_group f nm] (new-thread f nm))
          ([_group f nm _stack] (new-thread f nm)))
   :statics {"currentThread" current
             "interrupted" (fn [] (let [t (current) i (:interrupted @(state t))]
                                    (vswap! (state t) assoc :interrupted false)
                                    (boolean (or (snabb.impl/fiber-interrupted?* (snabb.impl/fiber-current*) true) i))))
             "onSpinWait" (fn [] (snabb.impl/fiber-yield*))
             "yield" (fn [] (snabb.impl/fiber-yield*))
             "activeCount" (fn [] (inc (count @by-fiber)))
             "setDefaultUncaughtExceptionHandler" (fn [h] (vreset! default-handler h) nil)
             "getDefaultUncaughtExceptionHandler" (fn [] @default-handler)
             "startVirtualThread" (fn [f] (doto (new-thread f nil) (.start)))
             "MIN_PRIORITY" 1
             "NORM_PRIORITY" 5
             "MAX_PRIORITY" 10}}
  ;; A fiber of its own, without the starter's bindings, as in bb.
  (start [this]
    (when-not (= :new (:state @st)) (throw (IllegalStateException. "Thread already started")))
    (vswap! st assoc :state :runnable)
    (let [body (fn []
                 (vswap! by-fiber assoc (snabb.impl/fiber-current*) this)
                 (try (when-let [f (:f @st)] (run-task f))
                      (catch Throwable e
                        (if-let [h (or (:handler @st) @default-handler)] (.uncaughtException h this e) (uncaught this e)))
                      (finally
                        (vswap! by-fiber dissoc (snabb.impl/fiber-current*))
                        (vswap! st assoc :state :terminated))))]
      (vswap! st assoc :fiber (snabb.impl/fiber-spawn* body (boolean (:daemon @st)) false)))
    nil)
  (run [_] (when-let [f (:f @st)] (run-task f)) nil)
  (join [_] (when-let [id (:fiber @st)] (snabb.impl/fiber-join* id -1)) nil)
  (join [_ ms] (when-let [id (:fiber @st)] (snabb.impl/fiber-join* id (if (pos? ms) ms -1))) nil)
  (isAlive [_] (boolean (and (= :runnable (:state @st)) (or (nil? (:fiber @st)) (snabb.impl/fiber-alive?* (:fiber @st))))))
  (getName [_] (:name @st))
  (setName [_ n] (vswap! st assoc :name n) nil)
  (isDaemon [_] (:daemon @st))
  (setDaemon [_ b] (vswap! st assoc :daemon b) nil)
  ;; A started thread's flag is its fiber's, which its waits see.
  (interrupt [this]
    (if-let [id (if (identical? this @main-thread) main-fiber (:fiber @st))]
      (snabb.impl/fiber-interrupt* id)
      (vswap! st assoc :interrupted true))
    nil)
  (isInterrupted [this]
    (if-let [id (if (identical? this @main-thread) main-fiber (:fiber @st))]
      (snabb.impl/fiber-interrupted?* id false)
      (boolean (:interrupted @st))))
  (getId [_] (:id @st))
  (threadId [_] (:id @st))
  (getState [_] (str (clojure.string/upper-case (name (:state @st)))))
  (getPriority [_] 5)
  (setPriority [_ _p] nil)
  (isVirtual [_] false)
  (setUncaughtExceptionHandler [_ h] (vswap! st assoc :handler h) nil)
  (getStackTrace [_] (object-array 0))
  (getContextClassLoader [_] nil)
  (toString [_] (str "Thread[#" (:id @st) "," (:name @st) ",5,main]")))

;; ---------------------------------------------------------------- futures

(def ^:private Future (snabb.impl/host-class* "java.util.concurrent.Future" nil [] [] {}))

(declare time-unit-ms)

;; Waits go through await!, which parks this fiber (lib_fiber.zig) until
;; ready? holds or ms pass; whatever can make it hold calls wake!. It throws
;; InterruptedException at Thread.interrupt, as Java's blocking calls do;
;; await-u! does not, as a lock's lock and CompletableFuture's join.
(defn- await-wait
  [obj ready? ms interruptible]
  (let [deadline (when ms (+ (System/currentTimeMillis) (long ms)))]
    (loop []
      (cond (ready?) true
            (and deadline (>= (System/currentTimeMillis) deadline)) false
            :else (do (snabb.impl/fiber-park* obj (if deadline (max 0 (- deadline (System/currentTimeMillis))) -1) interruptible)
                      (recur))))))

(defn- await! [obj ready? ms] (await-wait obj ready? ms true))
(defn- await-u! [obj ready? ms] (await-wait obj ready? ms false))

(defn- wake! [obj] (snabb.impl/fiber-unpark* obj) nil)

(defn- task-done? [st] (not (contains? @st :task)))

;; A task's state: {:task f} until it ends, then {:value v}, {:error e} or
;; {:cancelled true}; a cancel while it runs keeps the cancel.
(defn- run-task! [st]
  (when-let [t (:task @st)]
    (when-not (:running @st)
      (vswap! st assoc :running true)
      (let [r (try {:value (run-task t)} (catch Throwable e {:error e}))]
        (vswap! st #(if (:cancelled %) % r))
        (wake! st)))))

(defn- async-task
  "An instance of cls over a task that a daemon fiber of its own runs;
  after, if given, runs when it ends."
  [cls f & [after]]
  (let [st (volatile! {:task f})]
    (snabb.impl/fiber-spawn* (fn [] (try (run-task! st) (finally (when after (after))))) true false)
    (new* cls st)))

(defn- future-get [st]
  (let [{:keys [value error cancelled]} @st]
    (cond cancelled (throw (java.util.concurrent.CancellationException.))
          error (throw (java.util.concurrent.ExecutionException. error))
          :else value)))

(defn- await-get [st & [timeout unit]]
  (if (await! st #(task-done? st) (when unit (time-unit-ms unit timeout)))
    (future-get st)
    (throw (java.util.concurrent.TimeoutException.))))

(defn- cancel! [st]
  (if (task-done? st) false (do (vreset! st {:cancelled true}) (wake! st) true)))

(defhost FutureTask "java.util.concurrent.FutureTask" [st]
  {:ifaces [Future java.lang.Runnable]
   :new (fn ([f] (new* FutureTask (volatile! {:task f})))
          ([f v] (new* FutureTask (volatile! {:task (fn [] (run-task f) v)}))))}
  (run [_] (run-task! st) nil)
  (get [_] (await-get st))
  (get [_ timeout unit] (await-get st timeout unit))
  (deref [_] (await-get st))
  (isDone [_] (task-done? st))
  (isCancelled [_] (boolean (:cancelled @st)))
  (cancel [_ _interrupt] (cancel! st))
  (resultNow [_] (future-get st))
  (state [_] (cond (not (task-done? st)) "RUNNING" (:cancelled @st) "CANCELLED" (:error @st) "FAILED" :else "SUCCESS")))

(def Executor (snabb.host/interface* "java.util.concurrent.Executor"))
(def ExecutorServiceIface (snabb.host/interface* "java.util.concurrent.ExecutorService"))

;; A pool without :max runs each task in a fiber of its own. One with :max
;; (newFixedThreadPool, newSingleThreadExecutor) queues its tasks and runs at
;; most :max at once, in submission order, as Java's workers take them from
;; their queue (a vector: snabb's PersistentQueue/EMPTY is the empty list):
;; a fixed pool of 4 given 2000 tasks runs 4 children at a time,
;; not 2000 fibers, and a single thread runs its tasks one after another.
(defn- pool-take! [st]
  (let [q (:queue @st)]
    (when (seq q)
      (vswap! st assoc :queue (subvec q 1))
      (nth q 0))))

(defn- pool-worker [st]
  (snabb.impl/fiber-spawn*
   (fn []
     (try (loop []
            (when-let [t (pool-take! st)]
              (try (run-task! t) (finally (vswap! st update :live dec) (wake! st)))
              (recur)))
          (finally (vswap! st update :workers dec))))
   true false))

(defn- pool-task [st f]
  (vswap! st update :live (fnil inc 0))
  (if-let [mx (:max @st)]
    (let [t (volatile! {:task f})]
      (vswap! st update :queue (fnil conj []) t)
      (when (< (:workers @st 0) mx)
        (vswap! st update :workers (fnil inc 0))
        (pool-worker st))
      (new* FutureTask t))
    (async-task FutureTask f (fn [] (vswap! st update :live dec) (wake! st)))))

(defn- pool-drop!
  "shutdownNow: the queued tasks, which will not run, as a list."
  [st]
  (let [q (:queue @st)]
    (vswap! st #(-> % (assoc :queue []) (update :live - (count q))))
    (doseq [t q] (vreset! t {:cancelled true}) (wake! t))
    (java.util.ArrayList. ^java.util.Collection (vec q))))

(defn- delayed
  "schedule: task after delay, in a fiber of its own; a cancel meanwhile
  means it never runs, as Java's."
  [st task delay unit]
  (let [ft (volatile! {:task ::delayed})]
    (vswap! st update :live (fnil inc 0))
    (snabb.impl/fiber-spawn*
     (fn []
       (try (Thread/sleep (long (max 0 (time-unit-ms unit delay))))
            (when-not (or (task-done? ft) (:shutdown @st))
              (vreset! ft {:task task})
              (run-task! ft))
            (finally (vswap! st update :live dec) (wake! st))))
     true false)
    (new* FutureTask ft)))

(defn- periodic [st task delay period unit]
  (let [ft (volatile! {:task ::periodic})]
    (vswap! st update :live (fnil inc 0))
    (snabb.impl/fiber-spawn*
     (fn []
       (try (Thread/sleep (long (time-unit-ms unit delay)))
            (loop []
              (when-not (or (task-done? ft) (:shutdown @st))
                (run-task task)
                (Thread/sleep (long (max 1 (time-unit-ms unit period))))
                (recur)))
            (catch Throwable e (vswap! ft #(if (task-done? ft) % {:error e})) (wake! ft))
            (finally (vswap! st update :live dec) (wake! st))))
     true false)
    (new* FutureTask ft)))

(defmacro ^:private defexecutor
  "A pool class: every task a fiber (pool-task), so sizes and policies are
  accepted and do nothing."
  [vname cname]
  `(defhost ~vname ~cname [~'st]
     {:ifaces [Executor ExecutorServiceIface java.io.Closeable]
      :new (fn [& _#] (new* ~vname (volatile! {:live 0})))}
     ~@'[
  (submit [_ task] (pool-task st task))
  (submit [_ task v] (pool-task st (fn [] (run-task task) v)))
  (execute [_ task] (pool-task st (fn [] (try (run-task task) (catch Throwable e (uncaught (current) e))))) nil)
  (invokeAll [_ tasks] (let [fs (mapv #(pool-task st %) tasks)] (run! #(try (.get %) (catch Throwable _ nil)) fs) (java.util.ArrayList. fs)))
  (invokeAll [_ tasks _timeout _unit] (let [fs (mapv #(pool-task st %) tasks)] (run! #(try (.get %) (catch Throwable _ nil)) fs) (java.util.ArrayList. fs)))
  (invokeAny [_ tasks] (let [fs (mapv #(pool-task st %) tasks)
                             done (fn [] (some #(when (and (.isDone %) (not (:error @(state %)))) %) fs))]
                         (await! (state (first fs)) #(or (done) (every? (fn [f] (.isDone f)) fs)) nil)
                         (if-let [f (done)] (.get f) (.get (first fs)))))
  (schedule [_ task delay unit] (delayed st task delay unit))
  (scheduleAtFixedRate [_ task delay period unit] (periodic st task delay period unit))
  (scheduleWithFixedDelay [_ task delay period unit] (periodic st task delay period unit))
  (shutdown [_] (vswap! st assoc :shutdown true) (wake! st) nil)
  (shutdownNow [_] (vswap! st assoc :shutdown true) (let [l (pool-drop! st)] (wake! st) l))
  (isShutdown [_] (boolean (:shutdown @st)))
  (isTerminated [_] (boolean (and (:shutdown @st) (zero? (:live @st 0)))))
  (awaitTermination [_ timeout unit] (await! st #(and (:shutdown @st) (zero? (:live @st 0))) (time-unit-ms unit timeout)))
  (close [_] (vswap! st assoc :shutdown true) (await-u! st #(zero? (:live @st 0)) nil) nil)
  (setRemoveOnCancelPolicy [_ _] nil)
  (setExecuteExistingDelayedTasksAfterShutdownPolicy [_ _] nil)
  (setContinueExistingPeriodicTasksAfterShutdownPolicy [_ _] nil)
  (setMaximumPoolSize [_ _] nil)
  (setCorePoolSize [_ _] nil)
  (allowCoreThreadTimeOut [_ _] nil)
  (getActiveCount [_] (:live @st 0))]))

(defexecutor ExecutorService "java.util.concurrent.ThreadPoolExecutor")
(defexecutor ScheduledThreadPoolExecutor "java.util.concurrent.ScheduledThreadPoolExecutor")

(defn- executor [& _] (new* ExecutorService (volatile! {:live 0})))
(defn- bounded-executor [n & _] (new* ExecutorService (volatile! {:live 0 :max (max 1 (long n))})))

(defhost Executors "java.util.concurrent.Executors" []
  {:statics {"newCachedThreadPool" executor
             "newFixedThreadPool" bounded-executor
             "newSingleThreadExecutor" (fn [& _] (bounded-executor 1))
             "newWorkStealingPool" executor
             "newVirtualThreadPerTaskExecutor" executor
             "newThreadPerTaskExecutor" executor
             "newScheduledThreadPool" executor
             "newSingleThreadScheduledExecutor" executor
             "callable" (fn ([t] t) ([t v] (fn [] (run-task t) v)))}})

(declare CompletableFuture)

(defn- completed [v] (new* CompletableFuture (volatile! {:value v})))

(defn- cf-then
  "A stage after st: g of st's final state, now when st is done (as Java's
  non-async stages run in the caller), else in a fiber once it is."
  [st g]
  (let [step (fn [] (let [r @st] (g (:value r) (or (:error r) (when (:cancelled r) (java.util.concurrent.CancellationException.))))))]
    (if (task-done? st)
      (new* CompletableFuture (volatile! (try {:value (step)} (catch Throwable e {:error e}))))
      (async-task CompletableFuture (fn [] (await-u! st #(task-done? st) nil) (step))))))

(defn- rethrow-or [f] (fn [v e] (if e (throw e) (f v))))

(defn- cf-of [fs] (if (and (= 1 (count fs)) (not (instance? Future (first fs)))) (seq (first fs)) fs))

(defhost CompletableFuture "java.util.concurrent.CompletableFuture" [st]
  {:ifaces [Future]
   :new (fn [] (new* CompletableFuture (volatile! {:task ::pending})))
   :statics {"supplyAsync" (fn ([f] (async-task CompletableFuture f)) ([f _ex] (async-task CompletableFuture f)))
             "runAsync" (fn ([f] (async-task CompletableFuture (fn [] (run-task f) nil))) ([f _ex] (async-task CompletableFuture (fn [] (run-task f) nil))))
             "completedFuture" completed
             "allOf" (fn [& fs] (let [fs (cf-of fs)] (async-task CompletableFuture (fn [] (run! #(.join %) fs) nil))))
             "anyOf" (fn [& fs] (let [fs (cf-of fs)]
                                  (async-task CompletableFuture
                                              (fn [] (loop [] (if-let [f (first (filter #(.isDone %) fs))] (.join f) (do (Thread/sleep 1) (recur))))))))}}
  (get [_] (await-get st))
  (get [_ timeout unit] (await-get st timeout unit))
  (join [_] (await-u! st #(task-done? st) nil) (let [{:keys [value error]} @st] (if error (throw (java.util.concurrent.CompletionException. error)) value)))
  (getNow [_ dflt] (if (task-done? st) (future-get st) dflt))
  (deref [_] (await-get st))
  (isDone [_] (task-done? st))
  (isCancelled [_] (boolean (:cancelled @st)))
  (cancel [_ _interrupt] (cancel! st))
  (isCompletedExceptionally [_] (boolean (or (:error @st) (:cancelled @st))))
  (complete [_ v] (if (task-done? st) false (do (vreset! st {:value v}) (wake! st) true)))
  (completeExceptionally [_ e] (if (task-done? st) false (do (vreset! st {:error e}) (wake! st) true)))
  (thenApply [_ f] (cf-then st (rethrow-or #(call-fn f %))))
  (thenApplyAsync [_ f] (cf-then st (rethrow-or #(call-fn f %))))
  (thenAccept [_ f] (cf-then st (rethrow-or #(do (call-fn f %) nil))))
  (thenRun [_ f] (cf-then st (rethrow-or (fn [_] (run-task f) nil))))
  (thenCompose [_ f] (cf-then st (rethrow-or #(.join (call-fn f %)))))
  (exceptionally [_ f] (cf-then st (fn [v e] (if e (call-fn f e) v))))
  (handle [_ f] (cf-then st (fn [v e] (call-fn f v e))))
  (whenComplete [_ f] (cf-then st (fn [v e] (call-fn f v e) (if e (throw e) v)))))

;; ---------------------------------------------------------------- synchronizers

(defn- time-unit-ms [unit n]
  (case (str unit)
    "NANOSECONDS" (quot n 1000000)
    "MICROSECONDS" (quot n 1000)
    "MILLISECONDS" n
    "SECONDS" (* n 1000)
    "MINUTES" (* n 60000)
    "HOURS" (* n 3600000)
    "DAYS" (* n 86400000)))

(def ^:private unit-ns
  {"NANOSECONDS" 1 "MICROSECONDS" 1000 "MILLISECONDS" 1000000 "SECONDS" 1000000000
   "MINUTES" 60000000000 "HOURS" 3600000000000 "DAYS" 86400000000000})

(defn- unit-to [target] (fn [this n] (quot (* n (unit-ns (str this))) (unit-ns target))))

(defenum TimeUnit "java.util.concurrent.TimeUnit"
  ["NANOSECONDS" "MICROSECONDS" "MILLISECONDS" "SECONDS" "MINUTES" "HOURS" "DAYS"]
  {:toNanos (unit-to "NANOSECONDS") :toMicros (unit-to "MICROSECONDS") :toMillis (unit-to "MILLISECONDS")
   :toSeconds (unit-to "SECONDS") :toMinutes (unit-to "MINUTES") :toHours (unit-to "HOURS") :toDays (unit-to "DAYS")
   :convert (fn [this n unit] (quot (* n (unit-ns (str unit))) (unit-ns (str this))))
   :sleep (fn [this n] (Thread/sleep (long (time-unit-ms this n))))})

(defhost CountDownLatch "java.util.concurrent.CountDownLatch" [n]
  {:new (fn [c] (new* CountDownLatch (volatile! c)))}
  (countDown [_] (when (pos? @n) (when (zero? (vswap! n dec)) (wake! n))) nil)
  (getCount [_] @n)
  (await [_] (await! n #(zero? @n) nil) nil)
  (await [_ timeout unit] (await! n #(zero? @n) (time-unit-ms unit timeout)))
  (toString [_] (str "java.util.concurrent.CountDownLatch[Count = " @n "]")))

(defn- take-permits! [n k] (when (>= @n k) (vswap! n - k) true))

(defhost Semaphore "java.util.concurrent.Semaphore" [n]
  {:new (fn ([c] (new* Semaphore (volatile! c))) ([c _fair] (new* Semaphore (volatile! c))))}
  (acquire [_] (await! n #(take-permits! n 1) nil) nil)
  (acquire [_ k] (await! n #(take-permits! n k) nil) nil)
  (tryAcquire [_] (boolean (take-permits! n 1)))
  (tryAcquire [_ a b] (if (integer? b) (boolean (take-permits! n a)) (await! n #(take-permits! n 1) (time-unit-ms b a))))
  (tryAcquire [_ k timeout unit] (await! n #(take-permits! n k) (time-unit-ms unit timeout)))
  (release [_] (vswap! n inc) (wake! n) nil)
  (release [_ k] (vswap! n + k) (wake! n) nil)
  (availablePermits [_] @n)
  (drainPermits [_] (let [k @n] (vreset! n 0) k)))

(declare Condition)

;; {:owner fiber :holds n}; free when :owner is nil.
(defn- lock-take! [st]
  (let [me (snabb.impl/fiber-current*) {:keys [owner]} @st]
    (when (or (nil? owner) (= owner me))
      (vswap! st #(assoc % :owner me :holds (inc (:holds % 0))))
      true)))

(defn- lock-release! [st]
  (when-not (= (:owner @st) (snabb.impl/fiber-current*))
    (throw (IllegalMonitorStateException.)))
  (vswap! st update :holds dec)
  (when (zero? (:holds @st)) (vswap! st assoc :owner nil) (wake! st)))

(defhost ReentrantLock "java.util.concurrent.locks.ReentrantLock" [st]
  {:new (fn ([] (new* ReentrantLock (volatile! {:holds 0}))) ([_fair] (new* ReentrantLock (volatile! {:holds 0}))))}
  (lock [_] (await-u! st #(lock-take! st) nil) nil)
  (lockInterruptibly [_] (await! st #(lock-take! st) nil) nil)
  (tryLock [_] (boolean (lock-take! st)))
  (tryLock [_ timeout unit] (await! st #(lock-take! st) (time-unit-ms unit timeout)))
  (unlock [_] (lock-release! st) nil)
  (isLocked [_] (some? (:owner @st)))
  (isHeldByCurrentThread [_] (= (:owner @st) (snabb.impl/fiber-current*)))
  (getHoldCount [_] (if (= (:owner @st) (snabb.impl/fiber-current*)) (:holds @st) 0))
  (newCondition [_] (new* Condition st (volatile! 0))))

;; await gives up the lock, parks until a signal comes after it began (or
;; spuriously, as Java allows), then takes the lock back, an interrupt too.
(defn- cond-await! [lock gen ms interruptible]
  (let [holds (:holds @lock) g @gen]
    (vswap! lock assoc :holds 1)
    (lock-release! lock)
    (try
      (await-wait gen #(not= g @gen) ms interruptible)
      (finally
        (await-u! lock #(lock-take! lock) nil)
        (vswap! lock assoc :holds holds)))))

(defhost Condition "java.util.concurrent.locks.AbstractQueuedSynchronizer$ConditionObject" [lock gen]
  {}
  (await [_] (cond-await! lock gen nil true) nil)
  (await [_ t unit] (cond-await! lock gen (time-unit-ms unit t) true))
  (awaitNanos [_ ns] (let [t0 (System/nanoTime)] (cond-await! lock gen (quot ns 1000000) true) (- ns (- (System/nanoTime) t0))))
  (awaitUninterruptibly [_] (cond-await! lock gen nil false) nil)
  (signal [_] (vswap! gen inc) (wake! gen) nil)
  (signalAll [_] (vswap! gen inc) (wake! gen) nil))

;; park consumes the permit unpark gave, as Java's does.
(def ^:private permits (volatile! #{}))

(defn- park! [ms]
  (let [t (Thread/currentThread)]
    (await-u! t #(when (contains? @permits t) (vswap! permits disj t) true) (when (pos? ms) ms))
    nil))

(defhost LockSupport "java.util.concurrent.locks.LockSupport" []
  {:statics {"park" (fn [& _] (park! 0))
             "parkNanos" (fn [& args] (park! (max 1 (long (quot (last args) 1000000)))))
             "parkUntil" (fn [& args] (park! (max 1 (- (long (last args)) (System/currentTimeMillis)))))
             "unpark" (fn [t] (when t (vswap! permits conj t) (wake! t)) nil)}})

;; One value per fiber.
(defhost ThreadLocal "java.lang.ThreadLocal" [vs init]
  {:new (fn [] (new* ThreadLocal (volatile! {}) nil))
   :statics {"withInitial" (fn [f] (new* ThreadLocal (volatile! {}) f))}}
  (get [_] (let [me (snabb.impl/fiber-current*)]
             (when-not (contains? @vs me) (vswap! vs assoc me (when init (run-task init))))
             (get @vs me)))
  (set [_ x] (vswap! vs assoc (snabb.impl/fiber-current*) x) nil)
  (remove [_] (vswap! vs dissoc (snabb.impl/fiber-current*)) nil))

(defhost ThreadLocalRandom "java.util.concurrent.ThreadLocalRandom" []
  {:statics {"current" (fn [] (new* ThreadLocalRandom))}}
  (nextInt [_] (- (rand-int Integer/MAX_VALUE) (rand-int Integer/MAX_VALUE)))
  (nextInt [_ n] (rand-int n))
  (nextInt [_ lo hi] (+ lo (rand-int (- hi lo))))
  (nextLong [_] (long (- (rand Long/MAX_VALUE) (rand Long/MAX_VALUE))))
  (nextLong [_ n] (long (rand n)))
  (nextLong [_ lo hi] (+ lo (long (rand (- hi lo)))))
  (nextDouble [_] (rand))
  (nextDouble [_ n] (rand n))
  (nextDouble [_ lo hi] (+ lo (rand (- hi lo))))
  (nextBoolean [_] (< (rand) 0.5)))

;; java.util.Random as Java's: the 48-bit linear congruential generator, so a
;; seeded Random gives the same sequence as on the JVM (tests that seed one
;; expect Java's numbers).
(def ^:private rnd-mult 0x5DEECE66D)
(def ^:private rnd-mask (dec (bit-shift-left 1 48)))

(defn- rnd-scramble [s] (bit-and (bit-xor (long s) rnd-mult) rnd-mask))

(defn- rnd-next
  "Java's Random.next(bits): an int of bits random bits."
  [seed bits]
  (let [s (vswap! seed (fn [s] (bit-and (unchecked-add (unchecked-multiply s rnd-mult) 0xB) rnd-mask)))]
    (unchecked-int (unsigned-bit-shift-right s (- 48 bits)))))

(defn- rnd-next-int [seed bound]
  (when-not (pos? bound) (throw (IllegalArgumentException. "bound must be positive")))
  (let [m (dec bound)]
    (if (zero? (bit-and bound m))
      (unchecked-int (bit-shift-right (* bound (long (rnd-next seed 31))) 31))
      (loop [u (rnd-next seed 31)]
        (let [r (rem u bound)]
          (if (> (+ (- u r) m) Integer/MAX_VALUE)
            (recur (rnd-next seed 31))
            r))))))

(defn- rnd-next-long [seed]
  (unchecked-add (bit-shift-left (long (rnd-next seed 32)) 32) (long (rnd-next seed 32))))

(defhost JRandom "java.util.Random" [seed gauss]
  {:new (fn ([] (new* JRandom (volatile! (rnd-scramble (unchecked-add (System/nanoTime) 8682522807148012))) (volatile! nil)))
          ([s] (new* JRandom (volatile! (rnd-scramble s)) (volatile! nil))))}
  (setSeed [_ s] (vreset! seed (rnd-scramble s)) (vreset! gauss nil) nil)
  (nextInt [_] (rnd-next seed 32))
  (nextInt [_ bound] (rnd-next-int seed bound))
  (nextInt [_ lo hi]
    (when-not (< lo hi) (throw (IllegalArgumentException. "bound must be greater than origin")))
    (+ lo (rnd-next-int seed (- hi lo))))
  (nextLong [_] (rnd-next-long seed))
  (nextBoolean [_] (not (zero? (rnd-next seed 1))))
  (nextFloat [_] (float (/ (rnd-next seed 24) (double (bit-shift-left 1 24)))))
  (nextDouble [_]
    (* (+ (bit-shift-left (long (rnd-next seed 26)) 27) (long (rnd-next seed 27)))
       (/ 1.0 (double (bit-shift-left 1 53)))))
  (nextGaussian [this]
    (if-let [g @gauss]
      (do (vreset! gauss nil) g)
      (loop []
        (let [v1 (- (* 2 (.nextDouble this)) 1)
              v2 (- (* 2 (.nextDouble this)) 1)
              s (+ (* v1 v1) (* v2 v2))]
          (if (or (>= s 1) (zero? s))
            (recur)
            (let [mul (Math/sqrt (/ (* -2 (Math/log s)) s))]
              (vreset! gauss (* v2 mul))
              (* v1 mul)))))))
  (nextBytes [_ bs]
    (loop [i 0]
      (when (< i (alength bs))
        (let [n (min (- (alength bs) i) 4)]
          (loop [k 0 r (rnd-next seed 32)]
            (when (< k n)
              (aset-byte bs (+ i k) (unchecked-byte r))
              (recur (inc k) (bit-shift-right r 8))))
          (recur (+ i 4)))))
    nil))

;; java.math.BigInteger past snabb's BigInt (127 bits), as BigInteger(signum,
;; byte[]) makes them from a digest: a magnitude of bytes, big-endian, and a
;; sign. Printing and toString(radix), format's %x %d %s, testBit, bitLength,
;; signum, toByteArray, equals; no arithmetic (no use needs it).
(defn- mag-trim [mag] (vec (drop-while zero? mag)))

(defn- mag-divmod
  "mag (bytes 0..255, big-endian) divided by d: [quotient remainder]."
  [mag d]
  (loop [i 0 r 0 q (transient [])]
    (if (< i (count mag))
      (let [cur (+ (* r 256) (mag i))]
        (recur (inc i) (rem cur d) (conj! q (quot cur d))))
      [(mag-trim (persistent! q)) r])))

(defn- mag-string [mag radix]
  (if (empty? mag)
    "0"
    (loop [m mag ds ()]
      (if (empty? m)
        (apply str ds)
        (let [[q r] (mag-divmod m radix)]
          (recur q (cons (nth "0123456789abcdefghijklmnopqrstuvwxyz" r) ds)))))))

;; Its own class name: the built-in java.math.BigInteger is snabb's BigInt.
(defhost WideBigInteger "java.math.BigInteger$Wide" [sign mag]
  {:pr (fn [this w] (.write w (.toString this)))}
  (toString [this] (.toString this 10))
  (toString [_ radix] (str (when (neg? sign) "-") (mag-string mag radix)))
  (signum [_] sign)
  (bitLength [_]
    ;; of the magnitude; a negative's is one less at a power of two, which
    ;; a digest never is.
    (if (empty? mag) 0 (+ (* 8 (dec (count mag))) (loop [b (mag 0) n 0] (if (zero? b) n (recur (bit-shift-right b 1) (inc n)))))))
  (testBit [_ n]
    (let [i (- (count mag) 1 (quot n 8))]
      (and (>= i 0) (bit-test (mag i) (rem n 8)))))
  (toByteArray [_] (byte-array (map unchecked-byte (if (and (seq mag) (>= (mag 0) 128)) (cons 0 mag) mag))))
  (hashCode [_] (hash [sign mag]))
  (equals [_ o] (and (instance? WideBigInteger o) (= sign (.signum o)) (= mag (snabb.impl/field* o 1)))))

(defn big-integer-of-bytes
  "new BigInteger(signum, magnitude): a BigInt while it fits, else wide."
  [signum bs]
  (when-not (#{-1 0 1} signum) (throw (NumberFormatException. "Invalid signum value")))
  (let [mag (mag-trim (mapv #(bit-and % 0xff) bs))]
    (when (and (zero? signum) (seq mag)) (throw (NumberFormatException. "signum-magnitude mismatch")))
    (if (<= (count mag) 15)
      (let [v (reduce (fn [v b] (+' (*' v 256) b)) 0 mag)]
        (biginteger (if (neg? signum) (-' v) v)))
      (new* WideBigInteger signum mag))))

;; ---------------------------------------------------------------- atomics

(defmacro ^:private defatomic [vname cname wrap]
  `(defhost ~vname ~cname [~'v]
     {:new (fn ([] (new* ~vname (volatile! ~(if wrap 0 nil)))) ([x#] (new* ~vname (volatile! x#))))
      :as (fn [this#] (deref (state this#)))}
     (~'get [~'_] @~'v)
     (~'getPlain [~'_] @~'v)
     (~'getAcquire [~'_] @~'v)
     (~'deref [~'_] @~'v)
     (~'set [~'_ ~'x] (vreset! ~'v ~'x) nil)
     (~'lazySet [~'_ ~'x] (vreset! ~'v ~'x) nil)
     (~'setPlain [~'_ ~'x] (vreset! ~'v ~'x) nil)
     (~'getAndSet [~'_ ~'x] (let [o# @~'v] (vreset! ~'v ~'x) o#))
     (~'compareAndSet [~'_ ~'e ~'x] (if ~(if wrap `(== @~'v ~'e) `(identical? @~'v ~'e)) (do (vreset! ~'v ~'x) true) false))
     (~'weakCompareAndSet [~'_ ~'e ~'x] (if ~(if wrap `(== @~'v ~'e) `(identical? @~'v ~'e)) (do (vreset! ~'v ~'x) true) false))
     (~'updateAndGet [~'_ ~'f] (vswap! ~'v #(~@(if wrap [wrap] []) (call-fn ~'f %))))
     (~'getAndUpdate [~'_ ~'f] (let [o# @~'v] (vswap! ~'v #(~@(if wrap [wrap] []) (call-fn ~'f %))) o#))
     (~'accumulateAndGet [~'_ ~'x ~'f] (vswap! ~'v #(~@(if wrap [wrap] []) (call-fn ~'f % ~'x))))
     (~'getAndAccumulate [~'_ ~'x ~'f] (let [o# @~'v] (vswap! ~'v #(~@(if wrap [wrap] []) (call-fn ~'f % ~'x))) o#))
     ~@(when wrap
         [`(~'incrementAndGet [~'_] (vswap! ~'v #(~wrap (inc %))))
          `(~'decrementAndGet [~'_] (vswap! ~'v #(~wrap (dec %))))
          `(~'getAndIncrement [~'_] (let [o# @~'v] (vswap! ~'v #(~wrap (inc %))) o#))
          `(~'getAndDecrement [~'_] (let [o# @~'v] (vswap! ~'v #(~wrap (dec %))) o#))
          `(~'addAndGet [~'_ ~'d] (vswap! ~'v #(~wrap (+ % ~'d))))
          `(~'getAndAdd [~'_ ~'d] (let [o# @~'v] (vswap! ~'v #(~wrap (+ % ~'d))) o#))
          `(~'intValue [~'_] (unchecked-int @~'v))
          `(~'longValue [~'_] (long @~'v))
          `(~'doubleValue [~'_] (double @~'v))])
     (~'toString [~'_] (str @~'v))))

(defatomic AtomicInteger "java.util.concurrent.atomic.AtomicInteger" unchecked-int)
(defatomic AtomicLong "java.util.concurrent.atomic.AtomicLong" unchecked-long)
(defatomic AtomicReference "java.util.concurrent.atomic.AtomicReference" nil)

;; ---------------------------------------------------------------- queues

(defn- pop-head! [a] (let [x (first @a)] (vswap! a subvec 1) x))

;; A blocking queue holds at most cap: put waits while it is full, as
;; offer with a timeout does, and a take or poll wakes the waiters.
(defn- queue-cap [n]
  (if (pos? n) (long n) (throw (IllegalArgumentException.))))

(defmacro ^:private defqueue [vname cname]
  (let [ctor `(fn ([] (new* ~vname (volatile! []) Integer/MAX_VALUE))
                ([x#] (if (number? x#)
                        (new* ~vname (volatile! []) (queue-cap x#))
                        (new* ~vname (volatile! (vec x#)) Integer/MAX_VALUE)))
                ([n# _fair#] (new* ~vname (volatile! []) (queue-cap n#)))
                ([n# _fair# xs#] (new* ~vname (volatile! (vec xs#)) (queue-cap n#))))]
    `(deflist ~(with-meta vname {:fields ['cap] :new ctor}) ~cname [java.util.Queue] nil
       (~'put [~'_ ~'x] (await! ~'a #(< (count @~'a) ~'cap) nil) (vswap! ~'a conj ~'x) (wake! ~'a) nil)
       (~'offer [~'_ ~'x] (if (< (count @~'a) ~'cap) (do (vswap! ~'a conj ~'x) (wake! ~'a) true) false))
       (~'offer [~'_ ~'x ~'timeout ~'unit]
        (if (await! ~'a #(< (count @~'a) ~'cap) (time-unit-ms ~'unit ~'timeout))
          (do (vswap! ~'a conj ~'x) (wake! ~'a) true)
          false))
       (~'take [~'_] (await! ~'a #(seq @~'a) nil) (let [x# (pop-head! ~'a)] (wake! ~'a) x#))
       (~'poll [~'_] (when (seq @~'a) (let [x# (pop-head! ~'a)] (wake! ~'a) x#)))
       (~'poll [~'_ ~'timeout ~'unit]
        (when (await! ~'a #(seq @~'a) (time-unit-ms ~'unit ~'timeout)) (let [x# (pop-head! ~'a)] (wake! ~'a) x#)))
       (~'peek [~'_] (first @~'a))
       (~'element [~'_] (if (seq @~'a) (first @~'a) (throw (java.util.NoSuchElementException.))))
       (~'remainingCapacity [~'_] (- ~'cap (count @~'a)))
       (~'drainTo [~'_ ~'c] (let [xs# @~'a] (vreset! ~'a []) (wake! ~'a) (doseq [x# xs#] (.add ~'c x#)) (count xs#)))
       (~'drainTo [~'_ ~'c ~'n] (let [xs# (take ~'n @~'a)] (vswap! ~'a #(vec (drop ~'n %))) (wake! ~'a) (doseq [x# xs#] (.add ~'c x#)) (count xs#))))))

(def ^:private Queue (snabb.impl/host-class* "java.util.Queue" nil [java.util.Collection] [] {}))

(defqueue LinkedBlockingQueue "java.util.concurrent.LinkedBlockingQueue")
(defqueue ArrayBlockingQueue "java.util.concurrent.ArrayBlockingQueue")
(defqueue SynchronousQueue "java.util.concurrent.SynchronousQueue")

;; ---------------------------------------------------------------- Collections
;; The empty, singleton and unmodifiable ones are Clojure's persistent
;; values, which refuse a change as Java's do; the synchronized ones are the
;; collection itself, with one thread running at a time.

(defn- cmp-of [c] (if c #(call-fn c %1 %2) compare))

(defn- refill! [l xs] (.clear l) (doseq [x xs] (.add l x)) nil)

(def ^:private Collections (snabb.impl/host-class* "java.util.Collections" nil [] [] {}))

(snabb.impl/host-statics!*
 Collections
 {"emptyList" (fn [] [])
  "emptyMap" (fn [] {})
  "emptySet" (fn [] #{})
  "singletonList" (fn [x] [x])
  "singleton" (fn [x] #{x})
  "singletonMap" (fn [k v] {k v})
  "unmodifiableList" (fn [l] (vec l))
  "unmodifiableCollection" (fn [c] (vec c))
  "unmodifiableSet" (fn [s] (set s))
  "unmodifiableMap" (fn [m] (into {} m))
  "synchronizedMap" identity
  "synchronizedList" identity
  "synchronizedSet" identity
  "synchronizedCollection" identity
  "sort" (fn ([l] (refill! l (sort (vec l)))) ([l c] (refill! l (sort (cmp-of c) (vec l)))))
  "reverse" (fn [l] (refill! l (reverse (vec l))))
  "shuffle" (fn ([l] (refill! l (shuffle (vec l))))
               ;; With a Random, Java's swaps, so a seed gives Java's order.
               ([l rnd] (refill! l (reduce (fn [v i] (let [j (.nextInt rnd i) x (v (dec i))]
                                                         (assoc v (dec i) (v j) j x)))
                                           (vec l) (range (count l) 1 -1)))))
  "max" (fn ([c] (reduce #(if (neg? (compare %1 %2)) %2 %1) c)) ([c cmp] (let [f (cmp-of cmp)] (reduce #(if (neg? (f %1 %2)) %2 %1) c))))
  "min" (fn ([c] (reduce #(if (pos? (compare %1 %2)) %2 %1) c)) ([c cmp] (let [f (cmp-of cmp)] (reduce #(if (pos? (f %1 %2)) %2 %1) c))))
  "frequency" (fn [c x] (count (filter #(= x %) c)))
  "nCopies" (fn [n x] (vec (repeat n x)))
  "addAll" (fn [c & xs] (let [xs (if (and (= 1 (count xs)) (some-> (first xs) class .isArray)) (seq (first xs)) xs)]
                          (boolean (reduce (fn [ch x] (or (.add c x) ch)) false xs))))
  "reverseOrder" (fn ([] (fn [a b] (compare b a))) ([c] (let [f (cmp-of c)] (fn [a b] (f b a)))))})

;; ------------------------------------------------- clojure.lang statics
;; Static methods of Clojure's runtime classes and java.lang.reflect that
;; scripts call. Numbers' are the core fns they back; RT/iter and the like
;; stay natives (interop.zig).

(defn- dup-check [xs kf]
  (reduce (fn [seen x] (let [k (kf x)] (if (contains? seen k) (throw (IllegalArgumentException. (str "Duplicate key: " (pr-str k)))) (conj seen k)))) #{} xs))

(defn- create-map-with-check [ctor]
  (fn [arr] (let [kvs (vec arr)] (dup-check (take-nth 2 kvs) identity) (apply ctor kvs))))

(defn- map-equals [m o]
  (boolean (and (instance? java.util.Map o) (= (count m) (count o))
                (every? (fn [e] (let [k (key e)] (and (contains? o k) (= (val e) (get o k))))) m))))

(defn- statics-class [nm statics]
  (let [c (or (resolve (symbol nm)) (snabb.impl/host-class* nm nil [] [] {}))]
    (snabb.impl/host-statics!* c statics)))

(statics-class "clojure.lang.Numbers"
               {"add" + "minus" - "multiply" * "inc" inc "dec" dec "remainder" rem
                "unchecked_add" unchecked-add "unchecked_minus" unchecked-subtract "unchecked_multiply" unchecked-multiply
                "unchecked_inc" unchecked-inc "unchecked_dec" unchecked-dec
                "equiv" == "lt" < "lte" <= "gt" > "gte" >= "isZero" zero? "isPos" pos? "isNeg" neg?})
(statics-class "clojure.lang.RT"
               {"aset" aset "get" get "seq" seq "booleanCast" boolean "byteCast" byte "shortCast" short
                "intCast" int "longCast" long "floatCast" float "doubleCast" double
                "baseLoader" (fn [] (.getContextClassLoader (Thread/currentThread)))})
(statics-class "clojure.lang.Util"
               {"equiv" = "identical" identical? "sneakyThrow" (fn [t] (throw t))
                "equals" (fn [a b] (if (nil? a) (nil? b) (.equals a b)))})
(statics-class "clojure.lang.PersistentHashMap" {"createWithCheck" (create-map-with-check hash-map)})
(statics-class "clojure.lang.PersistentArrayMap" {"createWithCheck" (create-map-with-check array-map)})
(statics-class "clojure.lang.PersistentHashSet" {"createWithCheck" (fn [arr] (let [xs (vec arr)] (dup-check xs identity) (set xs)))})
(statics-class "clojure.lang.APersistentMap" {"mapHasheq" hash "mapHash" (fn [m] (.hashCode m)) "mapEquals" map-equals})
(statics-class "java.lang.reflect.Modifier"
               {"PUBLIC" 1 "PRIVATE" 2 "PROTECTED" 4 "STATIC" 8 "FINAL" 16 "ABSTRACT" 1024
                "isPublic" #(not (zero? (bit-and % 1))) "isPrivate" #(not (zero? (bit-and % 2)))
                "isProtected" #(not (zero? (bit-and % 4))) "isStatic" #(not (zero? (bit-and % 8)))
                "isFinal" #(not (zero? (bit-and % 16))) "isAbstract" #(not (zero? (bit-and % 1024)))})
(def ^:private array-classes
  {"[I" (class (int-array 0)) "[J" (class (long-array 0)) "[F" (class (float-array 0)) "[D" (class (double-array 0))
   "[S" (class (short-array 0)) "[Z" (class (boolean-array 0)) "[B" (class (byte-array 0)) "[C" (class (char-array 0))
   "[Ljava.lang.Object;" (class (object-array 0))})
(statics-class "java.lang.Class"
               {"forName" (fn [n & _]
                            (or (array-classes n)
                                (let [r (try (resolve (symbol n)) (catch Exception _ nil))] (when (class? r) r))
                                (throw (ClassNotFoundException. n))))})
(statics-class "java.lang.reflect.Array" {"getLength" alength "get" aget "set" aset})

;; ---------------------------------------------------------------- Locale

(def ^:private language-names {"en" "English" "sv" "Swedish" "de" "German" "fr" "French" "es" "Spanish"})
(def ^:private country-names {"US" "United States" "GB" "United Kingdom" "SE" "Sweden" "DE" "Germany" "FR" "France"})

(defhost Locale "java.util.Locale" [lang country]
  {:new (fn ([l] (new* Locale (clojure.string/lower-case l) ""))
          ([l c] (new* Locale (clojure.string/lower-case l) (clojure.string/upper-case c))))}
  (getLanguage [_] lang)
  (getCountry [_] country)
  (toString [_] (if (seq country) (str lang "_" country) lang))
  (toLanguageTag [_] (cond (and (empty? lang) (empty? country)) "und" (seq country) (str lang "-" country) :else lang))
  (getDisplayLanguage [_] (get language-names lang lang))
  (getDisplayCountry [_] (get country-names country country))
  (getDisplayName [this] (let [l (.getDisplayLanguage this) c (.getDisplayCountry this)] (if (seq c) (str l " (" c ")") l)))
  (equals [_ o] (and (instance? Locale o) (= lang (.getLanguage o)) (= country (.getCountry o))))
  (hashCode [_] (hash [lang country])))

(defn- locale-of-tag [t]
  (let [[l c] (clojure.string/split (str t) #"[-_]")]
    (if (= l "und") (new* Locale "" "") (Locale. (or l "") (or c "")))))

(snabb.impl/host-statics!*
 Locale
 {"ENGLISH" (new* Locale "en" "")
  "US" (new* Locale "en" "US")
  "UK" (new* Locale "en" "GB")
  "ROOT" (new* Locale "" "")
  "GERMAN" (new* Locale "de" "")
  "FRENCH" (new* Locale "fr" "")
  "getDefault" (fn ([] (let [lang (some-> (or (System/getenv "LC_ALL") (System/getenv "LANG")) (clojure.string/split #"\\.") first)]
                         (if (and lang (re-matches #"[a-z]{2,3}_[A-Z]{2}" lang)) (locale-of-tag lang) (new* Locale "en" "US"))))
                   ([_category] (.getDefault Locale)))
  "forLanguageTag" locale-of-tag
  "of" (fn ([l] (Locale. l)) ([l c] (Locale. l c)))})

;; ---------------------------------------------------------------- charsets
;; The three charsets the String constructor and getBytes know (lib_str.zig).

(def ^:private charset-names
  {"UTF-8" "UTF-8" "UTF8" "UTF-8"
   "ISO-8859-1" "ISO-8859-1" "ISO8859_1" "ISO-8859-1" "ISO8859-1" "ISO-8859-1" "ISO_8859_1" "ISO-8859-1"
   "LATIN1" "ISO-8859-1" "L1" "ISO-8859-1" "ISO-LATIN-1" "ISO-8859-1"
   "US-ASCII" "US-ASCII" "ASCII" "US-ASCII" "US_ASCII" "US-ASCII"
   "UTF-16" "UTF-16" "UTF16" "UTF-16" "UTF-16BE" "UTF-16BE" "UTF-16LE" "UTF-16LE"})

;; A CharsetDecoder decodes a ByteBuffer whole, as decode(ByteBuffer) does:
;; with the default REPORT action, bytes the charset cannot decode throw
;; MalformedInputException (a CharacterCodingException); with REPLACE they
;; become U+FFFD. The result is the text's CharBuffer.
(defhost CodingErrorAction "java.nio.charset.CodingErrorAction" [nm]
  {}
  (toString [_] nm))

(snabb.impl/host-statics!*
 CodingErrorAction
 {"REPORT" (new* CodingErrorAction "REPORT")
  "REPLACE" (new* CodingErrorAction "REPLACE")
  "IGNORE" (new* CodingErrorAction "IGNORE")})

(defhost DecodedChars "java.nio.HeapCharBuffer" [^String s]
  {:ifaces [CharSequence]}
  (toString [_] s)
  (length [_] (count s))
  (remaining [_] (count s))
  (charAt [_ i] (.charAt s i))
  (subSequence [_ a b] (subs s a b)))

(defn- decodable? [cs ^bytes bs ^String s]
  (case cs
    "UTF-8" (= (vec bs) (vec (.getBytes s "UTF-8")))
    "US-ASCII" (every? #(>= % 0) bs)
    true))

(defhost CharsetDecoder "sun.nio.cs.UTF_8$Decoder" [cs action]
  {}
  (charset [_] cs)
  (onMalformedInput [this a] (vreset! action (str a)) this)
  (onUnmappableCharacter [this _a] this)
  (malformedInputAction [_] (new* CodingErrorAction @action))
  (decode [_ buf]
    (let [bs (byte-array (.remaining buf))
          _ (.get buf bs)
          s (String. bs (.name cs))]
      (when (and (= "REPORT" @action) (not (decodable? (.name cs) bs s)))
        (throw (java.nio.charset.MalformedInputException. "Input length = 1")))
      (new* DecodedChars (if (= "IGNORE" @action) (clojure.string/replace s "\uFFFD" "") s)))))

(defhost Charset "java.nio.charset.Charset" [nm]
  {:ifaces [Comparable]}
  (newDecoder [this] (new* CharsetDecoder this (volatile! "REPORT")))
  (decode [this buf] (.decode (.onMalformedInput (.newDecoder this) "REPLACE") buf))
  (name [_] nm)
  (displayName [_] nm)
  (toString [_] nm)
  (canEncode [_] true)
  (compareTo [_ o] (compare (clojure.string/lower-case nm) (clojure.string/lower-case (.name o))))
  (equals [_ o] (and (instance? Charset o) (= nm (.name o))))
  (hashCode [_] (hash nm)))

(def ^:private charsets (into {} (map (fn [n] [n (new* Charset n)])) (set (vals charset-names))))

(defn- charset-for [n]
  (if-let [c (get charset-names (clojure.string/upper-case (str n)))]
    (charsets c)
    (throw (java.nio.charset.UnsupportedCharsetException. (str n)))))

(snabb.impl/host-statics!*
 Charset
 {"forName" charset-for
  "defaultCharset" (fn [] (charsets "UTF-8"))
  "isSupported" (fn [n] (contains? charset-names (clojure.string/upper-case (str n))))})

(def StandardCharsets (snabb.impl/host-class* "java.nio.charset.StandardCharsets" nil [] [] {}))

(snabb.impl/host-statics!*
 StandardCharsets
 {"UTF_8" (charsets "UTF-8")
  "ISO_8859_1" (charsets "ISO-8859-1")
  "US_ASCII" (charsets "US-ASCII")})

;; ---------------------------------------------------------------- URL coding
;; application/x-www-form-urlencoded, as java.net.URLEncoder and URLDecoder.

(defn- url-encode
  ([s] (url-encode s "UTF-8"))
  ([s cs]
   (let [sb (StringBuilder.)]
     (doseq [b (.getBytes (str s) cs)]
       (let [c (bit-and b 0xff)]
         (cond (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (#{46 45 42 95} c)) (.append sb (char c))
               (= c 32) (.append sb \+)
               :else (.append sb (str "%" (clojure.string/upper-case (format "%02x" c)))))))
     (str sb))))

(defn- url-decode
  ([s] (url-decode s "UTF-8"))
  ([s cs]
   (let [s (str s) n (count s) sb (StringBuilder.)]
     (loop [i 0]
       (if (>= i n)
         (str sb)
         (let [c (.charAt s i)]
           (cond
             (= c \+) (do (.append sb \space) (recur (inc i)))
             (= c \%)
             (let [[j bs] (loop [j i bs []]
                            (if (and (< j n) (= \% (.charAt s j)))
                              (do (when (> (+ j 3) n)
                                    (throw (IllegalArgumentException. "URLDecoder: Incomplete trailing escape (%) pattern")))
                                  (let [h (subs s (inc j) (+ j 3))
                                        v (when (re-matches #"[0-9a-fA-F]{2}" h) (Integer/parseInt h 16))]
                                    (when-not v
                                      (let [bad (first (filter #(neg? (Character/digit % 16)) h))]
                                        (throw (IllegalArgumentException. (str "URLDecoder: Illegal hex characters in escape (%) pattern - not a hexadecimal digit: \"" bad "\" = " (int bad))))))
                                    (recur (+ j 3) (conj bs v))))
                              [j bs]))]
               (.append sb (String. (byte-array bs) cs))
               (recur j))
             :else (do (.append sb c) (recur (inc i))))))))))

(def URLEncoder (snabb.impl/host-class* "java.net.URLEncoder" nil [] [] {}))
(def URLDecoder (snabb.impl/host-class* "java.net.URLDecoder" nil [] [] {}))
(snabb.impl/host-statics!* URLEncoder {"encode" url-encode})
(snabb.impl/host-statics!* URLDecoder {"decode" url-decode})

;; ---------------------------------------------------------------- Base64

(defhost Base64Encoder "java.util.Base64$Encoder" [url pad]
  {}
  (encodeToString [_ bs] (snabb.impl/base64-encode* bs url pad))
  (encode [_ bs] (.getBytes (snabb.impl/base64-encode* bs url pad) "ISO-8859-1"))
  (withoutPadding [_] (new* Base64Encoder url false)))

(defhost Base64Decoder "java.util.Base64$Decoder" [url mime]
  {}
  (decode [_ x] (snabb.impl/base64-decode* x url mime)))

(def Base64 (snabb.impl/host-class* "java.util.Base64" nil [] [] {}))

(snabb.impl/host-statics!*
 Base64
 {"getEncoder" (fn [] (new* Base64Encoder false true))
  "getUrlEncoder" (fn [] (new* Base64Encoder true true))
  "getMimeEncoder" (fn [] (new* Base64Encoder false true))
  "getDecoder" (fn [] (new* Base64Decoder false false))
  "getUrlDecoder" (fn [] (new* Base64Decoder true false))
  "getMimeDecoder" (fn [] (new* Base64Decoder false true))})

;; ---------------------------------------------------------------- Arrays

(defn- array-kind [a] (subs (.getName (class a)) 1 2))

(defn- array-of [a xs]
  (case (array-kind a)
    "B" (byte-array xs) "I" (int-array xs) "J" (long-array xs) "D" (double-array xs)
    "F" (float-array xs) "C" (char-array xs) "S" (short-array xs) "Z" (boolean-array xs)
    (to-array xs)))

(defn- arrays-copy-range [a from to]
  (let [n (alength a)]
    (when (or (neg? from) (> from n)) (throw (ArrayIndexOutOfBoundsException. (str "Array index out of range: " from))))
    (when (> from to) (throw (IllegalArgumentException. (str from " > " to))))
    (if (#{"B" "I" "J" "D" "F" "C" "S" "Z"} (array-kind a))
      ;; A primitive array: a zeroed one of the new length, and one copy.
      (let [r (array-of a (- to from))]
        (System/arraycopy a from r 0 (- (min to n) from))
        r)
      (array-of a (map (fn [i] (if (< i n) (aget a i) nil)) (range from to))))))

(defn- arrays-fill
  "Arrays.fill: v at from, then copies of what is filled, doubling, so a
  large array takes a few dozen arraycopies, not an aset per element."
  [a from to v]
  (when (> from to) (throw (IllegalArgumentException. (str "fromIndex(" from ") > toIndex(" to ")"))))
  (when (neg? from) (throw (ArrayIndexOutOfBoundsException. (str "Array index out of range: " from))))
  (when (> to (alength a)) (throw (ArrayIndexOutOfBoundsException. (str "Array index out of range: " to))))
  (when (< from to)
    (aset a from v)
    (loop [filled 1]
      (let [len (- to from)]
        (when (< filled len)
          (let [k (min filled (- len filled))]
            (System/arraycopy a from a (+ from filled) k)
            (recur (+ filled k)))))))
  nil)

(def Arrays (snabb.impl/host-class* "java.util.Arrays" nil [] [] {}))

(snabb.impl/host-statics!*
 Arrays
 {"equals" (fn [a b] (or (identical? a b) (and a b (= (alength a) (alength b)) (= (seq a) (seq b)))))
  "copyOf" (fn [a n] (arrays-copy-range a 0 n))
  "copyOfRange" arrays-copy-range
  "fill" (fn ([a v] (arrays-fill a 0 (alength a) v))
             ([a from to v] (arrays-fill a from to v)))
  "asList" (fn [& xs] (let [xs (if (and (= 1 (count xs)) (.isArray (class (first xs)))) (seq (first xs)) xs)]
                         (java.util.ArrayList. (vec xs))))
  "toString" (fn [a] (if (nil? a) "null" (str "[" (clojure.string/join ", " (map #(if (nil? %) "null" (str %)) a)) "]")))
  "hashCode" (fn [a] (if (nil? a) 0 (reduce (fn [h x] (unchecked-int (+ (* 31 h) (hash x)))) 1 a)))
  "sort" (fn ([a] (let [s (sort (seq a))] (dorun (map-indexed (fn [i x] (aset a i x)) s)) nil))
             ([a c] (let [s (sort c (seq a))] (dorun (map-indexed (fn [i x] (aset a i x)) s)) nil)))
  "stream" (fn [a] (seq a))})

;; ---------------------------------------------------------------- HexFormat

(defhost HexFormat "java.util.HexFormat" [upper]
  {}
  (formatHex [_ bs] (apply str (map (fn [b] (let [s (format "%02x" (bit-and b 0xff))] (if upper (clojure.string/upper-case s) s))) bs)))
  (parseHex [_ s]
    (let [s (str s)]
      (when (odd? (count s)) (throw (IllegalArgumentException. (str "string length not even: " (count s)))))
      (byte-array (map (fn [[a b]] (unchecked-byte (Integer/parseInt (str a b) 16))) (partition 2 s)))))
  (withUpperCase [_] (new* HexFormat true))
  (withLowerCase [_] (new* HexFormat false))
  (toHexDigits [_ b] (let [s (format "%02x" (bit-and b 0xff))] (if upper (clojure.string/upper-case s) s))))

(snabb.impl/host-statics!*
 HexFormat
 {"of" (fn [] (new* HexFormat false))
  "fromHexDigits" (fn [s] (Long/parseLong (str s) 16))})

;; ---------------------------------------------------------------- reflection
;; java.lang.reflect as far as scripts look: a class's methods are Object's,
;; and String's constructors are the JDK's, by parameter count only.

(def Executable (snabb.host/interface* "java.lang.reflect.Executable"))
(def Member (snabb.host/interface* "java.lang.reflect.Member"))

(defhost Method "java.lang.reflect.Method" [cls nm n]
  {:ifaces [Executable Member]}
  (getName [_] nm)
  (getParameterCount [_] n)
  (getDeclaringClass [_] cls)
  (toString [_] (str "public " (.getName cls) "." nm "(" n ")")))

(defhost Constructor "java.lang.reflect.Constructor" [cls n]
  {:ifaces [Executable Member]}
  (getName [_] (.getName cls))
  (getParameterCount [_] n)
  (getDeclaringClass [_] cls)
  (toString [_] (str "public " (.getName cls) "(" n ")")))

(def ^:private object-methods [["equals" 1] ["toString" 0] ["hashCode" 0] ["getClass" 0] ["notify" 0] ["notifyAll" 0] ["wait" 0] ["wait" 1] ["wait" 2]])

(def ^:private string-methods [["equals" 1] ["length" 0] ["toString" 0] ["hashCode" 0] ["getChars" 4] ["compareTo" 1] ["indexOf" 1] ["indexOf" 2] ["charAt" 1] ["substring" 1] ["substring" 2] ["isEmpty" 0] ["getBytes" 0] ["trim" 0] ["toUpperCase" 0] ["toLowerCase" 0]])

(defn- class-methods [c]
  (to-array (map (fn [[nm n]] (new* Method c nm n)) (if (= c String) string-methods object-methods))))

(defn- class-constructors [c]
  (to-array (map #(new* Constructor c %) (if (= c String) [1 4 2 2 3 1 1 3 1 1 0 4 2 4 3] [0]))))

;; ---------------------------------------------------------------- built-in classes
;; Methods of snabb's built-in classes that are simplest in Clojure, found
;; by interop after its own (interop.zig, builtinMethod).

(snabb.impl/builtin-methods!*
 {clojure.lang.MultiFn
  {"addMethod" (fn [mf k f] (swap! (multifn-state* mf) assoc-in [:methods k] f) mf)
   "removeMethod" (fn [mf k] (remove-method mf k) mf)
   "getMethod" (fn [mf k] (get-method mf k))
   "getMethodTable" (fn [mf] (methods mf))
   "getPreferTable" (fn [mf] (prefers mf))
   "preferMethod" (fn [mf a b] (prefer-method mf a b) mf)
   "reset" (fn [mf] (remove-all-methods mf) mf)}
  java.lang.Class
  {"getMethods" class-methods
   "getConstructors" class-constructors}
  clojure.lang.Var
  {"sym" (fn [v] (:name (meta v)))
   "ns" (fn [v] (:ns (meta v)))
   "isDynamic" (fn [v] (boolean (:dynamic (meta v))))
   "toSymbol" (fn [v] (symbol (str (ns-name (:ns (meta v)))) (str (:name (meta v)))))}
  clojure.lang.Atom
  {"getWatches" (fn [a] (snabb.impl/ref-watches* a))}
  java.lang.Iterable
  {"iterator" (fn [c] (iterator* c))
   "stream" (fn [c] (stream* c))
   "forEach" (fn [c f] (run! #(call-fn f %) c))}
  java.util.Map
  {"entrySet" (fn [m] (set (seq m)))
   "keySet" (fn [m] (set (keys m)))
   "values" (fn [m] (vec (vals m)))
   "getOrDefault" (fn [m k d] (get m k d))}})

;; clojure.lang.RT/iter (interop.zig resolves RT/x to snabb.impl/rt-x).
(intern 'snabb.impl 'rt-iter (fn [c] (iterator* (if (nil? c) () c))))

;; ---------------------------------------------------------------- Optional

(defhost Optional "java.util.Optional" [v]
  {}
  (isPresent [_] (some? v))
  (isEmpty [_] (nil? v))
  (get [_] (if (some? v) v (throw (java.util.NoSuchElementException. "No value present"))))
  (orElseThrow [_] (if (some? v) v (throw (java.util.NoSuchElementException. "No value present"))))
  (orElse [_ d] (if (some? v) v d))
  (orElseGet [_ f] (if (some? v) v (call-fn f)))
  (ifPresent [_ f] (when (some? v) (call-fn f v)) nil)
  (map [this f] (if (some? v) (new* Optional (call-fn f v)) this))
  (filter [this p] (if (and (some? v) (call-fn p v)) this (new* Optional nil)))
  (toString [_] (if (some? v) (str "Optional[" v "]") "Optional.empty"))
  (equals [_ o] (and (instance? Optional o) (= v (.orElse o nil))))
  (hashCode [_] (hash v)))

(snabb.impl/host-statics!*
 Optional
 {"of" (fn [v] (when (nil? v) (throw (NullPointerException.))) (new* Optional v))
  "ofNullable" (fn [v] (new* Optional v))
  "empty" (fn [] (new* Optional nil))})

;; ---------------------------------------------------------------- streams
;; java.util.stream over a lazy seq: lazy until a terminal operation, like
;; Java's, and run once.

(def Stream (snabb.host/interface* "java.util.stream.Stream"))
(def IntStream (snabb.host/interface* "java.util.stream.IntStream"))
(def BaseStream (snabb.host/interface* "java.util.stream.BaseStream"))

(defhost Collector "java.util.stream.Collectors$CollectorImpl" [f]
  {})

(declare stream-of)

(defhost StreamImpl "java.util.stream.ReferencePipeline$Head" [s]
  {:ifaces [Stream IntStream BaseStream]}
  (filter [_ p] (stream-of (filter #(call-fn p %) s)))
  (map [_ f] (stream-of (map #(call-fn f %) s)))
  (mapToObj [_ f] (stream-of (map #(call-fn f %) s)))
  (mapToInt [_ f] (stream-of (map #(call-fn f %) s)))
  (mapToLong [_ f] (stream-of (map #(call-fn f %) s)))
  (mapToDouble [_ f] (stream-of (map #(double (call-fn f %)) s)))
  (flatMap [_ f] (stream-of (mapcat #(seq (snabb.impl/field* (call-fn f %) 0)) s)))
  (boxed [this] this)
  (parallel [this] this)
  (sequential [this] this)
  (unordered [this] this)
  (onClose [this _] this)
  (close [_] nil)
  (limit [_ n] (stream-of (take n s)))
  (skip [_ n] (stream-of (drop n s)))
  (takeWhile [_ p] (stream-of (take-while #(call-fn p %) s)))
  (dropWhile [_ p] (stream-of (drop-while #(call-fn p %) s)))
  (distinct [_] (stream-of (distinct s)))
  (sorted [_] (stream-of (sort s)))
  (sorted [_ c] (stream-of (sort #(call-fn c %1 %2) s)))
  (peek [_ f] (stream-of (map #(do (call-fn f %) %) s)))
  (iterator [_] (iterator* s))
  (forEach [_ f] (run! #(call-fn f %) s))
  (forEachOrdered [_ f] (run! #(call-fn f %) s))
  (count [_] (count s))
  (sum [_] (reduce + 0 s))
  (average [_] (new* Optional (when (seq s) (/ (double (reduce + 0 s)) (count s)))))
  (min [_] (new* Optional (when (seq s) (reduce #(if (neg? (compare %2 %1)) %2 %1) s))))
  (min [_ c] (new* Optional (when (seq s) (reduce #(if (neg? (call-fn c %2 %1)) %2 %1) s))))
  (max [_] (new* Optional (when (seq s) (reduce #(if (pos? (compare %2 %1)) %2 %1) s))))
  (max [_ c] (new* Optional (when (seq s) (reduce #(if (pos? (call-fn c %2 %1)) %2 %1) s))))
  (findFirst [_] (new* Optional (first s)))
  (findAny [_] (new* Optional (first s)))
  (anyMatch [_ p] (boolean (some #(call-fn p %) s)))
  (allMatch [_ p] (every? #(call-fn p %) s))
  (noneMatch [_ p] (not-any? #(call-fn p %) s))
  (reduce [_ f] (new* Optional (when (seq s) (reduce #(call-fn f %1 %2) s))))
  (reduce [_ init f] (reduce #(call-fn f %1 %2) init s))
  (reduce [_ init f _combine] (reduce #(call-fn f %1 %2) init s))
  (toList [_] (java.util.ArrayList. (vec s)))
  (toArray [_] (to-array s))
  (toArray [_ _gen] (to-array s))
  (collect [_ c] ((snabb.impl/field* c 0) s)))

(defn- stream-of [s] (new* StreamImpl s))

(defn stream* [coll] (stream-of (seq coll)))

(snabb.impl/host-statics!*
 Stream
 {"of" (fn [& xs] (stream-of (if (and (= 1 (count xs)) (some-> (first xs) class .isArray)) (seq (first xs)) xs)))
  "empty" (fn [] (stream-of ()))
  "iterate" (fn ([x f] (stream-of (iterate #(call-fn f %) x)))
                ([x p f] (stream-of (take-while #(call-fn p %) (iterate #(call-fn f %) x)))))
  "generate" (fn [f] (stream-of (repeatedly #(call-fn f))))
  "concat" (fn [a b] (stream-of (concat (snabb.impl/field* a 0) (snabb.impl/field* b 0))))
  "ofNullable" (fn [x] (stream-of (when (some? x) [x])))})

(snabb.impl/host-statics!*
 IntStream
 {"range" (fn [a b] (stream-of (range a b)))
  "rangeClosed" (fn [a b] (stream-of (range a (inc b))))
  "of" (fn [& xs] (stream-of (if (and (= 1 (count xs)) (some-> (first xs) class .isArray)) (seq (first xs)) xs)))
  "empty" (fn [] (stream-of ()))
  "iterate" (fn [x f] (stream-of (iterate #(call-fn f %) x)))
  "generate" (fn [f] (stream-of (repeatedly #(call-fn f))))})

(def Collectors (snabb.impl/host-class* "java.util.stream.Collectors" nil [] [] {}))

(defn- collector [f] (new* Collector f))

(snabb.impl/host-statics!*
 Collectors
 {"toList" (fn [] (collector #(java.util.ArrayList. (vec %))))
  "toUnmodifiableList" (fn [] (collector vec))
  "toSet" (fn [] (collector #(java.util.HashSet. (set %))))
  "toUnmodifiableSet" (fn [] (collector set))
  "joining" (fn ([] (collector #(apply str %)))
                ([sep] (collector #(clojure.string/join (str sep) %)))
                ([sep pre post] (collector #(str pre (clojure.string/join (str sep) %) post))))
  "counting" (fn [] (collector #(long (count %))))
  "toMap" (fn ([kf vf] (collector #(java.util.HashMap. (into {} (map (fn [x] [(call-fn kf x) (call-fn vf x)])) %))))
              ([kf vf merge-f] (collector #(java.util.HashMap. (reduce (fn [m x] (let [k (call-fn kf x) v (call-fn vf x)]
                                                                                      (assoc m k (if (contains? m k) (call-fn merge-f (m k) v) v))))
                                                                       {} %)))))
  "groupingBy" (fn ([kf] (collector #(java.util.HashMap. (update-vals (group-by (fn [x] (call-fn kf x)) %) (fn [v] (java.util.ArrayList. v))))))
                   ([kf down] (collector #(java.util.HashMap. (update-vals (group-by (fn [x] (call-fn kf x)) %) (fn [v] ((snabb.impl/field* down 0) v)))))))
  "mapping" (fn [f down] (collector #((snabb.impl/field* down 0) (map (fn [x] (call-fn f x)) %))))
  "summingInt" (fn [f] (collector #(reduce + 0 (map (fn [x] (call-fn f x)) %))))
  "summingLong" (fn [f] (collector #(reduce + 0 (map (fn [x] (call-fn f x)) %))))})

(intern 'clojure.core 'stream-seq!
        (fn stream-seq! [stream] (snabb.impl/field* stream 0)))

;; ---------------------------------------------------------------- System
;; System/x resolves to snabb.impl/system-x (interop.zig): properties set
;; here shadow the native ones, and System/out, err and in are streams over
;; the root *out*, *err* and *in*.

(let [native-get snabb.impl/system-getProperty
      props (atom {})
      get-prop (fn ([k] (if (contains? @props k) (@props k) (native-get k)))
                 ([k d] (if (contains? @props k) (if (nil? (@props k)) d (@props k)) (native-get k d))))]
  (intern 'snabb.impl 'system-getProperty get-prop)
  (intern 'snabb.impl 'system-setProperty (fn [k v] (let [old (get-prop k)] (swap! props assoc k v) old)))
  (intern 'snabb.impl 'system-clearProperty (fn [k] (let [old (get-prop k)] (swap! props assoc k nil) old))))

;; System/console: a Console when stdin and stdout are terminals, as Java's,
;; else nil. Its reader and writer are *in* and *out*'s.
(defhost Console "java.io.Console" []
  {}
  (readLine [_] (read-line))
  (readLine [_ fmt & args] (print (apply format fmt args)) (flush) (read-line))
  (readPassword [_] (some-> (read-line) char-array))
  (readPassword [_ fmt & args] (print (apply format fmt args)) (flush) (some-> (read-line) char-array))
  (printf [this fmt & args] (print (apply format fmt args)) (flush) this)
  (format [this fmt & args] (print (apply format fmt args)) (flush) this)
  (flush [_] (flush) nil)
  (isTerminal [_] true)
  (writer [_] *out*)
  (reader [_] *in*))

(intern 'snabb.impl 'system-console
        (fn [] (when (and (snabb.impl/isatty* 0) (snabb.impl/isatty* 1)) (new* Console))))

;; bb's System.out is unbuffered: what it prints shows at once, so each
;; write flushes the root *out* it goes through.
(defn- ps-write [w s] (let [o (w)] (.write o s) (.flush o)))

(defhost PrintStream "java.io.PrintStream" [w]
  {}
  (print [_ x] (ps-write w (str (if (nil? x) "null" x))) nil)
  (println [_] (ps-write w "\n") nil)
  (println [_ x] (ps-write w (str (if (nil? x) "null" x) "\n")) nil)
  (printf [this fmt & args] (ps-write w (apply format fmt args)) this)
  (format [this fmt & args] (ps-write w (apply format fmt args)) this)
  (append [this x] (ps-write w (str x)) this)
  (write [_ x] (ps-write w (if (int? x) (str (char x)) (if (string? x) x (String. x)))) nil)
  (write [_ bs off len] (ps-write w (String. bs off len)) nil)
  (flush [_] (.flush (w)) nil)
  (checkError [_] false)
  (close [_] nil))

;; fd 0's bytes, as Java's System.in: not *in*, which decodes them, so a
;; binary or binding'd *in* does not change what it reads.
(defn- stdin-read-all [fd]
  (loop [chunks [] total 0]
    (let [a (byte-array 65536) k (fd-read-into fd a 0 65536)]
      (if (neg? k)
        (concat-bytes chunks total)
        (recur (conj chunks (byte-range a 0 k)) (+ total k))))))

(defhost StdinStream "java.io.FileInputStream$Stdin" [fd]
  {:super InputStream}
  (available [_] (snabb.impl/fd-available* 0))
  (read [_] (let [a (byte-array 1) n (fd-read-into fd a 0 1)] (if (pos? n) (bit-and (aget a 0) 0xff) -1)))
  (read [_ arr] (fd-read-into fd arr 0 (alength arr)))
  (read [_ arr off len] (fd-read-into fd arr off len))
  (readNBytes [_ n] (fd-read-n fd n))
  (readAllBytes [_] (stdin-read-all fd))
  (transferTo [_ out] (let [b (stdin-read-all fd)] (.write out b) (long (alength b))))
  (close [_] nil))

(intern 'snabb.impl 'system-out (new* PrintStream #(.getRawRoot #'*out*)))
(intern 'snabb.impl 'system-err (new* PrintStream #(.getRawRoot #'*err*)))
;; Java's System/in is a BufferedInputStream over fd 0.
(intern 'snabb.impl 'system-in (new* BufferedInputStream (new* StdinStream (volatile! 0))))

;; ---------------------------------------------------------------- security
;; MessageDigest, Mac, SecretKeyFactory (PBKDF2) on lib_crypto.zig. Both
;; MessageDigest and Mac stream directly into std.crypto state stored in a
;; fixed-size byte[] so hashing large inputs uses O(1) memory.

(defn- bytes-of [x] (if (string? x) (.getBytes x) x))

(defn- bytes-range [bs off len] (java.util.Arrays/copyOfRange bs off (+ off len)))

(defhost MessageDigest "java.security.MessageDigest" [alg state]
  {}
  (update [_ x] (snabb.impl/digest-update* state x) nil)
  (update [_ bs off len] (snabb.impl/digest-update* state bs off len) nil)
  (digest [_] (snabb.impl/digest-final* state))
  (digest [this bs] (.update this bs) (.digest this))
  (reset [_] (snabb.impl/digest-reset* state) nil)
  (clone [_] (new* MessageDigest alg (aclone state)))
  (getAlgorithm [_] alg)
  (getDigestLength [_] (snabb.impl/digest-length* alg))
  (toString [_] (str alg " Message Digest from SUN")))

(snabb.impl/host-statics!*
 MessageDigest
 {"getInstance" (fn ([alg] (new* MessageDigest alg (snabb.impl/digest-init* alg)))
                    ([alg _provider] (new* MessageDigest alg (snabb.impl/digest-init* alg))))
  "isEqual" (fn [a b] (java.util.Arrays/equals a b))})

(defhost DigestOutputStream "java.security.DigestOutputStream" [out md]
  {:super OutputStream
   :new (fn [out md] (new* DigestOutputStream out md))}
  (write [_ x] (.update md x) (when out (.write out x)) nil)
  (write [_ bs off len] (.update md bs off len) (when out (.write out bs off len)) nil)
  (getMessageDigest [_] md)
  (flush [_] (when out (.flush out)) nil)
  (close [_] (when out (.close out)) nil))

(defhost NullOutputStream "java.io.OutputStream$1" []
  {:super OutputStream}
  (write [_ _x] nil)
  (write [_ _bs _off _len] nil)
  (flush [_] nil)
  (close [_] nil))

(snabb.impl/host-statics!* OutputStream {"nullOutputStream" (fn [] (new* NullOutputStream))})

(defhost SecretKeySpec "javax.crypto.spec.SecretKeySpec" [k alg]
  {:new (fn ([k alg] (new* SecretKeySpec (bytes-of k) alg))
          ([k off len alg] (new* SecretKeySpec (bytes-range k off len) alg)))}
  (getEncoded [_] (aclone k))
  (getAlgorithm [_] alg)
  (getFormat [_] "RAW"))

(defn- mac-cur [st]
  (or (:cur @st) (throw (IllegalStateException. "MAC not initialized"))))

(defn- mac-reset! [st]
  (when-let [{:keys [init cur]} @st]
    (System/arraycopy init 0 cur 0 (alength init)))
  nil)

(defhost Mac "javax.crypto.Mac" [alg st]
  {}
  ;; st: nil or {:init bytes :cur bytes}
  (init [_ key]
    (let [s (snabb.impl/hmac-init* alg (.getEncoded key))]
      (vreset! st {:init s :cur (aclone s)})
      nil))
  (init [this key _params] (.init this key))
  (update [_ x] (snabb.impl/hmac-update* (mac-cur st) x) nil)
  (update [_ bs off len] (snabb.impl/hmac-update* (mac-cur st) bs off len) nil)
  (doFinal [_]
    (let [r (snabb.impl/hmac-final* (mac-cur st))]
      (mac-reset! st)
      r))
  (doFinal [this bs] (.update this bs) (.doFinal this))
  (reset [_] (mac-reset! st))
  (clone [_]
    (new* Mac alg (volatile! (when-let [{:keys [init cur]} @st]
                               {:init (aclone init) :cur (aclone cur)}))))
  (getAlgorithm [_] alg)
  (getMacLength [_] (snabb.impl/hmac-length* alg)))

(snabb.impl/host-statics!*
 Mac
 {"getInstance" (fn [alg] (snabb.impl/hmac-length* alg) (new* Mac alg (volatile! nil)))})

(defhost PBEKeySpec "javax.crypto.spec.PBEKeySpec" [pw salt iterations bits]
  {:new (fn ([pw] (new* PBEKeySpec pw nil 0 0))
          ([pw salt iterations] (new* PBEKeySpec pw salt iterations 0))
          ([pw salt iterations bits] (new* PBEKeySpec pw salt iterations bits)))}
  (getPassword [_] (aclone pw))
  (getSalt [_] salt)
  (getIterationCount [_] iterations)
  (getKeyLength [_] bits)
  (clearPassword [_] nil))

(defhost SecretKeyFactory "javax.crypto.SecretKeyFactory" [alg]
  {}
  (generateSecret [_ spec]
    (let [hmac (subs alg (count "PBKDF2With"))]
      (new* SecretKeySpec (snabb.impl/pbkdf2* hmac (.getBytes (String. (.getPassword spec)) "UTF-8") (.getSalt spec)
                                               (.getIterationCount spec) (.getKeyLength spec))
            alg)))
  (getAlgorithm [_] alg))

(snabb.impl/host-statics!*
 SecretKeyFactory
 {"getInstance" (fn [alg]
                    (when-not (and (.startsWith (str alg) "PBKDF2With") (snabb.impl/hmac-length* (subs alg 10)))
                      (throw (java.security.NoSuchAlgorithmException. (str alg " SecretKeyFactory not available"))))
                    (new* SecretKeyFactory alg))})

;; Certificates are not parsed; getInstance exists so that a script fails
;; where bb's would, reading the certificate.
(defhost CertificateFactory "java.security.cert.CertificateFactory" [type]
  {}
  (getType [_] type)
  (generateCertificate [_ _in] (throw (java.security.GeneralSecurityException. "snabb parses no certificates"))))

(snabb.impl/host-statics!* CertificateFactory {"getInstance" (fn [t] (new* CertificateFactory t))})
