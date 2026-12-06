;; java.nio buffers and channels as scripts use them: ByteBuffer over a
;; byte[] (heap and "direct" alike), its typed views (IntBuffer,
;; FloatBuffer...), ByteOrder, RandomAccessFile and FileChannel.map, whose
;; mapped buffer is the file's bytes, written back on force.
(ns snabb.nio
  (:require [snabb.host :refer [defhost new*]]))

(def Buffer (snabb.host/interface* "java.nio.Buffer"))
(def ByteBuffer (snabb.host/interface* "java.nio.ByteBuffer"))
(def MappedByteBuffer (snabb.host/interface* "java.nio.MappedByteBuffer"))

;; ---------------------------------------------------------------- ByteOrder

(defhost ByteOrder "java.nio.ByteOrder" [nm]
  {}
  (toString [_] nm))

(def ^:private big-endian (new* ByteOrder "BIG_ENDIAN"))
(def ^:private little-endian (new* ByteOrder "LITTLE_ENDIAN"))

(snabb.impl/host-statics!*
 ByteOrder
 {"BIG_ENDIAN" big-endian
  "LITTLE_ENDIAN" little-endian
  "nativeOrder" (fn [] little-endian)})

;; ---------------------------------------------------------------- state
;; st is a volatile {:pos :lim :mark :order}; a is the shared byte[], off
;; where this buffer starts in it.

(defn- overflow [] (throw (java.nio.BufferOverflowException.)))
(defn- underflow [] (throw (java.nio.BufferUnderflowException.)))
(defn- read-only [] (throw (java.nio.ReadOnlyBufferException.)))

(defn- check-abs [i width cap]
  (when (or (neg? i) (> (+ i width) cap))
    (throw (IndexOutOfBoundsException.))))

(defn- advance!
  "Moves the position by width, returning the old one."
  [st width put?]
  (let [{:keys [pos lim]} @st]
    (when (> (+ pos width) lim) (if put? (overflow) (underflow)))
    (vswap! st assoc :pos (+ pos width))
    pos))

(defn- read-bits
  "width bytes at i as an unsigned long, in order."
  [a off i width order]
  (loop [k 0 acc 0]
    (if (< k width)
      (let [j (if (identical? order little-endian) (- width 1 k) k)
            b (bit-and (aget a (+ off i j)) 0xff)]
        (recur (inc k) (bit-or (bit-shift-left acc 8) b)))
      acc)))

(defn- write-bits! [a off i width order bits]
  (dotimes [k width]
    (let [shift (* 8 (- width 1 k))
          j (if (identical? order little-endian) (- width 1 k) k)]
      (aset a (+ off i j) (unchecked-byte (bit-and (unsigned-bit-shift-right bits shift) 0xff))))))

(defn- signed [bits width]
  (case (int width)
    1 (unchecked-byte bits)
    2 (unchecked-short bits)
    4 (unchecked-int bits)
    8 bits))

(def ^:private kinds
  ;; kind -> [width bits->value value->bits]
  {:byte [1 #(signed % 1) long]
   :short [2 #(signed % 2) long]
   :char [2 #(char %) long]
   :int [4 #(signed % 4) long]
   :long [8 identity long]
   :float [4 #(float (Float/intBitsToFloat %)) #(Float/floatToIntBits %)]
   :double [8 #(Double/longBitsToDouble %) #(Double/doubleToRawLongBits %)]})

(defn- get-at [a off cap order kind i]
  (let [[w from] (kinds kind)]
    (check-abs i w cap)
    (from (read-bits a off i w order))))

(defn- put-at! [a off cap order ro kind i v]
  (when ro (read-only))
  (let [[w _ to] (kinds kind)]
    (check-abs i w cap)
    (write-bits! a off i w order (to v))))

(declare byte-buffer view-buffer)

(defn- buffer-str [cname st cap]
  (let [{:keys [pos lim]} @st] (str cname "[pos=" pos " lim=" lim " cap=" cap "]")))

(def ^:private buffer-methods
  "The position, limit and mark methods every buffer shares."
  '[(position [_] (:pos @st))
    (position [this n]
      (when (or (neg? n) (> n (:lim @st))) (throw (IllegalArgumentException. (str "newPosition > limit: (" n " > " (:lim @st) ")"))))
      (vswap! st assoc :pos n) this)
    (limit [_] (:lim @st))
    (limit [this n]
      (when (or (neg? n) (> n cap)) (throw (IllegalArgumentException. (str "newLimit > capacity: (" n " > " cap ")"))))
      (vswap! st (fn [s] (assoc s :lim n :pos (min (:pos s) n)))) this)
    (capacity [_] cap)
    (remaining [_] (let [{:keys [pos lim]} @st] (max 0 (- lim pos))))
    (hasRemaining [_] (let [{:keys [pos lim]} @st] (< pos lim)))
    (flip [this] (vswap! st (fn [s] (assoc s :lim (:pos s) :pos 0 :mark -1))) this)
    (clear [this] (vswap! st assoc :pos 0 :lim cap :mark -1) this)
    (rewind [this] (vswap! st assoc :pos 0 :mark -1) this)
    (mark [this] (vswap! st (fn [s] (assoc s :mark (:pos s)))) this)
    (reset [this] (let [m (:mark @st)] (when (neg? m) (throw (java.nio.InvalidMarkException.))) (vswap! st assoc :pos m)) this)
    (isReadOnly [_] (boolean ro))])

;; ---------------------------------------------------------------- ByteBuffer

(defmacro ^:private def-byte-buffer [vname cname ifaces & extra]
  `(defhost ~vname ~cname [~'a ~'off ~'cap ~'st ~'ro ~'direct ~'file]
     {:ifaces ~ifaces}
     ~@buffer-methods
     (~'order [~'_] (:order @~'st))
     (~'order [~'this ~'o] (vswap! ~'st assoc :order ~'o) ~'this)
     (~'isDirect [~'_] (boolean ~'direct))
     (~'hasArray [~'_] (not ~'ro))
     (~'array [~'_] (when ~'ro (read-only)) ~'a)
     (~'arrayOffset [~'_] ~'off)
     (~'get [~'this]
      (get-at ~'a ~'off ~'cap (:order @~'st) :byte (advance! ~'st 1 false)))
     (~'get [~'this ~'x]
      (if (integer? ~'x)
        (get-at ~'a ~'off ~'cap (:order @~'st) :byte ~'x)
        (.get ~'this ~'x 0 (alength ~'x))))
     (~'get [~'this ~'dst ~'o ~'n]
      (when (> ~'n (.remaining ~'this)) (underflow))
      (dotimes [~'k ~'n] (aset ~'dst (+ ~'o ~'k) (.get ~'this)))
      ~'this)
     (~'put [~'this ~'x]
      (cond (integer? ~'x) (put-at! ~'a ~'off ~'cap (:order @~'st) ~'ro :byte (advance! ~'st 1 true) ~'x)
            (instance? ByteBuffer ~'x) (do (when (> (.remaining ~'x) (.remaining ~'this)) (overflow))
                                           (while (.hasRemaining ~'x) (.put ~'this (.get ~'x))))
            :else (.put ~'this ~'x 0 (alength ~'x)))
      ~'this)
     (~'put [~'this ~'i ~'v]
      (put-at! ~'a ~'off ~'cap (:order @~'st) ~'ro :byte ~'i ~'v) ~'this)
     (~'put [~'this ~'src ~'o ~'n]
      (when (> ~'n (.remaining ~'this)) (overflow))
      (dotimes [~'k ~'n] (.put ~'this (aget ~'src (+ ~'o ~'k))))
      ~'this)
     ~@(mapcat (fn [[t kind]]
                 (let [g (symbol (str "get" t)) p (symbol (str "put" t)) w (first (kinds kind))]
                   [`(~g [~'_] (get-at ~'a ~'off ~'cap (:order @~'st) ~kind (advance! ~'st ~w false)))
                    `(~g [~'_ ~'i] (get-at ~'a ~'off ~'cap (:order @~'st) ~kind ~'i))
                    `(~p [~'this ~'v] (put-at! ~'a ~'off ~'cap (:order @~'st) ~'ro ~kind (advance! ~'st ~w true) ~'v) ~'this)
                    `(~p [~'this ~'i ~'v] (put-at! ~'a ~'off ~'cap (:order @~'st) ~'ro ~kind ~'i ~'v) ~'this)]))
               [["Short" :short] ["Char" :char] ["Int" :int] ["Long" :long] ["Float" :float] ["Double" :double]])
     ~@(map (fn [[t kind]]
              `(~(symbol (str "as" t "Buffer")) [~'_]
                (let [{:keys [~'pos ~'lim ~'order]} @~'st]
                  (view-buffer ~kind ~'a (+ ~'off ~'pos) (quot (- ~'lim ~'pos) ~(first (kinds kind))) ~'order ~'ro))))
            [["Short" :short] ["Char" :char] ["Int" :int] ["Long" :long] ["Float" :float] ["Double" :double]])
     (~'slice [~'_] (let [{:keys [~'pos ~'lim]} @~'st] (byte-buffer ~'a (+ ~'off ~'pos) (- ~'lim ~'pos) ~'ro ~'direct)))
     (~'duplicate [~'_] (let [b# (byte-buffer ~'a ~'off ~'cap ~'ro ~'direct)] (vreset! (snabb.impl/field* b# 3) @~'st) b#))
     (~'asReadOnlyBuffer [~'_] (let [b# (byte-buffer ~'a ~'off ~'cap true ~'direct)] (vreset! (snabb.impl/field* b# 3) @~'st) b#))
     (~'compact [~'this]
      (when ~'ro (read-only))
      (let [{:keys [~'pos ~'lim]} @~'st n# (- ~'lim ~'pos)]
        (dotimes [k# n#] (aset ~'a (+ ~'off k#) (aget ~'a (+ ~'off ~'pos k#))))
        (vswap! ~'st assoc :pos n# :lim ~'cap :mark -1))
      ~'this)
     (~'equals [~'this ~'o] (and (instance? ByteBuffer ~'o) (= (buffer-seq ~'this) (buffer-seq ~'o))))
     (~'hashCode [~'this] (hash (buffer-seq ~'this)))
     (~'toString [~'_] (buffer-str ~(str "java.nio." (if (= cname "java.nio.DirectByteBuffer") "DirectByteBuffer" "HeapByteBuffer")) ~'st ~'cap))
     ~@extra))

(defn- buffer-seq [b] (map #(.get b %) (range (.position b) (.limit b))))

(def-byte-buffer HeapByteBuffer "java.nio.HeapByteBuffer" [ByteBuffer Buffer Comparable])

(def-byte-buffer MappedBuffer "java.nio.DirectByteBuffer" [MappedByteBuffer ByteBuffer Buffer Comparable]
  (load [this] this)
  (isLoaded [_] true)
  (force [this]
    (when (and file (not ro))
      (let [[path pos] file
            whole (or (snabb.impl/file-read-bytes* path) (byte-array 0))
            out (byte-array (max (alength whole) (+ pos cap)))]
        (System/arraycopy whole 0 out 0 (alength whole))
        (System/arraycopy a off out pos cap)
        (snabb.impl/file-write-bytes* path out false)))
    this))

(defn- new-state [cap] (volatile! {:pos 0 :lim cap :mark -1 :order big-endian}))

(defn- byte-buffer [a off cap ro direct]
  (if direct
    (new* MappedBuffer a off cap (new-state cap) ro true nil)
    (new* HeapByteBuffer a off cap (new-state cap) ro false nil)))

(defn- check-capacity [n]
  (when (neg? n) (throw (IllegalArgumentException. (str "capacity < 0: (" n " < 0)"))))
  n)

(snabb.impl/host-statics!*
 ByteBuffer
 {"allocate" (fn [n] (byte-buffer (byte-array (check-capacity n)) 0 n false false))
  "allocateDirect" (fn [n] (byte-buffer (byte-array (check-capacity n)) 0 n false true))
  "wrap" (fn ([a] (byte-buffer a 0 (alength a) false false))
             ([a o n] (let [b (byte-buffer a 0 (alength a) false false)] (vswap! (snabb.impl/field* b 3) assoc :pos o :lim (+ o n)) b)))})

;; ---------------------------------------------------------------- views

(defmacro ^:private def-view [vname cname iface kind]
  (let [w (first (kinds kind))]
    `(do
       (def ~iface (snabb.host/interface* ~(str "java.nio." (name iface))))
       (defhost ~vname ~cname [~'a ~'off ~'cap ~'st ~'ro ~'order]
         {:ifaces [~iface Buffer Comparable]}
         ~@buffer-methods
         (~'order [~'_] ~'order)
         (~'get [~'_] (get-at ~'a ~'off (* ~w ~'cap) ~'order ~kind (* ~w (advance! ~'st 1 false))))
         (~'get [~'this ~'x]
          (if (integer? ~'x)
            (do (check-abs ~'x 1 ~'cap) (get-at ~'a ~'off (* ~w ~'cap) ~'order ~kind (* ~w ~'x)))
            (.get ~'this ~'x 0 (alength ~'x))))
         (~'get [~'this ~'dst ~'o ~'n]
          (when (> ~'n (.remaining ~'this)) (underflow))
          (dotimes [~'k ~'n] (aset ~'dst (+ ~'o ~'k) (.get ~'this)))
          ~'this)
         (~'put [~'this ~'x]
          (if (some-> ~'x class .isArray)
            (.put ~'this ~'x 0 (alength ~'x))
            (put-at! ~'a ~'off (* ~w ~'cap) ~'order ~'ro ~kind (* ~w (advance! ~'st 1 true)) ~'x))
          ~'this)
         (~'put [~'this ~'i ~'v]
          (check-abs ~'i 1 ~'cap)
          (put-at! ~'a ~'off (* ~w ~'cap) ~'order ~'ro ~kind (* ~w ~'i) ~'v) ~'this)
         (~'put [~'this ~'src ~'o ~'n]
          (when (> ~'n (.remaining ~'this)) (overflow))
          (dotimes [~'k ~'n] (.put ~'this (aget ~'src (+ ~'o ~'k))))
          ~'this)
         (~'toString [~'_] (buffer-str ~cname ~'st ~'cap))))))

(def-view ShortView "java.nio.ByteBufferAsShortBufferB" ShortBuffer :short)
(def-view CharView "java.nio.ByteBufferAsCharBufferB" CharBuffer :char)
(def-view IntView "java.nio.ByteBufferAsIntBufferB" IntBuffer :int)
(def-view LongView "java.nio.ByteBufferAsLongBufferB" LongBuffer :long)
(def-view FloatView "java.nio.ByteBufferAsFloatBufferB" FloatBuffer :float)
(def-view DoubleView "java.nio.ByteBufferAsDoubleBufferB" DoubleBuffer :double)

(defn- view-buffer [kind a off n order ro]
  (let [c ({:short ShortView :char CharView :int IntView :long LongView :float FloatView :double DoubleView} kind)]
    (new* c a off n (new-state n) ro order)))

;; ---------------------------------------------------------------- files

(defhost MapMode "java.nio.channels.FileChannel$MapMode" [nm]
  {}
  (toString [_] nm))

(snabb.impl/host-statics!*
 MapMode
 {"READ_ONLY" (new* MapMode "READ_ONLY")
  "READ_WRITE" (new* MapMode "READ_WRITE")
  "PRIVATE" (new* MapMode "PRIVATE")})

(defn- file-bytes [path] (or (snabb.impl/file-read-bytes* path) (byte-array 0)))

;; File locks are POSIX record locks on a descriptor the channel opens for
;; its first lock (snabb.impl/fd-lock*, fcntl as the JVM's), so they exclude
;; bb's as well as other snabb processes. As in one JVM, a second lock on a
;; file this process has locked throws OverlappingFileLockException, and
;; closing the channel releases its lock.
(defonce ^:private held-locks (atom #{}))

(defhost FileLockImpl "sun.nio.ch.FileLockImpl" [ch path lk valid shared]
  {:ifaces [java.io.Closeable]}
  (isValid [_] (boolean @valid))
  (isShared [_] shared)
  (channel [_] ch)
  (acquiredBy [_] ch)
  (position [_] 0)
  (size [_] Long/MAX_VALUE)
  (release [_]
    (when @valid
      (vreset! valid false)
      (swap! held-locks disj path)
      (when-let [fd (:fd @lk)] (snabb.impl/fd-lock* fd 2 false)))
    nil)
  (close [this] (.release this))
  (toString [_] (str "sun.nio.ch.FileLockImpl[0:" Long/MAX_VALUE " " (if shared "shared" "exclusive") " " (if @valid "valid" "invalid") "]")))

(defn- channel-lock [ch path writable lk shared wait]
  (when (and (not shared) (not writable)) (throw (java.nio.channels.NonWritableChannelException.)))
  (when (@held-locks path) (throw (java.nio.channels.OverlappingFileLockException.)))
  (let [fd (or (:fd @lk)
               (:fd (vreset! lk {:fd (snabb.impl/fd-open* path (if shared 0 2))})))]
    (when (snabb.impl/fd-lock* fd (if shared 0 1) wait)
      (swap! held-locks conj path)
      (let [valid (volatile! true)]
        (vswap! lk assoc :valid valid)
        (new* FileLockImpl ch path lk valid shared)))))

(defhost FileChannelImpl "sun.nio.ch.FileChannelImpl" [path writable pos lk]
  {:ifaces [java.io.Closeable]}
  (size [_] (alength (file-bytes path)))
  (position [_] @pos)
  (position [this n] (vreset! pos n) this)
  (isOpen [_] (not (:closed @lk)))
  (lock [this] (channel-lock this path writable lk false true))
  (lock [this _p _n shared] (channel-lock this path writable lk (boolean shared) true))
  (tryLock [this] (channel-lock this path writable lk false false))
  (tryLock [this _p _n shared] (channel-lock this path writable lk (boolean shared) false))
  (close [_]
    (let [{:keys [fd valid]} @lk]
      (when (and valid @valid)
        (vreset! valid false)
        (swap! held-locks disj path))
      (when fd (snabb.impl/fd-close* fd))
      (vreset! lk {:closed true})
      nil))
  (map [_ mode p n]
    (let [whole (file-bytes path)
          rw (= (str mode) "READ_WRITE")
          a (byte-array n)]
      (when (and rw (not writable)) (throw (java.nio.channels.NonWritableChannelException.)))
      (System/arraycopy whole (min p (alength whole)) a 0 (max 0 (min n (- (alength whole) p))))
      (when (and rw (> (+ p n) (alength whole)))
        (let [out (byte-array (+ p n))] (System/arraycopy whole 0 out 0 (alength whole)) (snabb.impl/file-write-bytes* path out false)))
      (new* MappedBuffer a 0 n (new-state n) (not rw) true (when rw [path p])))))

(defhost RandomAccessFile "java.io.RandomAccessFile" [path writable pos]
  {:ifaces [java.io.Closeable]
   :new (fn [f mode]
          (let [path (if (string? f) f (.getPath f))
                writable (clojure.string/includes? (str mode) "w")]
            (when-not (#{"r" "rw" "rws" "rwd"} (str mode))
              (throw (IllegalArgumentException. (str "Illegal mode \"" mode "\" must be one of \"r\", \"rw\", \"rws\", or \"rwd\""))))
            (if (snabb.impl/file-read-bytes* path)
              nil
              (if writable
                (snabb.impl/file-write-bytes* path (byte-array 0) false)
                (throw (java.io.FileNotFoundException. (str path " (No such file or directory)")))))
            (new* RandomAccessFile path writable (volatile! 0))))}
  (getChannel [_] (new* FileChannelImpl path writable pos (volatile! nil)))
  (length [_] (or (second (snabb.impl/file-stat* path true)) 0))
  (getFilePointer [_] @pos)
  (seek [_ n] (vreset! pos n) nil)
  (read [_]
    (let [a (file-bytes path) p @pos]
      (if (< p (alength a)) (do (vswap! pos inc) (bit-and (aget a p) 0xff)) -1)))
  (read [this dst] (.read this dst 0 (alength dst)))
  (readFully [this dst] (snabb.jdk/read-fully this dst))
  (readFully [this dst o n] (snabb.jdk/read-fully this dst o n))
  (read [_ dst o n]
    (let [a (file-bytes path) p @pos k (max 0 (min n (- (alength a) p)))]
      (if (and (zero? k) (pos? n))
        -1
        (do (System/arraycopy a p dst o k) (vswap! pos + k) k))))
  (write [this x]
    (if (integer? x)
      (.write this (byte-array [(unchecked-byte x)]) 0 1)
      (.write this x 0 (alength x))))
  (write [_ src o n]
    (when-not writable (throw (java.io.IOException. "Bad file descriptor")))
    (let [a (file-bytes path) p @pos out (byte-array (max (alength a) (+ p n)))]
      (System/arraycopy a 0 out 0 (alength a))
      (System/arraycopy src o out p n)
      (snabb.impl/file-write-bytes* path out false)
      (vswap! pos + n)
      nil))
  (setLength [_ n]
    (when-not writable (throw (java.io.IOException. "Bad file descriptor")))
    ;; In place, as Java's: no array of the file's new length.
    (snabb.impl/file-truncate* path n)
    (when (> @pos n) (vreset! pos n))
    nil)
  (close [_] nil))
