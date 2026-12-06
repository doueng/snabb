;; Java classes written in Clojure: the part of the JDK scripts call, as
;; deftype-like classes under their Java names (classes.hosts). A class
;; resolves by its full name and, as snabb's built-in classes do, by its
;; short name. System calls are the natives of lib_fs.zig.
(ns snabb.host)

(declare new-uri* new-url*)

(defn- method-fns* [fields specs]
  ;; {:name (fn ([this ...] body) ...)}, every arity of a name in one fn,
  ;; with the fields bound as in deftype.
  (into {} (map (fn [[mname arities]]
                  [(keyword (name mname))
                   `(fn ~@(map (fn [[_ params & body]]
                                 ;; A gensym for this: a method's params may
                                 ;; reuse its name, as in [_ & _].
                                 (let [this (first params)
                                       t (gensym "this")]
                                   `([~t ~@(rest params)]
                                     (let [~@(mapcat (fn [f i] [f `(snabb.impl/field* ~t ~i)]) fields (range))
                                           ~@(when-not (= '_ this) [this t])]
                                       ~@body))))
                               arities))])
                (group-by first specs))))

(defmacro defhost
  "(defhost Var \"java.Name\" [fields] {:super :ifaces :new :statics} methods...)
  defines a host class in Var. :new takes the constructor's arguments and
  returns an instance, made with (new* Var field ...)."
  [vname cname fields opts & methods]
  `(do (declare ~vname)
       (def ~vname
         (snabb.impl/host-class* ~cname ~(:super opts) ~(vec (:ifaces opts)) '~fields
                                  (merge ~(method-fns* fields methods)
                                         ~(when (:new opts) {:snabb/new (:new opts)})
                                         ~(when (:statics opts) {:snabb/statics (:statics opts)})
                                         ~(when (:pr opts) {:snabb/pr (:pr opts)})
                                         ~(when (:as opts) {:snabb/as (:as opts)}))))))

(defn new* [c & fields] (apply snabb.impl/host-new* c fields))

(defn interface* [cname] (snabb.impl/host-class* cname nil [] [] {}))

(defmacro defenum
  "An enum class: its constants as statics, with valueOf and values."
  [vname cname names & [extra-methods]]
  `(do (def ~vname (snabb.impl/host-class* ~cname nil [Comparable] '[~'nm ~'ord] {}))
       (let [consts# (mapv (fn [n# i#] (snabb.impl/host-new* ~vname n# i#)) ~names (range))
             by-name# (zipmap ~names consts#)
             nm# (fn [this#] (snabb.impl/field* this# 0))]
         (snabb.impl/set-methods*
          ~vname
          {:toString nm#
           :name nm#
           :ordinal (fn [this#] (snabb.impl/field* this# 1))
           :compareTo (fn [this# o#] (compare (snabb.impl/field* this# 1) (snabb.impl/field* o# 1)))
           :snabb/statics (assoc by-name#
                                  "valueOf" (fn [n#] (or (by-name# n#) (throw (IllegalArgumentException. (str "No enum constant " ~cname "." n#)))))
                                  "values" (fn [] (object-array consts#)))}))
       ;; Separately, so the methods can name the enum's constants.
       (snabb.impl/host-methods!* ~vname ~extra-methods)))

;; ---------------------------------------------------------------- paths

(defn normalize-path*
  "Java's File normalization: no repeated or trailing separators."
  [^String p]
  (if (or (= "" p)
          ;; the usual path, already normal: no regex
          (and (not (clojure.string/includes? p "//"))
               (or (= "/" p) (not (clojure.string/ends-with? p "/")))))
    p
    (let [s (clojure.string/replace p #"/+" "/")]
      (if (and (> (count s) 1) (clojure.string/ends-with? s "/")) (subs s 0 (dec (count s))) s))))

(defn- last-slash [p] (clojure.string/last-index-of p "/"))

(defn path-name* [p] (if-let [i (last-slash p)] (subs p (inc i)) p))

(defn path-parent* [p]
  (when-let [i (last-slash p)]
    (if (zero? i) (when (> (count p) 1) "/") (subs p 0 i))))

(defn absolute* [p]
  (cond (clojure.string/starts-with? p "/") p
        (= "" p) (snabb.impl/file-cwd*)
        :else (str (snabb.impl/file-cwd*) "/" p)))

(defn lexical-normalize*
  "An absolute path without . and .. segments."
  [abs]
  (let [parts (reduce (fn [acc s]
                        (case s
                          ("" ".") acc
                          ".." (if (seq acc) (pop acc) acc)
                          (conj acc s)))
                      [] (clojure.string/split abs #"/"))]
    (str "/" (clojure.string/join "/" parts))))

(defn canonical* [p]
  (let [a (absolute* p)]
    (or (snabb.impl/file-realpath* a)
        ;; A missing file: its parent's real path, if that exists, then the name.
        (let [n (lexical-normalize* a)
              parent (path-parent* n)]
          (if-let [rp (and parent (snabb.impl/file-realpath* parent))]
            (str (if (= "/" rp) "" rp) "/" (path-name* n))
            n)))))

;; ---------------------------------------------------------------- java.io.File

(declare File Path)

(defn- path-of [x]
  (cond (string? x) x
        (instance? File x) (snabb.impl/field* x 0)
        (instance? Path x) (snabb.impl/field* x 0)
        :else (throw (IllegalArgumentException. (str "Not a path: " x)))))

(defn file* [p] (new* File (normalize-path* p)))

(defn child-file* [parent child]
  (file* (if (= "" parent) (str "/" child) (str parent "/" child))))

(defn- stat [p] (snabb.impl/file-stat* (absolute* p) true))

(defn- java-string-hash [^String s]
  (reduce (fn [h c] (unchecked-int (+ (unchecked-multiply-int 31 h) (int c)))) 0 s))

(defn make-temp-file* [prefix suffix dir]
  (let [dir (or (some-> dir path-of) (System/getProperty "java.io.tmpdir") "/tmp")]
    (loop [i 0]
      (let [p (str dir "/" prefix (Math/abs (long (rand-int Integer/MAX_VALUE))) (or suffix ".tmp"))]
        (cond (snabb.impl/file-create* p) (file* p)
              (< i 100) (recur (inc i))
              :else (throw (java.io.IOException. "Could not create a temp file")))))))

(def FileFilter (interface* "java.io.FileFilter"))
(def FilenameFilter (interface* "java.io.FilenameFilter"))
;; java.sql.Date, which nothing here makes: there for libraries that extend
;; a protocol to it (clojure.data.json).
(def SqlDate (snabb.impl/host-class* "java.sql.Date" java.util.Date [] [] {}))

(defhost File "java.io.File" [path]
  {:ifaces [Comparable]
   :new (fn
          ([p] (if (nil? p)
                 (throw (NullPointerException.))
                 (file* (path-of p))))
          ([parent child]
           (cond (nil? parent) (file* (path-of child))
                 :else (child-file* (path-of parent) (path-of child)))))
   :statics {"separator" "/"
             "separatorChar" \/
             "pathSeparator" ":"
             "pathSeparatorChar" \:
             "createTempFile" (fn ([prefix suffix] (make-temp-file* prefix suffix nil))
                                 ([prefix suffix dir] (make-temp-file* prefix suffix dir)))
             "listRoots" (fn [] (into-array [(file* "/")]))}}
  (toString [_] path)
  (getPath [_] path)
  (getName [_] (path-name* path))
  (getParent [_] (path-parent* path))
  (getParentFile [_] (some-> (path-parent* path) file*))
  (isAbsolute [_] (clojure.string/starts-with? path "/"))
  (getAbsolutePath [_] (absolute* path))
  (getAbsoluteFile [_] (file* (absolute* path)))
  (getCanonicalPath [_] (canonical* path))
  (getCanonicalFile [_] (file* (canonical* path)))
  (exists [_] (some? (stat path)))
  (isFile [_] (= :file (first (stat path))))
  (isDirectory [_] (= :dir (first (stat path))))
  (isHidden [_] (clojure.string/starts-with? (path-name* path) "."))
  (length [_] (let [s (stat path)] (if s (nth s 1) 0)))
  (lastModified [_] (let [s (stat path)] (if s (nth s 2) 0)))
  (getTotalSpace [_] (if-let [s (snabb.impl/file-space* (absolute* path))] (nth s 0) 0))
  (getFreeSpace [_] (if-let [s (snabb.impl/file-space* (absolute* path))] (nth s 1) 0))
  (getUsableSpace [_] (if-let [s (snabb.impl/file-space* (absolute* path))] (nth s 2) 0))
  (setLastModified [_ ms] (snabb.impl/file-set-mtime* (absolute* path) ms))
  (canRead [_] (snabb.impl/file-access* (absolute* path) 4))
  (canWrite [_] (snabb.impl/file-access* (absolute* path) 2))
  (canExecute [_] (snabb.impl/file-access* (absolute* path) 1))
  (setExecutable [this b] (.setExecutable this b true))
  (setExecutable [_ b owner-only]
    (if-let [s (stat path)]
      (let [m (nth s 3) bits (if owner-only 64 73)]
        (snabb.impl/file-chmod* (absolute* path) (if b (bit-or m bits) (bit-and m (bit-not bits)))))
      false))
  (setReadable [_ b]
    (if-let [s (stat path)]
      (snabb.impl/file-chmod* (absolute* path) (if b (bit-or (nth s 3) 256) (bit-and (nth s 3) (bit-not 256))))
      false))
  (setWritable [_ b]
    (if-let [s (stat path)]
      (snabb.impl/file-chmod* (absolute* path) (if b (bit-or (nth s 3) 128) (bit-and (nth s 3) (bit-not 128))))
      false))
  (list [_] (some-> (snabb.impl/file-list* (absolute* path)) (->> (into-array String))))
  (list [this filt]
    (some->> (snabb.impl/file-list* (absolute* path))
             (filter #(.accept filt this %))
             (into-array String)))
  (listFiles [this]
    (some->> (snabb.impl/file-list* (absolute* path))
             (map #(child-file* path %))
             (into-array)))
  (listFiles [this filt]
    (some->> (snabb.impl/file-list* (absolute* path))
             (map #(child-file* path %))
             (filter #(if (instance? FilenameFilter filt) (.accept filt this (.getName %)) (.accept filt %)))
             (into-array)))
  (mkdir [_] (snabb.impl/file-mkdir* (absolute* path)))
  (mkdirs [this]
    (cond (.exists this) false
          (.mkdir this) true
          :else (let [parent (.getParentFile (.getCanonicalFile this))]
                  (and (some? parent)
                       (or (.mkdirs parent) (.exists parent))
                       (.mkdir this)))))
  (delete [_] (snabb.impl/file-delete* (absolute* path)))
  (deleteOnExit [_] nil)
  (renameTo [_ dest] (snabb.impl/file-rename* (absolute* path) (absolute* (path-of dest))))
  (createNewFile [_] (snabb.impl/file-create* (absolute* path)))
  (toPath [_] (new* Path path))
  (toURI [this] (new-uri* (str "file:" (.getAbsolutePath this) (when (.isDirectory this) "/"))))
  (compareTo [_ other] (compare path (path-of other)))
  (equals [_ other] (and (instance? File other) (= path (path-of other))))
  (hashCode [_] (bit-xor (java-string-hash path) 1234321)))

;; ---------------------------------------------------------------- java.nio.file.Path

(defn path* [p] (new* Path (normalize-path* p)))

(defn- path-names [p] (remove #{""} (clojure.string/split p #"/")))

(declare paths-get)

(defhost PathIface "java.nio.file.Path" []
  {:statics {"of" (fn [p & more] (apply paths-get p more))}})

(defhost Path "sun.nio.fs.UnixPath" [path]
  {:ifaces [PathIface Comparable]}
  (toString [_] path)
  (toFile [_] (file* path))
  (getFileName [_] (when-not (= "/" path) (path* (path-name* path))))
  (getParent [_] (some-> (path-parent* path) path*))
  (getRoot [_] (when (clojure.string/starts-with? path "/") (path* "/")))
  (isAbsolute [_] (clojure.string/starts-with? path "/"))
  (toAbsolutePath [_] (path* (absolute* path)))
  (toRealPath [_ & _] (if-let [r (snabb.impl/file-realpath* (absolute* path))]
                        (path* r)
                        (throw (java.nio.file.NoSuchFileException. path))))
  (normalize [_]
    (let [abs? (clojure.string/starts-with? path "/")
          parts (reduce (fn [acc s]
                          (case s
                            "." acc
                            ".." (if (and (seq acc) (not= ".." (peek acc))) (pop acc) (if abs? acc (conj acc s)))
                            (conj acc s)))
                        [] (path-names path))]
      (path* (str (when abs? "/") (clojure.string/join "/" parts)))))
  (resolve [this other]
    (let [o (path-of other)]
      (cond (clojure.string/starts-with? o "/") (path* o)
            (= "" o) this
            (= "" path) (path* o)
            :else (path* (str path "/" o)))))
  (resolveSibling [this other]
    (if-let [p (.getParent this)] (.resolve p other) (path* (path-of other))))
  ;; As the JDK's since 9: when either path has a . or .. name, both are
  ;; normalized first, so /a/./b relativizes against /a/b/c as c.
  (relativize [this other]
    (let [o (path-of other)
          dots? (fn [p] (some #{"." ".."} (path-names p)))
          [p o] (if (or (dots? path) (dots? o))
                  [(str (.normalize this)) (str (.normalize (path* o)))]
                  [path o])
          a (vec (path-names p))
          b (vec (path-names o))
          common (count (take-while true? (map = a b)))]
      (path* (clojure.string/join "/" (concat (repeat (- (count a) common) "..") (drop common b))))))
  (startsWith [_ other]
    (let [o (path-of other)
          a (path-names path) b (path-names o)]
      (and (= (clojure.string/starts-with? path "/") (clojure.string/starts-with? o "/"))
           (<= (count b) (count a))
           (= b (take (count b) a)))))
  (endsWith [_ other]
    (let [o (path-of other)
          a (path-names path) b (path-names o)]
      (if (clojure.string/starts-with? o "/")
        (= path o)
        (and (<= (count b) (count a)) (= b (take-last (count b) a))))))
  (getNameCount [_] (if (= "" path) 1 (count (path-names path))))
  (getName [_ i] (path* (nth (vec (path-names path)) i)))
  (subpath [_ i j] (path* (clojure.string/join "/" (subvec (vec (path-names path)) i j))))
  (iterator [_] (.iterator ^Iterable (map path* (path-names path))))
  (seq [_] (seq (map path* (path-names path))))
  (toUri [this] (.toURI (.toFile this)))
  (compareTo [_ other] (compare path (path-of other)))
  (equals [_ other] (and (instance? Path other) (= path (path-of other))))
  (hashCode [_] (java-string-hash path)))

(defn get-path* [first-part & more]
  (path* (clojure.string/join "/" (remove #(= "" %) (cons first-part more)))))

(defn- paths-get [p & more]
  ;; Java varargs: (Paths/get "a" (into-array String ["b"])) or plain strings.
  (let [more (if (and (= 1 (count more)) (not (string? (first more))) (not (instance? Path (first more)))) (seq (first more)) more)]
    (apply get-path* (path-of p) (map path-of more))))

(defhost Paths "java.nio.file.Paths" []
  {:statics {"get" paths-get}})

;; ---------------------------------------------------------------- java.net

(def ^:private uri-re #"^(?:([a-zA-Z][a-zA-Z0-9+.-]*):)?(?://([^/?#]*))?([^?#]*)(?:\?([^#]*))?(?:#(.*))?$")

(defn parse-uri*
  "[scheme user-info host port path query fragment], port -1 when absent."
  [^String s]
  (let [[_ scheme auth path query frag] (re-matches uri-re s)
        [_ ui hostport] (when auth (re-matches #"(?:([^@]*)@)?(.*)" auth))
        [_ host port] (when hostport (re-matches #"(\[[^\]]*\]|[^:]*)(?::(\d*))?" hostport))]
    [scheme ui (when (seq host) host) (if (seq port) (parse-long port) -1) path query frag auth]))

(defn- uri-part-at
  "The component of URI text s that index i falls in, as Java's parser names it."
  [^String s i]
  (let [stop (fn [from cs] (or (some #(when (cs (.charAt s %)) %) (range from (count s))) (count s)))
        c (stop 0 #{\: \/ \? \#})
        scheme? (and (pos? c) (< c (count s)) (= \: (.charAt s c)))
        r (if scheme? (inc c) 0)
        a (when (clojure.string/starts-with? (subs s r) "//") (stop (+ r 2) #{\/ \? \#}))
        p (stop (or a r) #{\? \#})
        q (stop p #{\#})]
    (cond (and scheme? (< i c)) "scheme name"
          (and scheme? (not= \/ (get s r))) "opaque part"
          (and a (< i a)) "authority"
          (< i p) "path"
          (and (< i q) (< p (count s)) (= \? (.charAt s p))) "query"
          :else "fragment")))

(declare URL new-uri* new-url*)

(defhost URI "java.net.URI" [s parts]
  {:ifaces [Comparable]
   :new (fn [s]
          (when (re-find #"\s" s)
            (let [i (count (re-find #"^\S*" s))]
              (throw (java.net.URISyntaxException. (str "Illegal character in " (uri-part-at s i) " at index " i ": " s)))))
          (new* URI s (parse-uri* s)))
   :statics {"create" (fn [s] (new-uri* s))}}
  (toString [_] s)
  (getScheme [_] (nth parts 0))
  (getUserInfo [_] (nth parts 1))
  (getHost [_] (nth parts 2))
  (getPort [_] (nth parts 3))
  (getPath [_] (nth parts 4))
  (getRawPath [_] (nth parts 4))
  (getQuery [_] (nth parts 5))
  (getRawQuery [_] (nth parts 5))
  (getFragment [_] (nth parts 6))
  (getAuthority [_] (nth parts 7))
  (isAbsolute [_] (some? (nth parts 0)))
  (toURL [_] (new-url* s))
  (resolve [this other]
    (let [o (str other)]
      (if (re-find #"^[a-zA-Z][a-zA-Z0-9+.-]*:" o)
        (new-uri* o)
        (let [base (nth parts 4)
              dir (subs base 0 (inc (or (clojure.string/last-index-of base "/") -1)))
              path (if (clojure.string/starts-with? o "/") o (str dir o))]
          (new-uri* (str (when (nth parts 0) (str (nth parts 0) ":"))
                     (when (nth parts 7) (str "//" (nth parts 7)))
                     path))))))
  (compareTo [_ other] (compare s (str other)))
  (equals [_ other] (and (instance? URI other) (= s (str other))))
  (hashCode [_] (java-string-hash s)))

(defhost URL "java.net.URL" [s parts]
  {:new (fn [s]
          (let [p (parse-uri* s)]
            (when-not (#{"http" "https" "file" "jar" "ftp"} (first p))
              (throw (java.net.MalformedURLException. (if (first p) (str "unknown protocol: " (first p)) (str "no protocol: " s)))))
            (new* URL s p)))}
  (toString [_] s)
  (toExternalForm [_] s)
  (getProtocol [_] (nth parts 0))
  (getUserInfo [_] (nth parts 1))
  (getHost [_] (or (nth parts 2) ""))
  (getPort [_] (nth parts 3))
  (getDefaultPort [_] (case (nth parts 0) "http" 80 "https" 443 "ftp" 21 -1))
  (getPath [_] (nth parts 4))
  (getFile [_] (str (nth parts 4) (when (nth parts 5) (str "?" (nth parts 5)))))
  (getQuery [_] (nth parts 5))
  (getRef [_] (nth parts 6))
  (getAuthority [_] (nth parts 7))
  (toURI [_] (new-uri* s))
  (equals [_ other] (and (instance? URL other) (= s (str other))))
  (hashCode [_] (java-string-hash s)))

(defn new-uri* [s] (URI. s))
(defn new-url* [s] (URL. s))

(intern 'clojure.core 'uri? (fn uri? [x] (instance? URI x)))

;; ---------------------------------------------------------------- clojure.lang.Ref

;; snabb runs Clojure on one thread, so a transaction is a dynamic extent:
;; dosync marks it, and alter, ref-set and commute check for it.
(def ^:dynamic *in-tx* false)

(defn- ref-validate [vf x]
  (when (and vf (not (vf x)))
    (throw (IllegalStateException. "Invalid reference state"))))

(defhost Ref "clojure.lang.Ref" [state]
  {:ifaces [clojure.lang.IRef clojure.lang.IDeref clojure.lang.IMeta]
   :pr (fn [r] {:status :ready :val (:val @(snabb.impl/field* r 0))})}
  (deref [_] (:val @state))
  (meta [_] (:meta @state))
  (getValidator [_] (:validator @state))
  (setValidator [_ f] (ref-validate f (:val @state)) (swap! state assoc :validator f) nil)
  (getWatches [_] (:watches @state))
  (addWatch [this k f] (swap! state assoc-in [:watches k] f) this)
  (removeWatch [this k] (swap! state update :watches dissoc k) this)
  (getHistoryCount [_] 0)
  (getMinHistory [_] (:min-history @state 0))
  (getMaxHistory [_] (:max-history @state 10))
  (setMinHistory [this n] (swap! state assoc :min-history n) this)
  (setMaxHistory [this n] (swap! state assoc :max-history n) this))

(defn ref-set* [r v]
  (when-not *in-tx* (throw (IllegalStateException. "No transaction running")))
  (let [st (snabb.impl/field* r 0)
        old (:val @st)]
    (ref-validate (:validator @st) v)
    (swap! st assoc :val v)
    (doseq [[k f] (:watches @st)] (f k r old v))
    v))

(in-ns 'clojure.core)

(defn ref
  ([x] (snabb.host/new* snabb.host/Ref (atom {:val x})))
  ([x & {:keys [meta validator min-history max-history]}]
   (when validator (#'snabb.host/ref-validate validator x))
   (snabb.host/new* snabb.host/Ref (atom (cond-> {:val x :meta meta :validator validator}
                                             min-history (assoc :min-history min-history)
                                             max-history (assoc :max-history max-history))))))
(defn ref-set [r v] (snabb.host/ref-set* r v))
(defn alter [r f & args] (snabb.host/ref-set* r (apply f @r args)))
(defn commute [r f & args] (snabb.host/ref-set* r (apply f @r args)))
(defn ensure [r]
  (when-not snabb.host/*in-tx* (throw (IllegalStateException. "No transaction running")))
  @r)
(defn sync* [f] (if snabb.host/*in-tx* (f) (binding [snabb.host/*in-tx* true] (f))))
(defmacro sync [flags & body] `(sync* (fn [] ~@body)))
(defmacro dosync [& exprs] `(sync nil ~@exprs))
(defmacro io! [& body]
  `(if snabb.host/*in-tx*
     (throw (IllegalStateException. "I/O in transaction"))
     (do ~@body)))
(defn ref-history-count [r] (.getHistoryCount r))
(defn ref-min-history ([r] (.getMinHistory r)) ([r n] (.setMinHistory r n)))
(defn ref-max-history ([r] (.getMaxHistory r)) ([r n] (.setMaxHistory r n)))

(in-ns 'snabb.host)
