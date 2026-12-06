;; sci.core for snabb: SCI's API over snabb's own evaluator, for code
;; that runs untrusted Clojure the way an agent's sandboxed evaluator
;; does. bb bundles the real SCI; snabb does not run SCI's
;; source. Instead each context's namespaces resolve only an allowlist
;; (SCI's default clojure.core, less anything that reaches host
;; namespaces, vars, files, streams or interop) and the context's own
;; vars, and a check refuses what the reader produced that would reach
;; past it. Divergences from SCI, all stricter: no interop at all (SCI
;; allows instance methods), no deftype, defrecord, reify, protocols or
;; ns forms, and read-string never evaluates #=. A context's vars live in
;; host namespaces named sci.c<n>.<name>; their vars print as SCI's do,
;; #'<name>/x (printer.zig, sciName).
(ns sci.core
  (:refer-clojure :exclude [eval load-string read-string in-ns require resolve defmacro]))

(def ^:private core-allowed
  '#{* *' *assert* *clojure-version* *flush-on-newline* *print-dup* *print-length* *print-level*
     *print-meta* *print-namespace-maps* *print-readably* + +' - -' -> ->> ->Eduction / < <= = == >
     >= Inst aclone add-watch aget alength amap ancestors and any? apply areduce array-map as-> aset
     aset-boolean aset-byte aset-char aset-double aset-float aset-int aset-long aset-short assert
     assoc assoc! assoc-in associative? atom bigdec bigint biginteger binding bit-and bit-and-not
     bit-clear bit-flip bit-not bit-or bit-set bit-shift-left bit-shift-right bit-test bit-xor
     boolean boolean-array boolean? booleans bound-fn bound-fn* bound? bounded-count butlast byte
     byte-array bytes bytes? case cat char char-array char-escape-string char-name-string char? chars
     chunk chunk-append chunk-buffer chunk-cons chunk-first chunk-next chunk-rest chunked-seq? class
     class? clojure-version coll? comment comp comparator compare compare-and-set! complement
     completing concat cond cond-> cond->> condp conj conj! cons constantly contains? count counted?
     cycle dec dec' decimal? declare dedupe defmethod defmulti defn defn- defonce delay delay?
     deliver denominator deref derive descendants destructure disj disj! dissoc dissoc! distinct
     distinct? doall dorun doseq dotimes doto double double-array double? doubles drop drop-last
     drop-while eduction empty empty? ensure-reduced enumeration-seq even? every-pred every? ex-cause
     ex-data ex-info ex-message extends? false? ffirst filter filterv find first flatten float
     float-array float? floats flush fn fn? fnext fnil for force format frequencies gensym get get-in
     get-method global-hierarchy group-by halt-when hash hash-combine hash-map hash-ordered-coll
     hash-set hash-unordered-coll ident? identical? identity if-let if-not if-some ifn? inc inc'
     indexed? inst-ms inst-ms* inst? instance? int int-array int? integer? interleave interpose into
     into-array ints isa? iterate iterator-seq juxt keep keep-indexed key keys keyword keyword? last
     lazy-cat lazy-seq let letfn line-seq list list* list? locking long long-array longs loop
     macroexpand macroexpand-1 make-array make-hierarchy map map-entry? map-indexed map? mapcat mapv
     max max-key memoize merge merge-with meta methods min min-key mod munge name namespace
     namespace-munge nat-int? neg-int? neg? newline next nfirst nil? nnext not not-any? not-empty
     not-every? not= nth nthnext nthrest num number? numerator object-array odd? or parents partial
     partition partition-all partition-by peek persistent! pop pop! pos-int? pos? pr pr-str
     prefer-method prefers print print-str printf println println-str prn prn-str promise
     qualified-ident? qualified-keyword? qualified-symbol? quot rand rand-int rand-nth random-sample
     range ratio? rational? rationalize re-find re-groups re-matcher re-matches re-pattern re-seq
     reader-conditional reader-conditional? realized? record? reduce reduce-kv reduced reduced?
     reductions rem remove remove-all-methods remove-method remove-watch repeat repeatedly replace
     replicate reset! reset-vals! rest reverse reversible? rseq rsubseq run! satisfies? second
     select-keys seq seq-to-map-for-destructuring seq? seqable? seque sequence sequential? set set?
     short short-array shorts shuffle simple-ident? simple-keyword? simple-symbol? some some->
     some->> some-fn some-vals some? sort sort-by sorted-map sorted-map-by sorted-set sorted-set-by
     sorted? special-symbol? split-at split-with str string? subs subseq subvec supers swap!
     swap-vals! symbol symbol? tagged-literal tagged-literal? take take-last take-nth take-while test
     thread-bound? time to-array to-array-2d trampoline transduce transient tree-seq true? type
     unchecked-add unchecked-add-int unchecked-byte unchecked-char unchecked-dec unchecked-dec-int
     unchecked-divide-int unchecked-double unchecked-float unchecked-inc unchecked-inc-int
     unchecked-int unchecked-long unchecked-multiply unchecked-multiply-int unchecked-negate
     unchecked-negate-int unchecked-remainder-int unchecked-short unchecked-subtract
     unchecked-subtract-int underive unquote unreduced unsigned-bit-shift-right update update-in uri?
     uuid? val vals var? vary-meta vec vector vector? volatile! volatile? vreset! vswap! when
     when-first when-let when-not when-some while with-in-str with-local-vars with-meta with-open
     with-out-str xml-seq zero? zipmap})

(def ^:private libs-allowed
  {'clojure.edn '#{read-string}
   'clojure.repl '#{doc}
   'clojure.set '#{difference index intersection join map-invert project rename rename-keys select
                   subset? superset? union}
   'clojure.string '#{blank? capitalize ends-with? escape includes? index-of join last-index-of
                      lower-case re-quote-replacement replace replace-first reverse split split-lines
                      starts-with? trim trim-newline triml trimr upper-case}
   'clojure.walk '#{keywordize-keys macroexpand-all postwalk postwalk-replace prewalk
                    prewalk-replace stringify-keys walk}})

;; set! on a field or a var's binding, monitors and the type forms; new is
;; refused but for exceptions (check).
(def ^:private refused-specials '#{. new set! monitor-enter monitor-exit import* deftype* reify*})

;; ---------------------------------------------------------------- contexts

(def ^:private ctx-count (atom 0))

;; host namespace name -> context, for the shim's fns referred into them
(def ^:private by-ns (atom {}))

(defn- host-name [ctx sci-name] (symbol (str "sci.c" (:id ctx) "." sci-name)))

(defn- add-alias! [n a target] (binding [*ns* n] (alias a (ns-name target))))

(defn- host-lib? [sym] (or (= 'clojure.core sym) (contains? libs-allowed sym)))

(defn- sandbox-ns? [ctx n] (contains? @(:nss ctx) (ns-name n)))

(declare ^:private shim-vars)

(defn- refer-all! [n]
  (binding [*ns* n]
    (doseq [s core-allowed] (snabb.impl/def-class* s (clojure.core/resolve (symbol "clojure.core" (name s)))))
    (doseq [[s v] (shim-vars)] (snabb.impl/def-class* s v))))

(defn- ensure-ns!
  "The host namespace of CTX's namespace SCI-NAME, made on first use:
  clojure.core's allowlist referred, every other namespace of CTX aliased
  by its SCI name both ways."
  [ctx sci-name]
  (let [h (host-name ctx sci-name)]
    (or (find-ns h)
        (let [n (snabb.impl/sandbox-ns* h)
              others (map find-ns @(:nss ctx))]
          (swap! (:nss ctx) conj h)
          (swap! by-ns assoc h ctx)
          (refer-all! n)
          ;; An alias never shadows clojure.core or an allowlisted library:
          ;; macro expansions name those in full.
          (doseq [o others :let [oname (symbol (subs (str (ns-name o)) (count (str "sci.c" (:id ctx) "."))))]]
            (when-not (host-lib? oname) (add-alias! n oname o))
            (when-not (host-lib? sci-name) (add-alias! o sci-name n)))
          (when-not (host-lib? sci-name) (add-alias! n sci-name n))
          n))))

(defn init
  "A context: {:namespaces {ns-sym {sym value}}} (and :bindings, as
  {'user ...}). Other SCI options are accepted and ignored."
  [opts]
  (let [ctx {:id (swap! ctx-count inc) :nss (atom #{})}
        nss (cond-> (or (:namespaces opts) {})
              (:bindings opts) (update 'user merge (:bindings opts)))]
    (ensure-ns! ctx 'user)
    (doseq [[sci-name m] nss
            :let [n (ensure-ns! ctx sci-name)]
            [s v] m]
      (intern n (with-meta s (meta v)) v))
    ctx))

;; ---------------------------------------------------------------- the check

(defn- refuse [msg] (throw (ex-info msg {:type :sci/error})))

(defn- allowed-qualified? [ctx s]
  (let [n (or (get (ns-aliases *ns*) (symbol (namespace s))) (find-ns (symbol (namespace s))))]
    (when n
      (if (sandbox-ns? ctx n)
        true
        (let [allowed (if (= 'clojure.core (ns-name n)) core-allowed (get libs-allowed (ns-name n)))]
          (contains? allowed (symbol (name s))))))))

(declare ^:private check)

(defn- throwable-class
  "The exception class NAME names in *ns*: the one kind the sandbox may
  construct, as SCI's default classes allow."
  [nm]
  (let [c (try (clojure.core/resolve (symbol nm)) (catch Exception _ nil))]
    (when (and (class? c) (isa? c Throwable)) c)))

(defn- check-symbol [ctx s]
  (when-let [m (meta s)] (check ctx m))
  (let [nm (name s)]
    (cond
      (namespace s) (when-not (allowed-qualified? ctx s) (refuse (str "Unable to resolve symbol: " s)))
      (refused-specials s) (refuse (str "snabb's sci.core refuses " s ": no interop"))
      (and (> (count nm) 1) (clojure.string/starts-with? nm ".")) (refuse (str "snabb's sci.core refuses " s ": no interop"))
      (and (> (count nm) 1) (clojure.string/ends-with? nm "."))
      (when-not (throwable-class (subs nm 0 (dec (count nm)))) (refuse (str "Unable to resolve classname: " (subs nm 0 (dec (count nm)))))))))

(defn- check
  "FORM, as read or as a sandbox macro returned it, refused if it names
  anything outside CTX: quoted forms are data and pass."
  [ctx form]
  (cond
    (symbol? form) (check-symbol ctx form)
    (seq? form) (let [h (first form)]
                  (cond (= 'quote h) nil
                        ;; (new Exception ...) as (Exception. ...)
                        (and (= 'new h) (symbol? (second form)) (throwable-class (name (second form))))
                        (run! #(check ctx %) (nnext form))
                        :else (run! #(check ctx %) form)))
    (map? form) (run! (fn [[k v]] (check ctx k) (check ctx v)) form)
    (coll? form) (run! #(check ctx %) form))
  form)

;; ---------------------------------------------------------------- evaluation

(defn- unprefix
  "FORM with CTX's host namespace prefix taken off keywords and symbols the
  reader qualified (::kw, syntax quote), so they name the context's
  namespaces as SCI's do: :user/kw, user/f. Built anew only when it has one."
  [ctx form]
  (let [p (str "sci.c" (:id ctx) ".")
        ours? (fn [x] (some-> (namespace x) (clojure.string/starts-with? p)))
        has? (fn has? [f] (cond (or (keyword? f) (symbol? f)) (ours? f)
                                (map? f) (some (fn [[k v]] (or (has? k) (has? v))) f)
                                (coll? f) (some has? f)))
        walk (fn walk [f]
               (cond (keyword? f) (if (ours? f) (keyword (subs (namespace f) (count p)) (name f)) f)
                     (symbol? f) (if (ours? f) (with-meta (symbol (subs (namespace f) (count p)) (name f)) (meta f)) f)
                     (seq? f) (with-meta (apply list (map walk f)) (meta f))
                     (vector? f) (with-meta (mapv walk f) (meta f))
                     (map? f) (with-meta (into (empty f) (map (fn [[k v]] [(walk k) (walk v)])) f) (meta f))
                     (set? f) (with-meta (into (empty f) (map walk) f) (meta f))
                     :else f))]
    (if (has? form) (walk form) form)))

(defn -current-ctx
  "The context whose namespace is *ns*. Public for the expansion of the
  sandbox's defmacro; the check refuses sci.core names in sandbox code."
  []
  (or (get @by-ns (ns-name *ns*)) (refuse "sci.core: not inside a sci.core context")))

(defn- eval-in [ctx form]
  (check ctx form)
  (clojure.core/eval form))

(defn- eval-reader [ctx rdr]
  (let [eof (Object.)]
    (loop [v nil]
      (let [form (binding [*read-eval* false *data-readers* {} *default-data-reader-fn* nil]
                   (clojure.core/read {:eof eof} rdr))]
        (if (identical? eof form) v (recur (eval-in ctx (unprefix ctx form))))))))

(defn eval-string*
  "Evaluate the forms of S in CTX's user namespace, returning the last value."
  [ctx s]
  (binding [*ns* (ensure-ns! ctx 'user)]
    (eval-reader ctx (java.io.PushbackReader. (java.io.StringReader. s)))))

(defn eval-string
  "Evaluate S in a fresh context made from OPTS."
  ([s] (eval-string s nil))
  ([s opts] (eval-string* (init opts) s)))

(defn eval-form "Evaluate FORM in CTX's user namespace." [ctx form]
  (binding [*ns* (ensure-ns! ctx 'user)] (eval-in ctx form)))

;; ---------------------------------------------------------------- inside a context
;; What the sandbox gets in place of clojure.core's own.

(defn- sb-eval [form] (eval-in (-current-ctx) form))

(defn- sb-load-string [s] (eval-reader (-current-ctx) (java.io.PushbackReader. (java.io.StringReader. s))))

(defn- sb-read-string
  ([s] (sb-read-string {} s))
  ([opts s] (unprefix (-current-ctx) (binding [*read-eval* false *data-readers* {} *default-data-reader-fn* nil] (clojure.core/read-string opts s)))))

(defn- sb-in-ns [sym]
  (let [n (ensure-ns! (-current-ctx) sym)]
    (set! *ns* n)
    n))

(defn- sb-require [& specs]
  (let [ctx (-current-ctx)]
    (doseq [spec specs
            :let [[lib & {:keys [as refer]}] (if (sequential? spec) spec [spec])
                  host (cond (= 'clojure.core lib) (find-ns lib)
                             (contains? libs-allowed lib) (do (clojure.core/require lib) (find-ns lib))
                             (contains? @(:nss ctx) (host-name ctx lib)) (find-ns (host-name ctx lib))
                             :else (throw (Exception. (str "Could not find namespace " lib "."))))]]
      (when as (add-alias! *ns* as host))
      (doseq [s (if (= :all refer) (get libs-allowed lib) refer)]
        (let [v (if (host-lib? lib)
                  (when (contains? (if (= 'clojure.core lib) core-allowed (get libs-allowed lib)) s) (clojure.core/resolve (symbol (str lib) (str s))))
                  (get (ns-interns host) s))]
          (when-not v (throw (IllegalAccessError. (str s " does not exist"))))
          (snabb.impl/def-class* s v))))
    nil))

(defn- publics-of
  "The vars a sandbox sees in the namespace SYM names: a context's own
  namespace's publics (or every intern with ALL), or an allowlisted
  library's allowlist."
  [sym all]
  (let [ctx (-current-ctx)
        sym (if (instance? clojure.lang.Namespace sym) (symbol (subs (str (ns-name sym)) (count (str "sci.c" (:id ctx) ".")))) sym)]
    (cond (contains? @(:nss ctx) (host-name ctx sym)) ((if all ns-interns ns-publics) (find-ns (host-name ctx sym)))
          (= 'clojure.core sym) (into {} (for [s core-allowed] [s (clojure.core/resolve (symbol "clojure.core" (name s)))]))
          (contains? libs-allowed sym) (do (clojure.core/require sym)
                                           (into {} (for [s (get libs-allowed sym)] [s (clojure.core/resolve (symbol (str sym) (name s)))])))
          :else (throw (Exception. (str "No namespace: " sym " found"))))))

(defn- sb-ns-publics [sym] (publics-of sym false))
(defn- sb-ns-interns [sym] (publics-of sym true))

(defn- sb-derive
  "derive with a hierarchy of the sandbox's own: the 2-arity would write the
  host's global hierarchy."
  ([_ _] (refuse "snabb's sci.core: derive needs a hierarchy (the global one is the host's)"))
  ([h tag parent] (derive h tag parent)))

(defn- sb-underive
  ([_ _] (refuse "snabb's sci.core: underive needs a hierarchy (the global one is the host's)"))
  ([h tag parent] (underive h tag parent)))

(defn- sb-resolve [sym]
  (let [ctx (-current-ctx)]
    (try (check-symbol ctx sym)
         (let [v (if (namespace sym) (clojure.core/resolve sym) (get (ns-map *ns*) sym))]
           (when (var? v) v))
         (catch clojure.lang.ExceptionInfo _ nil))))

(defn -guard-macro!
  "Make V's macro check what it returns against CTX before the analyzer
  sees it, as code the context wrote."
  [ctx v]
  (let [f @v]
    (alter-var-root v (constantly (fn [form env & args] (check ctx (apply f form env args)))))
    (snabb.impl/set-macro* v)
    v))

(clojure.core/defmacro sb-defmacro [name & decl]
  `(do (clojure.core/defmacro ~name ~@decl)
       (-guard-macro! (-current-ctx) (var ~name))))

(defn- shim-vars []
  {'eval #'sb-eval 'load-string #'sb-load-string 'read-string #'sb-read-string 'in-ns #'sb-in-ns
   'require #'sb-require 'resolve #'sb-resolve 'defmacro #'sb-defmacro
   'ns-publics #'sb-ns-publics 'ns-interns #'sb-ns-interns 'derive #'sb-derive 'underive #'sb-underive})
