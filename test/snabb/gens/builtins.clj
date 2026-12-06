(ns snabb.gens.builtins
  "Generators only: programs that call the built-ins scripts use most
  (usage/usage.edn) on typed arguments. A program is source text, one call
  or a short pipeline. Judging is in snabb.props.diff. Edit this file to
  explore more; never the properties."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]))

;; Argument kinds, each a generator of source text.
(def small-int (gen/fmap str (gen/choose -20 20)))
(def nat (gen/fmap str (gen/choose 0 12)))
(def num (gen/one-of [small-int (gen/elements ["1.5" "-0.25" "1/3" "0" "100N" "2.0"])]))
(def kw (gen/elements [":a" ":b" ":c" ":k/x" ":zz"]))
(def strg (gen/fmap pr-str (gen/elements ["" "a" "ab c" "Hello, World" " x " "a,b,,c" "line1\nline2" "ÅÄÖ" "12-34" "x.y.z"])))
(def scalar (gen/one-of [small-int kw strg (gen/elements ["nil" "true" "false" "\\a" "'s"])]))
(def int-vec (gen/fmap #(str "[" (str/join " " %) "]") (gen/vector small-int 0 7)))
(def any-vec (gen/fmap #(str "[" (str/join " " %) "]") (gen/vector scalar 0 6)))
(def int-list (gen/fmap #(str "'(" (str/join " " %) ")") (gen/vector small-int 0 6)))
(def kw-map (gen/fmap #(str "{" (str/join " " (map (fn [[k v]] (str k " " v)) %)) "}")
                      (gen/fmap (fn [kvs] (into (sorted-map) kvs)) (gen/vector (gen/tuple kw scalar) 0 5))))
(def int-set (gen/fmap #(str "#{" (str/join " " (distinct %)) "}") (gen/vector small-int 0 6)))
(def ints (gen/one-of [int-vec int-list (gen/fmap #(str "(range " % ")") nat) int-set]))
(def coll (gen/one-of [int-vec any-vec int-list kw-map int-set (gen/elements ["nil" "[]" "{}" "()" "(range 5)"])]))
(def fn-int (gen/elements ["inc" "dec" "-" "#(* % 3)" "#(quot % 2)" "str" "(constantly 1)" "identity"]))
(def pred-int (gen/elements ["even?" "odd?" "pos?" "neg?" "zero?" "#(> % 3)" "nil?" "some?" "integer?"]))
(def fn-2 (gen/elements ["+" "*" "max" "min" "-" "vector" "list" "str"]))
(def key-fn (gen/elements ["identity" "-" "str" "#(mod % 3)" "even?"]))

(def signatures
  "Built-in -> argument kinds, one vector per arity tried. The most used
  pure functions of clojure.core and clojure.string."
  {"str" [[scalar scalar] [scalar] [coll scalar]] "=" [[coll coll] [scalar scalar] [num num]]
   "count" [[coll] [strg]] "first" [[coll] [strg]] "second" [[coll]] "last" [[coll]] "rest" [[coll]] "next" [[coll]]
   "seq" [[coll] [strg]] "vec" [[coll] [strg]] "set" [[coll]] "into" [[coll coll] [(gen/return "[]") ints] [(gen/return "{}") (gen/return "[[:a 1] [:b 2]]")]]
   "conj" [[coll scalar] [int-vec small-int small-int]] "cons" [[scalar coll]] "concat" [[coll coll] [ints ints ints]]
   "assoc" [[kw-map kw scalar] [int-vec nat small-int]] "dissoc" [[kw-map kw] [kw-map kw kw]]
   "get" [[kw-map kw] [int-vec nat] [kw-map kw scalar] [strg nat]] "get-in" [[(gen/return "{:a {:b [1 2 3]}}") (gen/elements ["[:a :b 1]" "[:a]" "[:x :y]" "[]"])]]
   "contains?" [[kw-map kw] [int-set small-int] [int-vec nat]] "keys" [[kw-map]] "vals" [[kw-map]]
   "select-keys" [[kw-map (gen/return "[:a :b]")]] "merge" [[kw-map kw-map] [kw-map kw-map kw-map]] "zipmap" [[int-vec int-vec]]
   "update" [[kw-map kw (gen/elements ["str" "vector" "some?"])]] "map" [[fn-int ints] [fn-2 ints ints]] "filter" [[pred-int ints]]
   "remove" [[pred-int ints]] "keep" [[(gen/elements ["#(when (even? %) %)" "identity"]) ints]] "mapcat" [[(gen/elements ["#(vector % %)" "#(range %)"]) (gen/return "[1 2 3]")]]
   "reduce" [[fn-2 ints] [fn-2 small-int ints]] "apply" [[fn-2 ints]] "some" [[pred-int ints]] "every?" [[pred-int ints]]
   "not-any?" [[pred-int ints]] "take" [[nat ints]] "drop" [[nat ints]] "take-while" [[pred-int ints]] "drop-while" [[pred-int ints]]
   "take-last" [[nat ints]] "butlast" [[ints]] "reverse" [[coll]] "sort" [[ints] [(gen/return "[\"b\" \"a\" \"C\"]")]] "sort-by" [[key-fn ints]]
   "distinct" [[ints]] "dedupe" [[ints]] "frequencies" [[ints] [strg]] "group-by" [[key-fn ints]] "partition" [[(gen/elements ["1" "2" "3"]) ints]]
   "partition-all" [[(gen/elements ["1" "2" "3"]) ints]] "partition-by" [[key-fn ints]] "interpose" [[scalar ints]] "interleave" [[ints ints]]
   "flatten" [[(gen/return "[1 [2 [3 [4]] 5] '(6)]")] [coll]] "range" [[nat] [small-int small-int] [small-int small-int (gen/elements ["1" "2" "-1" "3"])]]
   "repeat" [[nat scalar]] "nth" [[int-vec nat] [int-vec nat scalar]] "max" [[num num] [num num num]] "min" [[num num]] "+" [[num num] [num num num]]
   "-" [[num num] [num]] "*" [[num num]] "/" [[num num]] "quot" [[small-int (gen/elements ["1" "2" "-3" "7"])]] "mod" [[small-int (gen/elements ["1" "2" "-3" "7"])]]
   "rem" [[small-int (gen/elements ["2" "-3" "7"])]] "inc" [[num]] "dec" [[num]] "abs" [[num]] "<" [[num num] [num num num]] "<=" [[num num]] "compare" [[scalar scalar] [num num]]
   "name" [[kw] [strg] [(gen/return "'a/b")]] "namespace" [[kw]] "keyword" [[strg] [strg strg]] "symbol" [[strg]] "pr-str" [[coll] [scalar scalar]] "prn-str" [[coll]]
   "subs" [[(gen/return "\"hello world\"") (gen/elements ["0" "3" "11"])] [(gen/return "\"hello world\"") (gen/return "2") (gen/elements ["5" "11"])]]
   "format" [[(gen/elements ["\"%s-%s\"" "\"%d items\"" "\"%5s|\"" "\"%-4s|\"" "\"%.2f\"" "\"%x\"" "\"%03d\""]) small-int small-int]]
   "parse-long" [[(gen/elements ["\"42\"" "\"-7\"" "\"x\"" "\"1.5\"" "\"\"" "\" 3\""])]] "parse-double" [[(gen/elements ["\"1.5\"" "\"1e3\"" "\"x\"" "\"NaN\""])]]
   "boolean" [[scalar]] "not" [[scalar]] "nil?" [[scalar]] "some?" [[scalar]] "empty?" [[coll]] "not-empty" [[coll]] "empty" [[coll]]
   "string?" [[scalar]] "keyword?" [[scalar]] "map?" [[coll]] "vector?" [[coll]] "seq?" [[coll]] "coll?" [[coll] [scalar]] "sequential?" [[coll]]
   "identity" [[coll]] "hash-map" [[kw scalar kw scalar]] "hash-set" [[small-int small-int small-int]] "list" [[scalar scalar]] "vector" [[scalar scalar]]
   "max-key" [[(gen/return "count") (gen/return "\"ab\"") (gen/return "\"c\"")]] "juxt" [[(gen/return "first") (gen/return "count")]]
   "clojure.string/join" [[ints] [strg ints] [(gen/return "\", \"") any-vec]] "clojure.string/split" [[strg (gen/elements ["#\",\"" "#\"\\s+\"" "#\"\"" "#\"-\""])] [strg (gen/return "#\",\"") (gen/elements ["2" "-1"])]]
   "clojure.string/replace" [[strg (gen/elements ["\"a\"" "#\"[a-z]\"" "\\a"]) (gen/elements ["\"X\"" "\"$0$0\""])] [strg (gen/return "#\"(\\w)(\\w)\"") (gen/return "\"$2$1\"")]]
   "clojure.string/trim" [[strg]] "clojure.string/triml" [[strg]] "clojure.string/trimr" [[strg]] "clojure.string/blank?" [[strg] [(gen/return "nil")]]
   "clojure.string/includes?" [[strg strg]] "clojure.string/starts-with?" [[strg strg]] "clojure.string/ends-with?" [[strg strg]]
   "clojure.string/upper-case" [[strg]] "clojure.string/lower-case" [[strg]] "clojure.string/capitalize" [[strg]] "clojure.string/split-lines" [[strg]]
   "clojure.string/index-of" [[strg strg]] "clojure.string/last-index-of" [[strg strg]] "clojure.string/reverse" [[strg]] "clojure.string/escape" [[strg (gen/return "{\\a \"A\"}")]]
   "re-find" [[(gen/elements ["#\"\\d+\"" "#\"(\\w)(\\w)?\"" "#\"^a\""]) strg]] "re-seq" [[(gen/elements ["#\"\\w+\"" "#\"\\d\"" "#\"(.)\\1\""]) strg]] "re-matches" [[(gen/elements ["#\"a.*\"" "#\"(\\d+)-(\\d+)\""]) strg]]})

(def call
  "One call of a built-in from the table, as source text."
  (gen/bind (gen/elements (sort (keys signatures)))
            (fn [f] (gen/bind (gen/elements (get signatures f))
                              (fn [kinds] (gen/fmap #(str "(" f " " (str/join " " %) ")") (apply gen/tuple kinds)))))))

(def pipeline
  "A short ->> pipeline over ints, to reach laziness and chaining."
  (gen/fmap (fn [[src steps]] (str "(->> " src " " (str/join " " steps) " (into []))"))
            (gen/tuple ints (gen/vector (gen/one-of [(gen/fmap #(str "(map " % ")") fn-int)
                                                     (gen/fmap #(str "(filter " % ")") pred-int)
                                                     (gen/fmap #(str "(take " % ")") nat)
                                                     (gen/fmap #(str "(drop " % ")") nat)
                                                     (gen/return "(distinct)") (gen/return "(sort)")])
                                        1 4))))

(def program (gen/frequency [[4 call] [1 pipeline]]))
