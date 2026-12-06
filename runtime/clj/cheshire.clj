;; cheshire.core: JSON in and out, on the parser and generator of
;; lib_json.zig. Values JSON has no form for go through encode-other:
;; dates, instants, UUIDs and the encoders added with
;; cheshire.generate/add-encoder.
(ns cheshire.core
  (:require [clojure.java.io :as io]))

(def ^:dynamic *date-format* "yyyy-MM-dd'T'HH:mm:ss'Z'")

(def encoders (atom {}))

(defn- date-str [d fmt]
  (.format (java.time.format.DateTimeFormatter/ofPattern fmt)
           (java.time.ZonedDateTime/ofInstant (java.time.Instant/ofEpochMilli (.getTime d)) (java.time.ZoneId/of "UTC"))))

(defn- encoder-for [x]
  (let [es @encoders]
    (when (seq es)
      (some (fn [[c f]] (when (instance? c x) f)) es))))

(defn- cannot [x]
  (throw (com.fasterxml.jackson.core.JsonGenerationException.
          (str "Cannot JSON encode object of class: " (class x) ": " x))))

(defn- encode-other [opts]
  (fn [x]
    (if-let [f (encoder-for x)]
      (f x opts)
      (cond
        (instance? java.util.Date x) (date-str x (or (:date-format opts) *date-format*))
        (instance? java.util.UUID x) (str x)
        (.startsWith (.getName (class x)) "java.time.") (str x)
        (map? x) (into {} x)
        (coll? x) (seq x)
        (instance? Iterable x) (seq x)
        (instance? java.util.Map x) (into {} x)
        :else (cannot x)))))

(defn generate-string
  "Returns a JSON-encoding String for the given Clojure object. Takes an
  optional date format string that Date objects will be encoded with."
  ([obj] (generate-string obj nil))
  ([obj opt-map]
   (let [opts (if (string? opt-map) {:date-format opt-map} opt-map)]
     (snabb.impl/json-generate* obj (:pretty opts) (:escape-non-ascii opts) (:key-fn opts) (encode-other opts)))))

(defn generate-stream
  "Returns a BufferedWriter for the given Clojure object with the JSON-encoded
  data written to the writer."
  ([obj writer] (generate-stream obj writer nil))
  ([obj writer opt-map]
   (.write writer (generate-string obj opt-map))
   (.flush writer)
   writer))

(defn- array-first? [s]
  (let [n (count s)]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt s i)]
          (case c
            (\space \tab \newline \return) (recur (inc i))
            (= c \[)))))))

(defn- coerce-key-fn [key-fn]
  (if (identical? key-fn keyword) true key-fn))

(defn parse-string
  "Returns the Clojure object corresponding to the given JSON-encoded string.
  An optional key-fn argument can be either true (to coerce keys to keywords),
  false to leave them as strings, or a function to provide custom coercion."
  ([string] (parse-string string nil nil))
  ([string key-fn] (parse-string string key-fn nil))
  ([string key-fn array-coerce-fn]
   (when string
     (let [s (str string) kf (coerce-key-fn key-fn)]
       (if (array-first? s)
         (lazy-seq (snabb.impl/json-parse1* s kf))
         (snabb.impl/json-parse1* s kf))))))

(defn parse-string-strict
  ([string] (parse-string-strict string nil nil))
  ([string key-fn] (parse-string-strict string key-fn nil))
  ([string key-fn array-coerce-fn]
   (when string (snabb.impl/json-parse1* (str string) (coerce-key-fn key-fn)))))

(defn parse-stream
  "Returns the Clojure object corresponding to the given reader, reader must
  implement BufferedReader."
  ([rdr] (parse-stream rdr nil nil))
  ([rdr key-fn] (parse-stream rdr key-fn nil))
  ([rdr key-fn array-coerce-fn]
   (when rdr (snabb.impl/json-parse1* (slurp rdr) (coerce-key-fn key-fn)))))

(defn parse-stream-strict
  ([rdr] (parse-stream rdr nil nil))
  ([rdr key-fn] (parse-stream rdr key-fn nil))
  ([rdr key-fn array-coerce-fn] (parse-stream rdr key-fn array-coerce-fn)))

(defn- parsed-from [s kf pos]
  (lazy-seq
   (when-let [[v end] (snabb.impl/json-parse* s kf pos)]
     (cons v (parsed-from s kf end)))))

(defn parsed-seq
  "Returns a lazy seq of Clojure objects corresponding to the JSON read from
  the given reader."
  ([reader] (parsed-seq reader nil nil))
  ([reader key-fn] (parsed-seq reader key-fn nil))
  ([reader key-fn array-coerce-fn]
   (when reader (parsed-from (slurp reader) (coerce-key-fn key-fn) 0))))

(def encode generate-string)
(def encode-stream generate-stream)
(def decode parse-string)
(def decode-strict parse-string-strict)
(def decode-stream parse-stream)
