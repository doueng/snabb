;; clojure.tools.reader.reader-types over snabb's readers: every one is
;; a pushback reader that knows its line.
(ns clojure.tools.reader.reader-types)

(defn string-reader [s] (java.io.StringReader. s))
(defn string-push-back-reader ([s] (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. s))) ([s _buf] (string-push-back-reader s)))
(defn push-back-reader ([rdr] (if (instance? java.io.PushbackReader rdr) rdr (clojure.lang.LineNumberingPushbackReader. rdr))) ([rdr _buf] (push-back-reader rdr)))
(defn indexing-push-back-reader ([s-or-rdr] (if (string? s-or-rdr) (string-push-back-reader s-or-rdr) (push-back-reader s-or-rdr))) ([s-or-rdr _buf] (indexing-push-back-reader s-or-rdr)) ([s-or-rdr _buf _file] (indexing-push-back-reader s-or-rdr)))
(defn source-logging-push-back-reader ([s-or-rdr] (indexing-push-back-reader s-or-rdr)) ([s-or-rdr _buf] (indexing-push-back-reader s-or-rdr)) ([s-or-rdr _buf _file] (indexing-push-back-reader s-or-rdr)))
(defn input-stream-push-back-reader ([is] (push-back-reader (java.io.InputStreamReader. is))) ([is _buf] (input-stream-push-back-reader is)))
(defn read-char [rdr] (let [c (.read rdr)] (when-not (neg? c) (char c))))
(defn unread [rdr _c] (.unread rdr) nil)
(defn peek-char [rdr] (let [c (.read rdr)] (when-not (neg? c) (.unread rdr) (char c))))
(defn get-line-number [rdr] (.getLineNumber rdr))
(defn get-column-number [_rdr] 1)
(defn get-file-name [_rdr] nil)
(defn indexing-reader? [_rdr] true)
(defn line-start? [_rdr] false)
