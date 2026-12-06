;; clojure.java.io over snabb's host classes (clj/host.clj): files and
;; URLs, and readers and writers on files. A reader on a file holds its
;; whole text; a writer writes through to the file.
(ns clojure.java.io
  (:require [clojure.string :as str]))

(defprotocol Coercions
  (as-file [x] "Coerce argument to a file.")
  (as-url [x] "Coerce argument to a URL."))

(extend-protocol Coercions
  nil
  (as-file [_] nil)
  (as-url [_] nil)
  String
  (as-file [s] (java.io.File. s))
  (as-url [s] (java.net.URL. s))
  java.io.File
  (as-file [f] f)
  (as-url [f] (.toURL (.toURI f)))
  java.net.URL
  (as-url [u] u)
  (as-file [u]
    (if (= "file" (.getProtocol u))
      (java.io.File. (.getPath u))
      (throw (IllegalArgumentException. (str "Not a file: " u)))))
  java.net.URI
  (as-url [u] (.toURL u))
  (as-file [u] (as-file (.toURL u))))

(defn as-relative-path
  "Take an as-file-able thing and return a string if it is a relative path, else IllegalArgumentException."
  [x]
  (let [f (as-file x)]
    (if (.isAbsolute f)
      (throw (IllegalArgumentException. (str f " is not a relative path")))
      (.getPath f))))

(defn file
  "Returns a java.io.File, passing each arg to as-file. Multiple-arg
  versions treat the first argument as parent and subsequent args as
  children relative to the parent."
  ([arg] (as-file arg))
  ([parent child] (java.io.File. ^java.io.File (as-file parent) ^String (as-relative-path child)))
  ([parent child & more] (reduce file (file parent child) more)))

(defn- reader? [x] (instance? java.io.Reader x))
(defn- writer? [x] (instance? StringBuilder x))
(defn- url-string? [x] (and (string? x) (re-find #"^(https?|jar|file):" x)))

(defn- http-stream
  "The body of a GET of an http(s) URL as an input stream, as a
  URLConnection gives it; an error status is an IOException."
  [u]
  (let [client (java.net.http.HttpClient/newBuilder)
        _ (.followRedirects client (java.net.http.HttpClient$Redirect/valueOf "NORMAL"))
        res (.send (.build client) (.build (.header (java.net.http.HttpRequest/newBuilder (java.net.URI. (str u))) "User-Agent" "Java/25.0.4"))
                   (java.net.http.HttpResponse$BodyHandlers/ofInputStream))
        status (.statusCode res)]
    (cond (= 404 status) (throw (java.io.FileNotFoundException. (str u)))
          (>= status 400) (throw (java.io.IOException. (str "Server returned HTTP response code: " status " for URL: " u)))
          :else (.body res))))

(declare input-stream)

(defn reader
  "Attempts to coerce its argument into an open java.io.Reader."
  [x & opts]
  (cond (reader? x) x
        (instance? java.io.File x) (java.io.BufferedReader. (java.io.FileReader. x))
        (instance? java.io.InputStream x) (java.io.BufferedReader. (java.io.InputStreamReader. x))
        (bytes? x) (java.io.BufferedReader. (java.io.StringReader. (String. ^bytes x)))
        (snabb.impl/method* x :getInputStream) (reader (.getInputStream x))
        (string? x) (cond (re-find #"^https?:" x) (java.io.BufferedReader. (java.io.InputStreamReader. (http-stream x)))
                          (re-find #"^jar:" x) (throw (java.io.IOException. (str "snabb cannot open jar URLs: " x)))
                          :else (java.io.BufferedReader. (java.io.FileReader. (if (str/starts-with? x "file:") (subs x 5) x))))
        (instance? java.net.URL x) (reader (str x))
        (instance? java.net.URI x) (reader (str x))
        :else (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as a Reader.")))))

(defn writer
  "Attempts to coerce its argument into an open java.io.Writer."
  [x & opts]
  (let [{:keys [append]} (apply hash-map opts)]
    (cond (writer? x) x
          (instance? java.io.File x) (snabb.impl/file-writer* (.getPath x) append)
          (string? x) (snabb.impl/file-writer* x append)
          ;; A child's stdin (clj/process.clj): a writer straight to its pipe.
          (instance? snabb.process/PipeOutputStream x) (snabb.impl/fd-writer* (snabb.process/take-fd! x))
          (instance? java.io.OutputStream x) (java.io.OutputStreamWriter. x (or (:encoding (apply hash-map opts)) "UTF-8"))
          (snabb.impl/method* x :write) x
          :else (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as a Writer."))))))

(defn input-stream
  "Attempts to coerce its argument into an open java.io.InputStream."
  [x & opts]
  (cond (instance? java.io.InputStream x) x
        (bytes? x) (java.io.ByteArrayInputStream. x)
        (instance? java.io.File x) (java.io.BufferedInputStream. (java.io.FileInputStream. x))
        (url-string? x) (if (re-find #"^https?:" x) (http-stream x) (input-stream (java.io.File. (subs x 5))))
        (string? x) (java.io.BufferedInputStream. (java.io.FileInputStream. x))
        (instance? java.net.URL x) (input-stream (str x))
        (instance? java.net.URI x) (input-stream (str x))
        (snabb.impl/method* x :getInputStream) (.getInputStream x)
        :else (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as an InputStream.")))))

(defn output-stream
  "Attempts to coerce its argument into an open java.io.OutputStream."
  [x & opts]
  (let [{:keys [append]} (apply hash-map opts)]
    (cond (instance? java.io.OutputStream x) x
          (instance? java.io.File x) (java.io.BufferedOutputStream. (java.io.FileOutputStream. x (boolean append)))
          (string? x) (java.io.BufferedOutputStream. (java.io.FileOutputStream. (if (str/starts-with? x "file:") (subs x 5) x) (boolean append)))
          (instance? java.net.URL x) (output-stream (.getPath x) :append append)
          (snabb.impl/method* x :getOutputStream) (.getOutputStream x)
          :else (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as an OutputStream."))))))

(declare copy-text)

(defn copy
  "Copies input to output: input a String, File, Reader, InputStream or
  byte array; output a File, Writer or OutputStream. Bytes go to an
  OutputStream as they are, text as UTF-8."
  [input output & opts]
  (if (instance? java.io.OutputStream output)
    (let [bs (cond (bytes? input) input
                   (instance? java.io.InputStream input) (.readAllBytes input)
                   (instance? java.io.File input) (.readAllBytes (java.io.FileInputStream. input))
                   (string? input) (.getBytes input "UTF-8")
                   (reader? input) (.getBytes (snabb.impl/reader-rest* input) "UTF-8")
                   :else (.getBytes (slurp input) "UTF-8"))]
      (.write output bs)
      (.flush output)
      nil)
    (copy-text input output)))

(defn- copy-text [input output]
  (if (and (instance? java.io.File output) (or (bytes? input) (instance? java.io.InputStream input) (instance? java.io.File input)))
    (with-open [o (java.io.FileOutputStream. output)] (copy input o))
    (let [text (cond (string? input) input
                     (reader? input) (snabb.impl/reader-rest* input)
                     (bytes? input) (String. input)
                     :else (slurp input))]
      (if (writer? output)
        (.write output text)
        (with-open [w (writer output)] (.write w text)))
      nil)))

(defn make-parents
  "Given the same arg(s) as for file, creates all parent directories of
  the file they represent."
  [f & more]
  (when-let [parent (.getParentFile ^java.io.File (apply file f more))]
    (.mkdirs parent)))

(defn delete-file
  "Delete file f. If silently is nil or false, raise an exception on failure, else return the value of silently."
  [f & [silently]]
  (or (.delete (file f))
      silently
      (throw (java.io.IOException. (str "Couldn't delete " f)))))

(defn resource
  "Returns the URL for a named resource on the classpath, or nil."
  ([n] (some (fn [dir]
               ;; Under the entry made absolute and normal, as bb's classpath is.
               (let [f (java.io.File. (str (.normalize (.toAbsolutePath (.toPath (java.io.File. dir))))) n)]
                 (when (.exists f) (.toURL (.toURI (.getAbsoluteFile f))))))
             (snabb.impl/classpath*)))
  ([n _loader] (resource n)))
