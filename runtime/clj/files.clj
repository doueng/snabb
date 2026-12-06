;; java.nio.file.Files and its attribute classes over lib_fs natives: the
;; calls scripts make before babashka.fs (stage 4 grows this to the effects
;; corpus). Paths are snabb.host's UnixPath; a missing file is
;; NoSuchFileException with the path as given, as in Java.
(ns snabb.files
  (:require [snabb.host :refer [defhost new*]]))

(defn- pstr [p]
  (cond (string? p) p
        (instance? java.io.File p) (.getPath p)
        :else (str p)))

(defn- abs [p] (snabb.host/absolute* (pstr p)))

(defn- follow? [opts]
  (not-any? #(= "NOFOLLOW_LINKS" (str %)) (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts)))

(defn- stat
  ([p] (stat p true))
  ([p follow] (snabb.impl/file-stat* (abs p) follow)))

(defn- stat! [p follow]
  (or (stat p follow) (throw (java.nio.file.NoSuchFileException. (pstr p)))))

;; ---------------------------------------------------------------- options

(def OpenOption (snabb.host/interface* "java.nio.file.OpenOption"))
(def CopyOption (snabb.host/interface* "java.nio.file.CopyOption"))
(def FileAttribute (snabb.host/interface* "java.nio.file.attribute.FileAttribute"))
(def FileVisitOption (snabb.host/interface* "java.nio.file.FileVisitOption"))

(snabb.host/defenum StandardOpenOption "java.nio.file.StandardOpenOption"
  ["READ" "WRITE" "APPEND" "TRUNCATE_EXISTING" "CREATE" "CREATE_NEW" "DELETE_ON_CLOSE" "SPARSE" "SYNC" "DSYNC"])

(snabb.host/defenum StandardCopyOption "java.nio.file.StandardCopyOption"
  ["REPLACE_EXISTING" "COPY_ATTRIBUTES" "ATOMIC_MOVE"])

(defhost LinkOption "java.nio.file.LinkOption" [nm]
  {:ifaces [OpenOption CopyOption]}
  (toString [_] nm)
  (name [_] nm))

(snabb.impl/host-statics!* LinkOption {"NOFOLLOW_LINKS" (new* LinkOption "NOFOLLOW_LINKS")})

;; ---------------------------------------------------------------- FileTime

(defhost FileTime "java.nio.file.attribute.FileTime" [ms]
  {:ifaces [Comparable]}
  (toMillis [_] ms)
  (toInstant [_] (java.time.Instant/ofEpochMilli ms))
  (compareTo [_ o] (compare ms (.toMillis o)))
  (equals [_ o] (and (instance? FileTime o) (= ms (.toMillis o))))
  (hashCode [_] (hash ms))
  (toString [_] (str (java.time.Instant/ofEpochMilli ms))))

(snabb.impl/host-statics!*
 FileTime
 {"fromMillis" (fn [ms] (new* FileTime ms))
  "from" (fn ([inst] (new* FileTime (.toEpochMilli inst)))
             ([n unit] (new* FileTime (.toMillis unit n))))})

;; ---------------------------------------------------------------- principals

(def UserPrincipal (snabb.host/interface* "java.nio.file.attribute.UserPrincipal"))
(def GroupPrincipal (snabb.host/interface* "java.nio.file.attribute.GroupPrincipal"))

(defn- id-names [file]
  (into {} (keep (fn [line] (let [[nm _ id] (clojure.string/split line #":")]
                              (when-let [n (some-> id parse-long)] [n nm]))))
        (some-> (snabb.impl/file-read-bytes* file) (String. "UTF-8") clojure.string/split-lines)))

(defhost User "sun.nio.fs.UnixUserPrincipals$User" [id nm]
  {:ifaces [UserPrincipal]}
  (getName [_] nm)
  (toString [_] nm)
  (equals [_ o] (and (instance? User o) (= id (snabb.impl/field* o 0))))
  (hashCode [_] (hash id)))

(defhost Group "sun.nio.fs.UnixUserPrincipals$Group" [id nm]
  {:ifaces [GroupPrincipal UserPrincipal]}
  (getName [_] nm)
  (toString [_] nm)
  (equals [_ o] (and (instance? Group o) (= id (snabb.impl/field* o 0))))
  (hashCode [_] (hash id)))

(defn- user [uid] (new* User uid (get (id-names "/etc/passwd") uid (str uid))))
(defn- group [gid] (new* Group gid (get (id-names "/etc/group") gid (str gid))))

;; ---------------------------------------------------------------- permissions

(snabb.host/defenum PosixFilePermission "java.nio.file.attribute.PosixFilePermission"
  ["OWNER_READ" "OWNER_WRITE" "OWNER_EXECUTE" "GROUP_READ" "GROUP_WRITE" "GROUP_EXECUTE" "OTHERS_READ" "OTHERS_WRITE" "OTHERS_EXECUTE"])

(def ^:private perm-names ["OWNER_READ" "OWNER_WRITE" "OWNER_EXECUTE" "GROUP_READ" "GROUP_WRITE" "GROUP_EXECUTE" "OTHERS_READ" "OTHERS_WRITE" "OTHERS_EXECUTE"])

(defn- perm [nm] (java.nio.file.attribute.PosixFilePermission/valueOf nm))

(def ^:private perms-in-order (delay (mapv perm perm-names)))

(def ^:private bit-by-name (into {} (map-indexed (fn [i nm] [nm (- 8 i)]) perm-names)))

;; A file listing asks for every file's permissions (an ls of 47000
;; names), so each of the 512 modes' set and string is made once.
(def ^:private sets-by-mode
  (delay (let [ps @perms-in-order]
           (mapv (fn [mode] (set (keep-indexed (fn [i p] (when (bit-test mode (- 8 i)) p)) ps))) (range 512)))))

(def ^:private strings-by-mode
  (delay (mapv (fn [mode] (apply str (map-indexed (fn [i c] (if (bit-test mode (- 8 i)) c \-)) "rwxrwxrwx"))) (range 512))))

(defn- mode->perms [mode] (java.util.HashSet. (nth @sets-by-mode (bit-and mode 511))))

(def ^:private bit-by-perm (delay (zipmap @perms-in-order (map bit-by-name perm-names))))

(defn- perms->mode [perms]
  (let [bits @bit-by-perm]
    (reduce (fn [m p] (bit-set m (or (bits p) (bit-by-name (str p))))) 0 perms)))

(def PosixFilePermissions (snabb.impl/host-class* "java.nio.file.attribute.PosixFilePermissions" nil [] [] {}))

(snabb.impl/host-statics!*
 PosixFilePermissions
 {"toString" (fn [perms]
                 (let [m (perms->mode perms)]
                   (nth @strings-by-mode m)))
  "fromString" (fn [s]
                   (when-not (re-matches #"[r-][w-][x-][r-][w-][x-][r-][w-][x-]" (str s))
                     (throw (IllegalArgumentException. "Invalid mode")))
                   (mode->perms (reduce (fn [m [i c]] (if (= c \-) m (bit-set m (- 8 i)))) 0 (map-indexed vector s))))
  "asFileAttribute" (fn [perms] {:snabb/perms perms})})

;; ---------------------------------------------------------------- attributes

(def BasicFileAttributes (snabb.host/interface* "java.nio.file.attribute.BasicFileAttributes"))
(def PosixFileAttributes (snabb.host/interface* "java.nio.file.attribute.PosixFileAttributes"))

(defhost UnixFileAttributes "sun.nio.fs.UnixFileAttributes" [st]
  {:ifaces [PosixFileAttributes BasicFileAttributes]}
  (isRegularFile [_] (= :file (nth st 0)))
  (isDirectory [_] (= :dir (nth st 0)))
  (isSymbolicLink [_] (= :link (nth st 0)))
  (isOther [_] (= :other (nth st 0)))
  (size [_] (nth st 1))
  (lastModifiedTime [_] (new* FileTime (nth st 2)))
  (lastAccessTime [_] (new* FileTime (nth st 6)))
  (creationTime [_] (new* FileTime (nth st 2)))
  (fileKey [_] nil)
  (permissions [_] (mode->perms (nth st 3)))
  (owner [_] (user (nth st 4)))
  (group [_] (group (nth st 5))))

(def FileAttributeView (snabb.host/interface* "java.nio.file.attribute.FileAttributeView"))
(def BasicFileAttributeView (snabb.host/interface* "java.nio.file.attribute.BasicFileAttributeView"))
(def PosixFileAttributeView (snabb.host/interface* "java.nio.file.attribute.PosixFileAttributeView"))
(def UserDefinedFileAttributeView (snabb.host/interface* "java.nio.file.attribute.UserDefinedFileAttributeView"))

(defhost AttributeView "sun.nio.fs.LinuxFileAttributeView" [path follow kind]
  {:ifaces [PosixFileAttributeView BasicFileAttributeView FileAttributeView]}
  (name [_] kind)
  (readAttributes [_] (new* UnixFileAttributes (stat! path follow)))
  (setPermissions [_ perms] (snabb.impl/file-chmod* (abs path) (perms->mode perms)) nil)
  (setTimes [_ mtime _ _] (when mtime (snabb.impl/file-set-mtime* (abs path) (.toMillis mtime))) nil))

;; Extended attributes are not read: the view exists, its list is empty.
(defhost UserAttributeView "sun.nio.fs.LinuxUserDefinedFileAttributeView" [path]
  {:ifaces [UserDefinedFileAttributeView FileAttributeView]}
  (name [_] "user")
  (list [_] (java.util.ArrayList.)))

;; ---------------------------------------------------------------- directory streams

(def DirectoryStream (snabb.host/interface* "java.nio.file.DirectoryStream"))

(defhost DirStream "sun.nio.fs.UnixDirectoryStream" [entries]
  {:ifaces [DirectoryStream java.io.Closeable java.lang.Iterable]}
  (seq [_] (seq entries))
  (iterator [_] (snabb.jdk/iterator* entries))
  (forEach [_ f] (run! #(if (fn? f) (f %) (.accept f %)) entries))
  (close [_] nil))

(defn glob->regex
  "A java.nio glob as a regex: * and ? within a name, ** across, {a,b}
  alternatives and [...] classes."
  [glob]
  (loop [cs (seq glob) out "" depth 0]
    (if-let [c (first cs)]
      (let [nxt (second cs)]
        (case c
          \* (if (= nxt \*) (recur (nnext cs) (str out ".*") depth) (recur (next cs) (str out "[^/]*") depth))
          \? (recur (next cs) (str out "[^/]") depth)
          \{ (recur (next cs) (str out "(?:") (inc depth))
          \} (recur (next cs) (str out ")") (dec depth))
          \, (recur (next cs) (str out (if (pos? depth) "|" ",")) depth)
          \[ (let [[cls more] (split-with #(not= \] %) (next cs))]
                (recur (next more) (str out "[" (clojure.string/replace (apply str cls) #"^!" "^") "]") depth))
          \\ (recur (nnext cs) (str out (java.util.regex.Pattern/quote (str nxt))) depth)
          (recur (next cs) (str out (if (re-find #"[.()+|^$@%]" (str c)) (str "\\" c) c)) depth)))
      out)))

(defn- dir-entries [dir]
  (let [names (snabb.impl/file-list* (abs dir))]
    (when (nil? names)
      (if (stat dir)
        (throw (java.nio.file.NotDirectoryException. (pstr dir)))
        (throw (java.nio.file.NoSuchFileException. (pstr dir)))))
    (map #(.resolve dir %) (sort names))))

(defn- new-directory-stream
  ([dir] (new* DirStream (vec (dir-entries dir))))
  ([dir f]
   (let [keep? (if (string? f)
                 (let [re (re-pattern (glob->regex f))] #(re-matches re (str (.getFileName %))))
                 #(if (fn? f) (f %) (.accept f %)))]
     (new* DirStream (vec (filter keep? (dir-entries dir)))))))

;; ---------------------------------------------------------------- Files

(defn- read-bytes [p]
  (when-not (stat p) (throw (java.nio.file.NoSuchFileException. (pstr p))))
  (or (snabb.impl/file-read-bytes* (abs p)) (throw (java.nio.file.AccessDeniedException. (pstr p)))))

(defn- write-bytes [p bs opts]
  (let [opts (set (map str (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts)))]
    (when (and (contains? opts "CREATE_NEW") (stat p false))
      (throw (java.nio.file.FileAlreadyExistsException. (pstr p))))
    (snabb.impl/file-write-bytes* (abs p) bs (contains? opts "APPEND"))
    p))

(defn- charset-of [args]
  (or (first (filter #(not (or (some-> % class .isArray) (instance? LinkOption %))) args)) "UTF-8"))

(defn- create-directory [p]
  (cond (stat p false) (throw (java.nio.file.FileAlreadyExistsException. (pstr p)))
        (snabb.impl/file-mkdir* (abs p)) p
        :else (throw (java.nio.file.NoSuchFileException. (pstr p)))))

(defn- create-directories [p]
  (let [st (stat p)]
    (cond (= :dir (first st)) p
          st (throw (java.nio.file.FileAlreadyExistsException. (pstr p)))
          :else (do (when-let [parent (.getParent (.toAbsolutePath p))] (create-directories parent))
                    ;; Another process or fiber may make it meanwhile: as
                    ;; Java's, that is no error when a directory is there
                    ;; (T261: bbh launches failed with the wf run's path).
                    (cond (snabb.impl/file-mkdir* (abs p)) p
                          (= :dir (first (stat p))) p
                          (stat p false) (throw (java.nio.file.FileAlreadyExistsException. (pstr p)))
                          :else (throw (java.nio.file.NoSuchFileException. (pstr p))))))))

(defn- delete! [p]
  (or (snabb.impl/file-delete* (abs p))
      (if (stat p false)
        (throw (java.nio.file.DirectoryNotEmptyException. (pstr p)))
        (throw (java.nio.file.NoSuchFileException. (pstr p))))))

;; Files.copy(Path, Path) as Java's on Linux: nothing for the same file; a
;; target replaced is deleted first; the copy is created with the source's
;; mode less the umask, and under COPY_ATTRIBUTES gets its exact mode and
;; times.
(defn- copy-attributes? [opts]
  (some #(= "COPY_ATTRIBUTES" (str %)) (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts)))

(defn- copy-path [a b replace? attrs?]
  (let [[kind _ mtime mode _ _ _ dev ino] (stat! a true)
        target (stat b false)]
    (cond
      (and target (= [dev ino] (subvec target 7 9))) b
      (and target (not replace?)) (throw (java.nio.file.FileAlreadyExistsException. (pstr b)))
      :else
      (do (when target (delete! b))
          (if (= :dir kind)
            ;; mkdir's 0777 less the umask, narrowed to the source's bits.
            (do (create-directory b)
                (snabb.impl/file-chmod* (abs b) (bit-and mode (nth (stat b false) 3))))
            (snabb.impl/file-write-bytes* (abs b) (read-bytes a) false mode))
          (when attrs?
            (snabb.impl/file-chmod* (abs b) mode)
            (snabb.impl/file-set-mtime* (abs b) mtime))
          b))))

(defn- with-perms
  "P with the permissions of a PosixFilePermissions/asFileAttribute among
  ATTRS set, as Java creates it."
  [p attrs]
  (when-let [perms (some :snabb/perms (if (and (= 1 (count attrs)) (some-> (first attrs) class .isArray)) (seq (first attrs)) attrs))]
    (snabb.impl/file-chmod* (abs p) (perms->mode perms)))
  p)

(defn- attrs-by-name
  "Files.readAttributes(path, \"view:names\"): a map of attribute name to
  value, every one of the view for *."
  [st spec]
  (let [[_ view names] (re-matches #"(?:([a-z]+):)?(.*)" (str spec))
        view (or view "basic")
        a (new* UnixFileAttributes st)
        basic {"lastModifiedTime" (.lastModifiedTime a) "lastAccessTime" (.lastAccessTime a)
               "creationTime" (.creationTime a) "size" (.size a) "isRegularFile" (.isRegularFile a)
               "isDirectory" (.isDirectory a) "isSymbolicLink" (.isSymbolicLink a) "isOther" (.isOther a)
               "fileKey" (str "(dev=" (format "%x" (nth st 7)) ",ino=" (nth st 8) ")")}
        all (case view
              "basic" basic
              "posix" (assoc basic "permissions" (.permissions a) "owner" (.owner a) "group" (.group a))
              "unix" (assoc basic "permissions" (.permissions a) "owner" (.owner a) "group" (.group a)
                            "mode" (int (nth st 3)) "uid" (int (nth st 4)) "gid" (int (nth st 5))
                            "ino" (nth st 8) "dev" (nth st 7) "nlink" (int (nth st 9)))
              (throw (UnsupportedOperationException. (str "View '" view "' not available"))))
        ks (if (= "*" names) (keys all) (clojure.string/split names #","))]
    (java.util.HashMap.
     (into {} (map (fn [k] (if (contains? all k) [k (get all k)] (throw (IllegalArgumentException. (str "'" k "' not recognized")))))) ks))))

(def Files (snabb.impl/host-class* "java.nio.file.Files" nil [] [] {}))

;; probeContentType by extension, as the JDK's built-in table answers when
;; neither ~/.mime.types nor /etc/mime.types exists (as here); nil otherwise.
(def ^:private content-types
  {"txt" "text/plain" "text" "text/plain" "html" "text/html" "htm" "text/html" "css" "text/css"
   "js" "text/javascript" "csv" "text/csv" "md" "text/markdown" "xml" "application/xml"
   "json" "application/json" "pdf" "application/pdf" "zip" "application/zip" "gz" "application/gzip"
   "tar" "application/x-tar" "jar" "application/java-archive" "png" "image/png" "jpg" "image/jpeg"
   "jpeg" "image/jpeg" "gif" "image/gif" "svg" "image/svg+xml" "webp" "image/webp" "mp3" "audio/mpeg"
   "wav" "audio/x-wav" "ogg" "audio/ogg" "mp4" "video/mp4"})

(defn- probe-content-type [p]
  (let [n (str (.getFileName p)) i (clojure.string/last-index-of n ".")]
    (when (and i (< (inc i) (count n)))
      (get content-types (clojure.string/lower-case (subs n (inc i)))))))

(snabb.impl/host-statics!*
 Files
 {"exists" (fn [p & opts] (some? (stat p (follow? opts))))
  "notExists" (fn [p & opts] (nil? (stat p (follow? opts))))
  "isDirectory" (fn [p & opts] (= :dir (first (stat p (follow? opts)))))
  "isRegularFile" (fn [p & opts] (= :file (first (stat p (follow? opts)))))
  "isSymbolicLink" (fn [p] (= :link (first (stat p false))))
  "isReadable" (fn [p] (snabb.impl/file-access* (abs p) 4))
  "isWritable" (fn [p] (snabb.impl/file-access* (abs p) 2))
  "isExecutable" (fn [p] (snabb.impl/file-access* (abs p) 1))
  "isHidden" (fn [p] (clojure.string/starts-with? (str (.getFileName p)) "."))
  "isSameFile" (fn [a b] (or (= (str a) (str b)) (= (subvec (stat! a true) 7 9) (subvec (stat! b true) 7 9))))
  "size" (fn [p] (nth (stat! p true) 1))
  "probeContentType" probe-content-type
  "getLastModifiedTime" (fn [p & opts] (new* FileTime (nth (stat! p (follow? opts)) 2)))
  "setLastModifiedTime" (fn [p t] (stat! p true) (snabb.impl/file-set-mtime* (abs p) (.toMillis t)) p)
  "getPosixFilePermissions" (fn [p & opts] (mode->perms (nth (stat! p (follow? opts)) 3)))
  "setPosixFilePermissions" (fn [p perms] (stat! p true) (snabb.impl/file-chmod* (abs p) (perms->mode perms)) p)
  "getOwner" (fn [p & opts] (user (nth (stat! p (follow? opts)) 4)))
  "readAttributes" (fn [p kind & opts]
                       (let [st (stat! p (follow? opts))]
                         (if (string? kind)
                           (attrs-by-name st kind)
                           (new* UnixFileAttributes st))))
  "getFileAttributeView" (fn [p kind & opts]
                             (cond (= kind UserDefinedFileAttributeView) (new* UserAttributeView p)
                                   (#{PosixFileAttributeView BasicFileAttributeView} kind) (new* AttributeView p (follow? opts) (if (= kind PosixFileAttributeView) "posix" "basic"))
                                   :else nil))
  "readAllBytes" read-bytes
  "readString" (fn [p & cs] (String. (read-bytes p) (str (or (first cs) "UTF-8"))))
  "readAllLines" (fn [p & cs] (java.util.ArrayList. (vec (clojure.string/split-lines (String. (read-bytes p) (str (or (first cs) "UTF-8")))))))
  "lines" (fn [p & cs] (snabb.jdk/stream* (clojure.string/split-lines (String. (read-bytes p) (str (or (first cs) "UTF-8"))))))
  "write" (fn [p x & opts]
              (if (bytes? x)
                (write-bytes p x opts)
                (let [cs (if (and (seq opts) (not (some-> (first opts) class .isArray))) (first opts) "UTF-8")
                      opts (if (= cs "UTF-8") opts (rest opts))]
                  (write-bytes p (.getBytes (apply str (map #(str % "\n") x)) (str cs)) opts))))
  "writeString" (fn [p s & opts]
                    (let [cs (if (and (seq opts) (not (some-> (first opts) class .isArray))) (first opts) "UTF-8")
                          opts (if (= cs "UTF-8") opts (rest opts))]
                      (write-bytes p (.getBytes (str s) (str cs)) opts)))
  "createFile" (fn [p & attrs] (if (snabb.impl/file-create* (abs p)) (with-perms p attrs) (throw (java.nio.file.FileAlreadyExistsException. (pstr p)))))
  "createDirectory" (fn [p & attrs] (with-perms (create-directory p) attrs))
  "createDirectories" (fn [p & attrs] (with-perms (create-directories p) attrs))
  "createTempFile" (fn [& args]
                       (let [[dir prefix suffix] (if (string? (first args)) (cons nil args) args)]
                         (.toPath (snabb.host/make-temp-file* (or prefix "") (or suffix ".tmp") dir))))
  "createTempDirectory" (fn [& args]
                            (let [[dir prefix] (if (or (string? (first args)) (nil? (first args))) [nil (first args)] args)
                                  base (if dir (pstr dir) (or (System/getProperty "java.io.tmpdir") "/tmp"))]
                              (loop [i 0]
                                (let [p (str base "/" prefix (Math/abs (long (rand-int Integer/MAX_VALUE))))]
                                  (cond (snabb.impl/file-mkdir* p) (snabb.host/path* p)
                                        (< i 100) (recur (inc i))
                                        :else (throw (java.io.IOException. "Could not create a temp directory")))))))
  "delete" (fn [p] (delete! p) nil)
  "deleteIfExists" (fn [p] (if (stat p false) (do (delete! p) true) false))
  "copy" (fn [a b & opts]
             (let [replace? (some #(= "REPLACE_EXISTING" (str %)) (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts))]
               (cond
                 ;; Files.copy(InputStream, Path): the count of bytes copied.
                 (instance? java.io.InputStream a)
                 (let [bs (.readAllBytes a)]
                   (when (and (stat b false) (not replace?)) (throw (java.nio.file.FileAlreadyExistsException. (pstr b))))
                   (write-bytes b bs nil)
                   (long (alength bs)))
                 ;; Files.copy(Path, OutputStream)
                 (instance? java.io.OutputStream b)
                 (let [bs (read-bytes a)] (.write b bs) (long (alength bs)))
                 :else
                 (copy-path a b replace? (copy-attributes? opts)))))
  "move" (fn [a b & opts]
             (let [replace? (some #(= "REPLACE_EXISTING" (str %)) (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts))]
               (when-not (stat a false) (throw (java.nio.file.NoSuchFileException. (pstr a))))
               (when (and (stat b false) (not replace?)) (throw (java.nio.file.FileAlreadyExistsException. (pstr b))))
               (snabb.impl/file-rename* (abs a) (abs b))
               b))
  "list" (fn [dir] (snabb.jdk/stream* (dir-entries dir)))
  "newDirectoryStream" new-directory-stream
  "newBufferedReader" (fn [p & cs] (java.io.BufferedReader. (java.io.StringReader. (String. (read-bytes p) (str (or (first cs) "UTF-8"))))))})

;; ---------------------------------------------------------------- FileSystems

(defhost PathMatcher "sun.nio.fs.UnixFileSystem$3" [re]
  {}
  (matches [_ p] (boolean (re-matches re (str p)))))

(defhost FileSystem "sun.nio.fs.LinuxFileSystem" []
  {}
  (getSeparator [_] "/")
  (getPath [_ p & more] (apply snabb.host/get-path* (pstr p) (map pstr (if (and (= 1 (count more)) (some-> (first more) class .isArray)) (seq (first more)) more))))
  (getPathMatcher [_ spec]
    (let [[_ syntax pat] (re-matches #"(?s)([^:]+):(.*)" (str spec))]
      (case syntax
        "glob" (new* PathMatcher (re-pattern (glob->regex pat)))
        "regex" (new* PathMatcher (re-pattern pat))
        (throw (UnsupportedOperationException. (str "Syntax '" syntax "' not recognized"))))))
  (isOpen [_] true)
  (isReadOnly [_] false)
  (toString [_] "sun.nio.fs.LinuxFileSystem"))

(def ^:private default-fs (new* FileSystem))

(def FileSystems (snabb.impl/host-class* "java.nio.file.FileSystems" nil [] [] {}))

(snabb.impl/host-statics!*
 FileSystems
 {"getDefault" (fn [] default-fs)
  "getFileSystem" (fn [uri]
                      (if (= "file" (.getScheme uri))
                        default-fs
                        (throw (java.nio.file.FileSystemNotFoundException.))))})

;; ---------------------------------------------------------------- walking, links, attributes by name

(snabb.host/defenum FileVisitResult "java.nio.file.FileVisitResult"
  ["CONTINUE" "TERMINATE" "SKIP_SUBTREE" "SKIP_SIBLINGS"])

(snabb.host/defenum FileVisitOption "java.nio.file.FileVisitOption" ["FOLLOW_LINKS"])

(def FileVisitor (snabb.host/interface* "java.nio.file.FileVisitor"))

(defn- walk-file-tree
  "Files/walkFileTree: depth first, a directory's entries between its pre
  and post visits, a file at MAX-DEPTH or past it visited as a file."
  ([start visitor] (walk-file-tree start #{} Integer/MAX_VALUE visitor))
  ([start opts max-depth visitor]
   (let [follow (boolean (some #(= "FOLLOW_LINKS" (str %)) opts))
         r (fn [x] (str x))
         walk (fn walk [p depth seen]
                (let [st (stat p follow)
                      st (or st (when follow (stat p false)))]
                  (cond
                    (nil? st) (r (.visitFileFailed visitor p (java.nio.file.NoSuchFileException. (pstr p))))
                    (or (not= :dir (first st)) (>= depth max-depth))
                    (r (.visitFile visitor p (new* UnixFileAttributes st)))
                    :else
                    (let [real (when follow (snabb.impl/file-realpath* (abs p)))]
                      (if (and real (contains? seen real))
                        (r (.visitFileFailed visitor p (java.nio.file.FileSystemLoopException. (pstr p))))
                        (let [pre (r (.preVisitDirectory visitor p (new* UnixFileAttributes st)))]
                          (case pre
                            "CONTINUE"
                            (let [seen (if real (conj seen real) seen)
                                  res (loop [es (seq (dir-entries p))]
                                        (if-let [e (first es)]
                                          (case (walk e (inc depth) seen)
                                            "TERMINATE" "TERMINATE"
                                            "SKIP_SIBLINGS" "CONTINUE"
                                            (recur (next es)))
                                          "CONTINUE"))]
                              (if (= "TERMINATE" res)
                                res
                                (r (.postVisitDirectory visitor p nil))))
                            "SKIP_SUBTREE" "CONTINUE"
                            pre)))))))]
     (walk start 0 #{})
     start)))

(defn- link-err [p e]
  (case e
    "PathAlreadyExists" (throw (java.nio.file.FileAlreadyExistsException. (pstr p)))
    "FileNotFound" (throw (java.nio.file.NoSuchFileException. (pstr p)))
    "AccessDenied" (throw (java.nio.file.AccessDeniedException. (pstr p)))
    (throw (java.nio.file.FileSystemException. (str (pstr p) ": " e)))))

(defn- attr-value
  "Files/getAttribute: VIEW:NAME, the view basic, posix or unix, as Java."
  [st spec]
  (let [[_ view nm] (re-matches #"(?:([a-z]+):)?([A-Za-z]+)" (str spec))
        a (new* UnixFileAttributes st)]
    (when (and view (not (#{"basic" "posix" "unix"} view)))
      (throw (UnsupportedOperationException. (str "View '" view "' not available"))))
    (case nm
      "lastModifiedTime" (.lastModifiedTime a)
      "lastAccessTime" (.lastAccessTime a)
      "creationTime" (.creationTime a)
      "size" (.size a)
      "isRegularFile" (.isRegularFile a)
      "isDirectory" (.isDirectory a)
      "isSymbolicLink" (.isSymbolicLink a)
      "isOther" (.isOther a)
      "fileKey" nil
      "permissions" (.permissions a)
      "owner" (.owner a)
      "group" (.group a)
      "mode" (int (nth st 3))
      "uid" (int (nth st 4))
      "gid" (int (nth st 5))
      (throw (IllegalArgumentException. (str "'" nm "' not recognized"))))))

(snabb.impl/host-statics!*
 Files
 {"walkFileTree" walk-file-tree
  "createSymbolicLink" (fn [link target & _]
                         (some->> (snabb.impl/file-symlink* (pstr target) (abs link)) (link-err link))
                         link)
  "createLink" (fn [link existing]
                 (some->> (snabb.impl/file-link* (abs existing) (abs link)) (link-err link))
                 link)
  "readSymbolicLink" (fn [p]
                       (if-let [t (snabb.impl/file-readlink* (abs p))]
                         (snabb.host/path* t)
                         (if (stat p false)
                           (throw (java.nio.file.NotLinkException. (pstr p)))
                           (throw (java.nio.file.NoSuchFileException. (pstr p))))))
  "getAttribute" (fn [p spec & opts] (attr-value (stat! p (follow? opts)) spec))
  "setAttribute" (fn [p spec v & opts]
                   (stat! p (follow? opts))
                   (case (str (last (clojure.string/split (str spec) #":")))
                     "lastModifiedTime" (snabb.impl/file-set-mtime* (abs p) (.toMillis v))
                     "permissions" (snabb.impl/file-chmod* (abs p) (perms->mode v))
                     (throw (IllegalArgumentException. (str "'" spec "' not recognized"))))
                   p)
  "newInputStream" (fn [p & _] (java.io.ByteArrayInputStream. (read-bytes p)))})

(def FileChannel (snabb.impl/host-class* "java.nio.channels.FileChannel" nil [] [] {}))

(snabb.impl/host-statics!*
 FileChannel
 {"open" (fn [p & opts]
           (let [opts (set (map str (if (and (= 1 (count opts)) (some-> (first opts) class .isArray)) (seq (first opts)) opts)))]
             (when-not (stat p)
               (if (or (opts "CREATE") (opts "CREATE_NEW"))
                 (snabb.impl/file-write-bytes* (abs p) (byte-array 0) true)
                 (throw (java.nio.file.NoSuchFileException. (pstr p)))))
             (new* snabb.nio/FileChannelImpl (abs p) (boolean (opts "WRITE")) (volatile! 0) (volatile! nil))))})

;; java.util.zip's entry streams are not here yet: babashka.fs names them,
;; and zip and unzip throw until they are.
(def ZipEntry (snabb.host/interface* "java.util.zip.ZipEntry"))
(def ZipInputStream (snabb.host/interface* "java.util.zip.ZipInputStream"))
(def ZipOutputStream (snabb.host/interface* "java.util.zip.ZipOutputStream"))
