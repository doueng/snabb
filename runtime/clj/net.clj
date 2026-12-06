;; java.net and java.net.http over lib_net.zig: addresses, proxies, cookies
;; and authenticators as Java has them, and HttpClient on one blocking
;; exchange per send (http-send*). Redirects, authentication retries and
;; cookies are done here as the JDK's filters do them; sendAsync runs the
;; send and returns a completed CompletableFuture.
(ns snabb.net
  (:require [snabb.host :refer [defhost defenum new*]]))

(defn- call-fn [f & args]
  (if (fn? f) (apply f args) (let [m (some #(snabb.impl/method* f %) [:apply :accept :get :test])] (apply m f args))))

;; ---------------------------------------------------------------- addresses

(defn- ipv4-bytes [s]
  (when-let [[_ & parts] (re-matches #"(\d{1,3})\.(\d{1,3})\.(\d{1,3})\.(\d{1,3})" s)]
    (let [ns (map parse-long parts)]
      (when (every? #(<= 0 % 255) ns) (vec ns)))))

(defn- ipv6-bytes [s]
  (let [s (if (and (clojure.string/starts-with? s "[") (clojure.string/ends-with? s "]")) (subs s 1 (dec (count s))) s)]
    (when (and (clojure.string/includes? s ":") (re-matches #"[0-9a-fA-F:.]+" s))
      (let [[head tail] (clojure.string/split s #"::" 2)
            groups (fn [x] (if (clojure.string/blank? x) [] (clojure.string/split x #":")))
            hs (groups head)
            ts (groups tail)
            v4 (some-> (last (if (clojure.string/includes? s "::") ts hs)) ipv4-bytes)
            to-words (fn [gs] (mapcat (fn [g] (if-let [b (ipv4-bytes g)] [(+ (* 256 (b 0)) (b 1)) (+ (* 256 (b 2)) (b 3))] [(Long/parseLong g 16)])) gs))
            hw (to-words hs)
            tw (to-words ts)
            words (if (clojure.string/includes? s "::")
                    (concat hw (repeat (- 8 (count hw) (count tw)) 0) tw)
                    hw)]
        (when (and (= 8 (count words)) (every? #(<= 0 % 0xffff) words) (or v4 true))
          (vec (mapcat (fn [w] [(quot w 256) (mod w 256)]) words)))))))

(defn- ipv6-str [bs]
  (clojure.string/join ":" (map (fn [[a b]] (format "%x" (+ (* 256 a) b))) (partition 2 bs))))

(def InetAddress (snabb.host/interface* "java.net.InetAddress"))

(declare inet*)

(defn- addr-str [bs] (if (= 4 (count bs)) (clojure.string/join "." bs) (ipv6-str bs)))

(defmacro ^:private def-inet [vname cname]
  `(defhost ~vname ~cname [~'host ~'bs]
     {:ifaces [InetAddress]}
     (~'getHostAddress [~'_] (addr-str ~'bs))
     (~'getHostName [~'_] (or ~'host (addr-str ~'bs)))
     (~'getCanonicalHostName [~'_] (or ~'host (addr-str ~'bs)))
     (~'getAddress [~'_] (byte-array (map unchecked-byte ~'bs)))
     (~'isLoopbackAddress [~'_] (if (= 4 (count ~'bs)) (= 127 (first ~'bs)) (= ~'bs (conj (vec (repeat 15 0)) 1))))
     (~'isAnyLocalAddress [~'_] (every? zero? ~'bs))
     (~'isLinkLocalAddress [~'_] (if (= 4 (count ~'bs)) (= [169 254] (subvec ~'bs 0 2)) (and (= 0xfe (~'bs 0)) (= 0x80 (bit-and (~'bs 1) 0xc0)))))
     (~'isSiteLocalAddress [~'_] (and (= 4 (count ~'bs)) (let [[a# b#] ~'bs] (or (= a# 10) (and (= a# 172) (<= 16 b# 31)) (and (= a# 192) (= b# 168))))))
     (~'isMulticastAddress [~'_] (if (= 4 (count ~'bs)) (<= 224 (first ~'bs) 239) (= 0xff (first ~'bs))))
     (~'isReachable [~'_ ~'_t] true)
     (~'equals [~'_ ~'o] (and (instance? InetAddress ~'o) (= ~'bs (mapv #(bit-and % 0xff) (.getAddress ~'o)))))
     (~'hashCode [~'_] (hash ~'bs))
     (~'toString [~'_] (str ~'host "/" (addr-str ~'bs)))))

(def-inet Inet4Address "java.net.Inet4Address")
(def-inet Inet6Address "java.net.Inet6Address")

(defn inet* [host bs] (if (= 4 (count bs)) (new* Inet4Address host bs) (new* Inet6Address host bs)))

(defn- literal-bytes [s] (or (ipv4-bytes s) (ipv6-bytes s)))

(defn- all-by-name [host]
  (cond (or (nil? host) (= "" host)) [(inet* "localhost" [127 0 0 1])]
        (literal-bytes host) [(inet* nil (literal-bytes host))]
        :else (let [addrs (snabb.impl/net-resolve* host)]
                (when (empty? addrs) (throw (java.net.UnknownHostException. (str host ": Name or service not known"))))
                (mapv #(inet* host (literal-bytes %)) addrs))))

(snabb.impl/host-statics!*
 InetAddress
 {"getByName" (fn [h] (first (all-by-name h)))
  "getAllByName" (fn [h] (into-array InetAddress (all-by-name h)))
  "getLocalHost" (fn [] (let [h (snabb.impl/net-hostname*)]
                          (inet* h (or (some-> (try (first (snabb.impl/net-resolve* h)) (catch Exception _ nil)) literal-bytes) [127 0 1 1]))))
  "getLoopbackAddress" (fn [] (inet* "localhost" [127 0 0 1]))
  "getByAddress" (fn ([bs] (inet* nil (mapv #(bit-and % 0xff) bs)))
                     ([h bs] (inet* h (mapv #(bit-and % 0xff) bs))))})

(def SocketAddress (snabb.host/interface* "java.net.SocketAddress"))

(defhost InetSocketAddress "java.net.InetSocketAddress" [host addr port]
  {:ifaces [SocketAddress]
   :new (fn ([port] (new* InetSocketAddress "0.0.0.0" (inet* nil [0 0 0 0]) port))
          ([h port]
           (when-not (<= 0 port 65535) (throw (IllegalArgumentException. (str "port out of range:" port))))
           (if (instance? InetAddress h)
             (new* InetSocketAddress (.getHostName h) h port)
             (new* InetSocketAddress h (try (first (all-by-name h)) (catch Exception _ nil)) port))))
   :statics {"createUnresolved" (fn [h port] (new* InetSocketAddress h nil port))}}
  (getPort [_] port)
  (getHostName [_] (or host (some-> addr .getHostName)))
  (getHostString [_] (or host (some-> addr .getHostAddress)))
  (getAddress [_] addr)
  (isUnresolved [_] (nil? addr))
  (equals [_ o] (and (instance? InetSocketAddress o) (= port (.getPort o)) (= (some-> addr .getHostAddress) (some-> (.getAddress o) .getHostAddress))
                     (or addr (= host (.getHostName o)))))
  (hashCode [_] (hash [host port]))
  (toString [_] (if addr (str (when host (if (literal-bytes host) "" host)) "/" (.getHostAddress addr) ":" port) (str host "/<unresolved>:" port))))

;; ---------------------------------------------------------------- proxies

(defenum ProxyType "java.net.Proxy$Type" ["DIRECT" "HTTP" "SOCKS"])

(defhost Proxy "java.net.Proxy" [t addr]
  {:new (fn [t addr] (new* Proxy t addr))}
  (type [_] t)
  (address [_] addr)
  (equals [_ o] (and (instance? Proxy o) (= t (.type o)) (= addr (.address o))))
  (hashCode [_] (hash [(str t) addr]))
  (toString [_] (if (= "DIRECT" (str t)) "DIRECT" (str t " @ " addr))))

(def ^:private no-proxy (new* Proxy (java.net.Proxy$Type/valueOf "DIRECT") nil))

(snabb.impl/host-statics!* Proxy {"NO_PROXY" no-proxy})

(defhost ProxySelector "java.net.ProxySelector" []
  {}
  (select [_ _uri] (java.util.ArrayList. [no-proxy]))
  (connectFailed [_ _ _ _] nil))

(def ^:private default-selector (new* ProxySelector))

(snabb.impl/host-statics!*
 ProxySelector
 {"getDefault" (fn [] default-selector)
  "setDefault" (fn [_] nil)
  "of" (fn [addr] (proxy [ProxySelector] [] (select [_] (java.util.ArrayList. [(new* Proxy (java.net.Proxy$Type/valueOf "HTTP") addr)]))))})

;; ---------------------------------------------------------------- authentication

(defhost PasswordAuthentication "java.net.PasswordAuthentication" [user pw]
  {:new (fn [u pw] (new* PasswordAuthentication u (char-array pw)))}
  (getUserName [_] user)
  (getPassword [_] pw))

(defhost Authenticator "java.net.Authenticator" []
  {}
  (getPasswordAuthentication [_] nil)
  (requestPasswordAuthenticationInstance [this & _] (.getPasswordAuthentication this)))

(snabb.impl/host-statics!* Authenticator {"setDefault" (fn [_] nil)})

;; ---------------------------------------------------------------- cookies

(declare parse-set-cookie domain-matches?)

(defhost HttpCookie "java.net.HttpCookie" [st]
  {:new (fn [n v] (new* HttpCookie (volatile! {:name n :value v :max-age -1 :path nil :domain nil :version 1})))
   :statics {"parse" (fn [header] (java.util.ArrayList. [(parse-set-cookie header nil)]))
             "domainMatches" (fn [d h] (domain-matches? d h))}}
  (getName [_] (:name @st))
  (getValue [_] (:value @st))
  (setValue [_ v] (vswap! st assoc :value v) nil)
  (getDomain [_] (:domain @st))
  (setDomain [_ d] (vswap! st assoc :domain (some-> d clojure.string/lower-case)) nil)
  (getPath [_] (:path @st))
  (setPath [_ p] (vswap! st assoc :path p) nil)
  (getMaxAge [_] (:max-age @st))
  (setMaxAge [_ n] (vswap! st assoc :max-age n) nil)
  (getSecure [_] (boolean (:secure @st)))
  (setSecure [_ b] (vswap! st assoc :secure b) nil)
  (isHttpOnly [_] (boolean (:http-only @st)))
  (setHttpOnly [_ b] (vswap! st assoc :http-only b) nil)
  (getVersion [_] (:version @st))
  (setVersion [_ v] (vswap! st assoc :version v) nil)
  (hasExpired [_] (let [{:keys [max-age created]} @st]
                    (and (some? max-age) (>= max-age 0) (or (zero? max-age) (> (System/currentTimeMillis) (+ (or created 0) (* 1000 max-age)))))))
  (equals [_ o] (and (instance? HttpCookie o) (= (clojure.string/lower-case (:name @st)) (clojure.string/lower-case (.getName o)))
                     (= (:domain @st) (.getDomain o)) (= (:path @st) (.getPath o))))
  (hashCode [_] (hash [(clojure.string/lower-case (:name @st)) (:domain @st) (:path @st)]))
  (toString [_] (str (:name @st) "=" (if (= 0 (:version @st)) (:value @st) (str "\"" (:value @st) "\"")))))

(defn- domain-matches? [domain host]
  (when (and domain host)
    (let [d (clojure.string/lower-case (clojure.string/replace domain #"^\." ""))
          h (clojure.string/lower-case host)]
      (or (= d h) (clojure.string/ends-with? h (str "." d))))))

(defn- parse-set-cookie [header host]
  (let [[nv & attrs] (map clojure.string/trim (clojure.string/split (str header) #";"))
        [n v] (clojure.string/split nv #"=" 2)
        c (HttpCookie. (clojure.string/trim n) (clojure.string/trim (or v "")))]
    (vswap! (snabb.impl/field* c 0) assoc :created (System/currentTimeMillis) :version 0)
    (doseq [a attrs]
      (let [[k v] (clojure.string/split a #"=" 2)
            k (clojure.string/lower-case (clojure.string/trim k))]
        (case k
          "domain" (.setDomain c v)
          "path" (.setPath c v)
          "max-age" (.setMaxAge c (or (parse-long (str v)) -1))
          "secure" (.setSecure c true)
          "httponly" (.setHttpOnly c true)
          nil)))
    c))

(def CookieStore (snabb.host/interface* "java.net.CookieStore"))

(defhost InMemoryCookieStore "java.net.InMemoryCookieStore" [cookies]
  {:ifaces [CookieStore]}
  (add [_ uri c]
    (vswap! cookies (fn [cs] (conj (vec (remove #(= % c) cs)) c)))
    nil)
  (get [_ uri] (java.util.ArrayList. (vec (filter #(and (not (.hasExpired %)) (domain-matches? (.getDomain %) (.getHost uri))) @cookies))))
  (getCookies [_] (java.util.ArrayList. (vec (remove #(.hasExpired %) @cookies))))
  (getURIs [_] (java.util.ArrayList.))
  (remove [_ _uri c] (let [n (count @cookies)] (vswap! cookies (fn [cs] (vec (remove #(= % c) cs)))) (not= n (count @cookies))))
  (removeAll [_] (let [had (seq @cookies)] (vreset! cookies []) (boolean had))))

(defenum CookiePolicyKind "java.net.CookiePolicy$Kind" ["ACCEPT_ALL" "ACCEPT_NONE" "ACCEPT_ORIGINAL_SERVER"])

(def CookiePolicy (snabb.host/interface* "java.net.CookiePolicy"))

(snabb.impl/host-statics!*
 CookiePolicy
 {"ACCEPT_ALL" (java.net.CookiePolicy$Kind/valueOf "ACCEPT_ALL")
  "ACCEPT_NONE" (java.net.CookiePolicy$Kind/valueOf "ACCEPT_NONE")
  "ACCEPT_ORIGINAL_SERVER" (java.net.CookiePolicy$Kind/valueOf "ACCEPT_ORIGINAL_SERVER")})

(defhost CookieHandler "java.net.CookieHandler" []
  {:statics {"getDefault" (fn [] nil) "setDefault" (fn [_] nil)}}
  (get [_ _uri _headers] {})
  (put [_ _uri _headers] nil))

(defhost CookieManager "java.net.CookieManager" [store policy]
  {:super CookieHandler
   :new (fn ([] (new* CookieManager (new* InMemoryCookieStore (volatile! [])) (volatile! "ACCEPT_ORIGINAL_SERVER")))
          ([store policy] (new* CookieManager (or store (new* InMemoryCookieStore (volatile! []))) (volatile! (str (or policy "ACCEPT_ORIGINAL_SERVER"))))))}
  (getCookieStore [_] store)
  (setCookiePolicy [_ p] (vreset! policy (str p)) nil)
  (get [_ uri _headers]
    (let [cs (filter #(clojure.string/starts-with? (or (.getPath uri) "/") (or (.getPath %) "/")) (.get store uri))]
      (if (seq cs)
        {"Cookie" [(clojure.string/join "; " (map #(str (.getName %) "=" (.getValue %)) cs))]}
        {})))
  (put [_ uri headers]
    (when-not (= "ACCEPT_NONE" @policy)
      (doseq [[k vs] headers
              :when (#{"set-cookie" "set-cookie2"} (clojure.string/lower-case (str k)))
              v vs]
        (let [c (parse-set-cookie v (.getHost uri))]
          (when (nil? (.getDomain c)) (.setDomain c (.getHost uri)))
          (when (nil? (.getPath c)) (.setPath c (let [p (or (.getPath uri) "")] (if-let [i (clojure.string/last-index-of p "/")] (subs p 0 (max 1 i)) "/"))))
          (when (or (= "ACCEPT_ALL" @policy) (domain-matches? (.getDomain c) (.getHost uri)))
            (.add store uri c)))))
    nil))

;; ---------------------------------------------------------------- java.net.http: headers

(def ^:private ci-order (fn [a b] (compare (clojure.string/lower-case a) (clojure.string/lower-case b))))

(defn- headers-map
  "Pairs of name and value as Java's HttpHeaders map: case-insensitive
  sorted names to lists of values, in order."
  [pairs]
  (reduce (fn [m [k v]] (let [k (or (some #(when (= 0 (ci-order % k)) %) (keys m)) k)]
                          (assoc m k (conj (get m k []) v))))
          (sorted-map-by ci-order) pairs))

(defhost HttpHeaders "java.net.http.HttpHeaders" [m]
  {:statics {"of" (fn [m _filter] (new* HttpHeaders (headers-map (for [[k vs] m v vs] [k v]))))}}
  (map [_] m)
  (firstValue [_ n] (java.util.Optional/ofNullable (first (get m n))))
  (firstValueAsLong [_ n] (java.util.Optional/ofNullable (some-> (first (get m n)) parse-long)))
  (allValues [_ n] (java.util.ArrayList. (vec (get m n []))))
  (equals [_ o] (and (instance? HttpHeaders o) (= m (.map o))))
  (hashCode [_] (hash m))
  (toString [_] (str "java.net.http.HttpHeaders@" (format "%x" (hash m)) " { " m " }")))

;; ---------------------------------------------------------------- body publishers

(def BodyPublisher (snabb.host/interface* "java.net.http.HttpRequest$BodyPublisher"))

;; bytes-fn gives the body when the request is sent; len is -1 when unknown.
(defhost Publisher "jdk.internal.net.http.RequestPublishers$ByteArrayPublisher" [bytes-fn len]
  {:ifaces [BodyPublisher]}
  (contentLength [_] len))

(defn- publisher [f len] (new* Publisher f len))

(defn- concat-bytes [arrays]
  (let [out (java.io.ByteArrayOutputStream.)]
    (doseq [a arrays] (.write out a))
    (.toByteArray out)))

(def BodyPublishers (snabb.impl/host-class* "java.net.http.HttpRequest$BodyPublishers" nil [] [] {}))

(snabb.impl/host-statics!*
 BodyPublishers
 {"noBody" (fn [] (publisher (constantly nil) 0))
  "ofString" (fn ([s] (let [b (.getBytes (str s) "UTF-8")] (publisher (constantly b) (alength b))))
                 ([s cs] (let [b (.getBytes (str s) (str cs))] (publisher (constantly b) (alength b)))))
  "ofByteArray" (fn ([b] (publisher (constantly b) (alength b)))
                    ([b off n] (let [c (java.util.Arrays/copyOfRange b off (+ off n))] (publisher (constantly c) n))))
  "ofByteArrays" (fn [bs] (publisher #(concat-bytes bs) -1))
  "ofInputStream" (fn [supplier] (publisher #(.readAllBytes (call-fn supplier)) -1))
  "ofFile" (fn [p]
               (when-not (.exists (.toFile p)) (throw (java.io.FileNotFoundException. (str p " not found"))))
               (publisher #(java.nio.file.Files/readAllBytes p) (.length (.toFile p))))
  "concat" (fn [& ps] (let [ps (if (and (= 1 (count ps)) (some-> (first ps) class .isArray)) (seq (first ps)) ps)]
                         (publisher #(concat-bytes (keep (fn [p] ((snabb.impl/field* p 0))) ps)) -1)))})

;; ---------------------------------------------------------------- body handlers

(def BodyHandler (snabb.host/interface* "java.net.http.HttpResponse$BodyHandler"))

;; f takes the response's [status headers bytes] and gives the body.
(defhost Handler "jdk.internal.net.http.ResponseBodyHandlers$Handler" [f]
  {:ifaces [BodyHandler]})

(defn- handler [f] (new* Handler f))

(defn- charset-of [headers]
  (or (some->> (.orElse (.firstValue headers "content-type") nil) (re-find #"(?i)charset=\"?([^;\"\s]+)") second) "UTF-8"))

(def BodyHandlers (snabb.impl/host-class* "java.net.http.HttpResponse$BodyHandlers" nil [] [] {}))

(snabb.impl/host-statics!*
 BodyHandlers
 {"ofString" (fn ([] (handler (fn [_ h b] (String. b (charset-of h)))))
                 ([cs] (handler (fn [_ _ b] (String. b (str cs))))))
  "ofByteArray" (fn [] (handler (fn [_ _ b] b)))
  "ofInputStream" (fn [] (handler (fn [_ _ b] (java.io.ByteArrayInputStream. b))))
  "discarding" (fn [] (handler (fn [_ _ _] nil)))
  "replacing" (fn [v] (handler (fn [_ _ _] v)))
  "ofLines" (fn [] (handler (fn [_ h b] (snabb.jdk/stream* (clojure.string/split-lines (String. b (charset-of h)))))))
  "ofFile" (fn ([p] (handler (fn [_ _ b] (java.nio.file.Files/write p b (make-array java.nio.file.OpenOption 0)) p)))
               ([p _opts] (handler (fn [_ _ b] (java.nio.file.Files/write p b (make-array java.nio.file.OpenOption 0)) p))))})

;; ---------------------------------------------------------------- requests

(defenum Redirect "java.net.http.HttpClient$Redirect" ["NEVER" "ALWAYS" "NORMAL"])
(defenum Version "java.net.http.HttpClient$Version" ["HTTP_1_1" "HTTP_2"])

(def ^:private restricted #{"connection" "content-length" "expect" "host" "upgrade"})

(def ^:dynamic *allow-restricted*
  "True for org.httpkit.client, which sends any header (its Host included),
  as Java's jdk.httpclient.allowRestrictedHeaders does."
  false)

(defn- check-header [n v]
  (when (and (not *allow-restricted*) (contains? restricted (clojure.string/lower-case (str n))))
    (throw (IllegalArgumentException. (str "restricted header name: \"" n "\""))))
  (when-not (re-matches #"[!#$%&'*+\-.^_`|~0-9a-zA-Z]+" (str n))
    (throw (IllegalArgumentException. (str "invalid header name: \"" n "\""))))
  (when (re-find #"[\r\n]" (str v))
    (throw (IllegalArgumentException. (str "invalid header value for header '" n "'")))))

(def HttpRequest (snabb.host/interface* "java.net.http.HttpRequest"))

(defhost Request "jdk.internal.net.http.ImmutableHttpRequest" [m]
  {:ifaces [HttpRequest]}
  (uri [_] (:uri m))
  (method [_] (:method m))
  (headers [_] (new* HttpHeaders (headers-map (:headers m))))
  (timeout [_] (java.util.Optional/ofNullable (:timeout m)))
  (version [_] (java.util.Optional/ofNullable (:version m)))
  (expectContinue [_] (boolean (:expect-continue m)))
  (bodyPublisher [_] (java.util.Optional/ofNullable (:body m)))
  (equals [_ o] (and (instance? Request o) (= (str (:uri m)) (str (.uri o))) (= (:method m) (.method o))))
  (hashCode [_] (hash [(str (:uri m)) (:method m)]))
  (toString [_] (str (:uri m) " " (:method m))))

(defhost RequestBuilder "jdk.internal.net.http.HttpRequestBuilderImpl" [st]
  {}
  (uri [this u]
    (when-not (#{"http" "https" "ws" "wss"} (some-> (.getScheme u) clojure.string/lower-case))
      (throw (IllegalArgumentException. (str "invalid URI scheme " (.getScheme u)))))
    (vswap! st assoc :uri u) this)
  (header [this n v] (check-header n v) (vswap! st update :headers conj [n v]) this)
  (setHeader [this n v] (check-header n v)
    (vswap! st update :headers (fn [hs] (conj (vec (remove #(= 0 (ci-order (first %) n)) hs)) [n v]))) this)
  (headers [this & kvs]
    (let [kvs (if (and (= 1 (count kvs)) (some-> (first kvs) class .isArray)) (seq (first kvs)) kvs)]
      (when (odd? (count kvs)) (throw (IllegalArgumentException. "wrong number, 1, of parameters")))
      (doseq [[n v] (partition 2 kvs)] (.header this n v))
      this))
  (timeout [this d] (vswap! st assoc :timeout d) this)
  (version [this v] (vswap! st assoc :version v) this)
  (expectContinue [this b] (vswap! st assoc :expect-continue b) this)
  (GET [this] (vswap! st assoc :method "GET" :body nil) this)
  (HEAD [this] (vswap! st assoc :method "HEAD" :body nil) this)
  (DELETE [this] (vswap! st assoc :method "DELETE" :body nil) this)
  (POST [this b] (vswap! st assoc :method "POST" :body b) this)
  (PUT [this b] (vswap! st assoc :method "PUT" :body b) this)
  (method [this m b]
    (when-not (re-matches #"[!#$%&'*+\-.^_`|~0-9a-zA-Z]+" (str m)) (throw (IllegalArgumentException. (str "illegal method \"" m "\""))))
    (when (= "CONNECT" (clojure.string/upper-case m)) (throw (IllegalArgumentException. "method CONNECT is not supported")))
    (vswap! st assoc :method (str m) :body b) this)
  (copy [_] (new* RequestBuilder (volatile! @st)))
  (build [_]
    (when-not (:uri @st) (throw (IllegalStateException. "uri is null")))
    (new* Request @st)))

(snabb.impl/host-statics!*
 HttpRequest
 {"newBuilder" (fn ([] (new* RequestBuilder (volatile! {:method "GET" :headers []})))
                   ([u] (.uri (new* RequestBuilder (volatile! {:method "GET" :headers []})) u)))
  "BodyPublishers" BodyPublishers})

;; ---------------------------------------------------------------- responses

(def HttpResponse (snabb.host/interface* "java.net.http.HttpResponse"))

(defhost Response "jdk.internal.net.http.HttpResponseImpl" [m]
  {:ifaces [HttpResponse]}
  (statusCode [_] (:status m))
  (body [_] (:body m))
  (headers [_] (:headers m))
  (uri [_] (.uri (:request m)))
  (request [_] (:request m))
  (version [_] (:version m))
  (previousResponse [_] (java.util.Optional/ofNullable (:previous m)))
  (sslSession [_] (java.util.Optional/empty))
  (toString [_] (str "(" (.method (:request m)) " " (.uri (:request m)) ") " (:status m))))

;; ---------------------------------------------------------------- the client

(defn- exchange
  "One request on the wire: the response as {:status :version :headers :bytes}."
  [method uri headers body-bytes]
  (let [[status version hs bytes] (snabb.impl/http-send* method (str uri) (vec (mapcat identity headers)) body-bytes)]
    {:status status
     ;; Java has no HTTP_1_0 and reports a 1.0 reply as HTTP_1_1.
     :version (java.net.http.HttpClient$Version/valueOf (if (= version "HTTP_2") version "HTTP_1_1"))
     ;; Names lower-cased, as bb sees them: its HttpClient speaks HTTP/2,
     ;; whose header names are lower case, to the servers scripts call.
     :headers (new* HttpHeaders (headers-map (map (fn [[k v]] [(clojure.string/lower-case k) v]) (partition 2 hs))))
     :bytes bytes}))

(defn- redirect-uri [uri location]
  (.resolve uri (str location)))

(defn- follow? [policy status from to]
  (and (#{301 302 303 307 308} status)
       (case (str policy)
         "ALWAYS" true
         "NORMAL" (not (and (= "https" (.getScheme from)) (= "http" (.getScheme to))))
         false)))

(defn- basic-auth [pa]
  (str "Basic " (.encodeToString (java.util.Base64/getEncoder)
                                 (.getBytes (str (.getUserName pa) ":" (String. (.getPassword pa))) "UTF-8"))))

(defn- send* [cfg req handler]
  (let [{:keys [redirect authenticator cookies]} cfg
        body-pub (:body (snabb.impl/field* req 0))
        body (when body-pub ((snabb.impl/field* body-pub 0)))]
    (loop [req req method (.method req) body body n 0 auth nil previous nil]
      (let [uri (.uri req)
            hs (:headers (snabb.impl/field* req 0))
            cookie-hs (when cookies (for [[k vs] (.get cookies uri {}) v vs] [k v]))
            auth-hs (when auth [["Authorization" auth]])
            r (exchange method uri (concat hs cookie-hs auth-hs) body)
            resp-headers (:headers r)
            status (:status r)]
        (when cookies (.put cookies uri (.map resp-headers)))
        (let [location (.orElse (.firstValue resp-headers "location") nil)
              to (when location (redirect-uri uri location))]
          (cond
            (and (= 401 status) authenticator (nil? auth) (< n 3)
                 (re-find #"(?i)^basic" (str (.orElse (.firstValue resp-headers "www-authenticate") ""))))
            (if-let [pa (.getPasswordAuthentication authenticator)]
              (recur req method body (inc n) (basic-auth pa) previous)
              (new* Response {:status status :version (:version r) :headers resp-headers :request req :previous previous
                              :body ((snabb.impl/field* handler 0) status resp-headers (:bytes r))}))

            (and to (follow? redirect status uri to) (< n 5))
            (let [get? (or (= 303 status) (and (#{301 302} status) (= "POST" method)))
                  method (if get? "GET" method)
                  next-req (new* Request (assoc (snabb.impl/field* req 0) :uri to :method method :body (when-not get? body-pub)))
                  prev (new* Response {:status status :version (:version r) :headers resp-headers :request req :previous previous :body nil})]
              (recur next-req method (when-not get? body) (inc n) nil prev))

            :else
            (new* Response {:status status :version (:version r) :headers resp-headers :request req :previous previous
                            :body ((snabb.impl/field* handler 0) status resp-headers (:bytes r))})))))))

(def HttpClient (snabb.host/interface* "java.net.http.HttpClient"))

(declare websocket-builder)

(defhost Client "jdk.internal.net.http.HttpClientFacade" [cfg]
  {:ifaces [HttpClient java.lang.AutoCloseable]}
  (send [_ req handler] (send* cfg req handler))
  (sendAsync [_ req handler]
    (let [f (java.util.concurrent.CompletableFuture.)]
      (try (.complete f (send* cfg req handler))
           (catch Throwable e (.completeExceptionally f e)))
      f))
  (sendAsync [this req handler _push] (.sendAsync this req handler))
  (followRedirects [_] (:redirect cfg))
  (connectTimeout [_] (java.util.Optional/ofNullable (:connect-timeout cfg)))
  (proxy [_] (java.util.Optional/ofNullable (:proxy cfg)))
  (authenticator [_] (java.util.Optional/ofNullable (:authenticator cfg)))
  (cookieHandler [_] (java.util.Optional/ofNullable (:cookies cfg)))
  (executor [_] (java.util.Optional/ofNullable (:executor cfg)))
  (version [_] (:version cfg))
  (sslContext [_] (:ssl-context cfg))
  (newWebSocketBuilder [_] (websocket-builder))
  (shutdown [_] nil)
  (shutdownNow [_] nil)
  (close [_] nil)
  (isTerminated [_] false)
  (toString [_] "jdk.internal.net.http.HttpClientImpl@1"))

(defhost ClientBuilder "jdk.internal.net.http.HttpClientBuilderImpl" [st]
  {}
  (followRedirects [this r] (vswap! st assoc :redirect r) this)
  (connectTimeout [this d] (vswap! st assoc :connect-timeout d) this)
  (proxy [this p] (vswap! st assoc :proxy p) this)
  (authenticator [this a] (vswap! st assoc :authenticator a) this)
  (cookieHandler [this c] (vswap! st assoc :cookies c) this)
  (executor [this e] (vswap! st assoc :executor e) this)
  (version [this v] (vswap! st assoc :version v) this)
  (priority [this _] this)
  (sslContext [this c] (vswap! st assoc :ssl-context c) this)
  (sslParameters [this _] this)
  (localAddress [this _] this)
  (build [_] (new* Client @st)))

(defn- new-builder []
  (new* ClientBuilder (volatile! {:redirect (java.net.http.HttpClient$Redirect/valueOf "NEVER")
                                  :version (java.net.http.HttpClient$Version/valueOf "HTTP_2")})))

(snabb.impl/host-statics!*
 HttpClient
 {"newBuilder" new-builder
  "newHttpClient" (fn [] (.build (new-builder)))})

;; ---------------------------------------------------------------- WebSocket
;; java.net.http's WebSocket client (RFC 6455) over a plain socket: ws:// only,
;; no TLS. buildAsync connects, sends the upgrade with a random key and checks
;; the server's Sec-WebSocket-Accept; a fiber then reads frames and calls the
;; listener: onText and onBinary with each whole message (last true), onPing
;; after the pong Java sends by itself, onClose after echoing the close.
;; Frames sent are masked, as a client's must be. request(n) is accepted and
;; not counted: messages are delivered as they come.

(def WebSocket (snabb.host/interface* "java.net.http.WebSocket"))
(snabb.impl/host-statics!* WebSocket {"NORMAL_CLOSURE" 1000})

(def ^:private ws-guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")

(defn- ws-read-fully
  "N bytes from FD, or nil at the end of the stream."
  [fd n]
  (let [out (byte-array n)]
    (loop [got 0]
      (if (= got n)
        out
        (when-let [b (snabb.impl/sock-read* fd (- n got) 0)]
          (System/arraycopy b 0 out got (alength b))
          (recur (+ got (alength b))))))))

(defn- ws-head
  "The upgrade response's head, up to its blank line, read a byte at a time
  so no frame byte is taken with it."
  [fd]
  (let [sb (StringBuilder.)]
    (loop [n 0]
      (cond (.endsWith (str sb) "\r\n\r\n") (str sb)
            (> n 65536) (throw (java.io.IOException. "WebSocket upgrade response too long"))
            :else (if-let [b (snabb.impl/sock-read* fd 1 0)]
                    (do (.append sb (char (bit-and (aget b 0) 0xff))) (recur (inc n)))
                    (throw (java.io.IOException. "WebSocket closed during the upgrade")))))))

(defn- ws-frame
  "A masked client frame: FIN set when FIN?, OPCODE, PAYLOAD bytes."
  [fin? opcode ^bytes payload]
  (let [n (alength payload)
        mask (byte-array (repeatedly 4 #(unchecked-byte (rand-int 256))))
        head (cond (< n 126) [(bit-or 0x80 n)]
                   (< n 65536) [(bit-or 0x80 126) (bit-shift-right n 8) (bit-and n 0xff)]
                   :else (into [(bit-or 0x80 127)] (map #(bit-and (bit-shift-right n (* 8 %)) 0xff) (range 7 -1 -1))))
        out (java.io.ByteArrayOutputStream. (+ n 14))]
    (.write out (int (bit-or (if fin? 0x80 0) opcode)))
    (doseq [b head] (.write out (int b)))
    (.write out mask 0 4)
    (let [masked (byte-array n)]
      (dotimes [i n] (aset masked i (unchecked-byte (bit-xor (aget payload i) (aget mask (bit-and i 3))))))
      (.write out masked 0 n))
    (.toByteArray out)))

(defn- buffer-bytes ^bytes [bb]
  (let [a (byte-array (.remaining bb))] (.get bb a) a))

(declare ws-send!)

(defhost WebSocketImpl "jdk.internal.net.http.websocket.WebSocketImpl" [st]
  {:ifaces [WebSocket]}
  (sendText [this data last?]
    (let [op (if (:continuing @st) 0 1)]
      (vswap! st assoc :continuing (not last?))
      (ws-send! this (ws-frame last? op (.getBytes (str data) "UTF-8")))))
  (sendBinary [this bb last?]
    (let [op (if (:continuing @st) 0 2)]
      (vswap! st assoc :continuing (not last?))
      (ws-send! this (ws-frame last? op (buffer-bytes bb)))))
  (sendPing [this bb] (ws-send! this (ws-frame true 9 (buffer-bytes bb))))
  (sendPong [this bb] (ws-send! this (ws-frame true 10 (buffer-bytes bb))))
  (sendClose [this code reason]
    (if (:output-closed @st)
      (java.util.concurrent.CompletableFuture/completedFuture this)
      (let [r (.getBytes (str reason) "UTF-8")
            p (byte-array (+ 2 (alength r)))]
        (aset p 0 (unchecked-byte (bit-shift-right code 8)))
        (aset p 1 (unchecked-byte (bit-and code 0xff)))
        (System/arraycopy r 0 p 2 (alength r))
        (let [f (ws-send! this (ws-frame true 8 p))]
          (vswap! st assoc :output-closed true)
          f))))
  (request [_ _] nil)
  (getSubprotocol [_] (or (:subprotocol @st) ""))
  (isOutputClosed [_] (boolean (:output-closed @st)))
  (isInputClosed [_] (boolean (:input-closed @st)))
  (abort [_]
    (when-let [fd (:fd @st)] (vswap! st assoc :fd nil :input-closed true :output-closed true) (snabb.impl/sock-close* fd))
    nil))

(defn- ws-send! [ws ^bytes frame]
  (let [st (snabb.impl/field* ws 0)]
    (try (when (:output-closed @st) (throw (java.io.IOException. "Output closed")))
         (snabb.impl/sock-write* (or (:fd @st) (throw (java.io.IOException. "Output closed"))) frame)
         (java.util.concurrent.CompletableFuture/completedFuture ws)
         (catch Throwable e (doto (java.util.concurrent.CompletableFuture.) (.completeExceptionally e))))))

(defn- ws-frame-in
  "The next frame from FD as [fin? opcode payload], or nil at the end."
  [fd]
  (when-let [h (ws-read-fully fd 2)]
    (let [b0 (bit-and (aget h 0) 0xff)
          b1 (bit-and (aget h 1) 0xff)
          n7 (bit-and b1 0x7f)
          n (case (int n7)
              126 (let [e (ws-read-fully fd 2)]
                    (bit-or (bit-shift-left (bit-and (aget e 0) 0xff) 8) (bit-and (aget e 1) 0xff)))
              127 (reduce (fn [acc b] (bit-or (bit-shift-left acc 8) (bit-and b 0xff))) 0 (ws-read-fully fd 8))
              n7)
          mask (when (pos? (bit-and b1 0x80)) (ws-read-fully fd 4))
          p (if (pos? n) (ws-read-fully fd n) (byte-array 0))]
      (when p
        (when mask
          (dotimes [i n] (aset p i (unchecked-byte (bit-xor (aget p i) (aget mask (bit-and i 3)))))))
        [(pos? (bit-and b0 0x80)) (bit-and b0 0x0f) p]))))

(defn- ws-bytes [parts]
  (let [out (java.io.ByteArrayOutputStream.)]
    (doseq [x parts] (.write out ^bytes x 0 (alength ^bytes x)))
    (.toByteArray out)))

(defn- ws-ended! [ws listener code]
  (let [st (snabb.impl/field* ws 0)]
    (when-not (:input-closed @st)
      (vswap! st assoc :input-closed true)
      (.abort ws)
      (.onClose listener ws (int code) ""))))

(defn- ws-read-loop
  "Reads frames from WS until the close or the end, calling LISTENER."
  [ws listener]
  (let [st (snabb.impl/field* ws 0)
        fd (:fd @st)]
    (try
      (loop [op nil parts []]
        (if-let [[fin? opcode p] (ws-frame-in fd)]
          (cond
            (#{0 1 2} opcode)
            (let [op (if (zero? opcode) op opcode)
                  parts (conj parts p)]
              (cond (not fin?) (recur op parts)
                    (= 1 op) (do (.onText listener ws (String. (ws-bytes parts) "UTF-8") true) (recur nil []))
                    :else (do (.onBinary listener ws (.asReadOnlyBuffer (java.nio.ByteBuffer/wrap (ws-bytes parts))) true) (recur nil []))))
            (= 9 opcode)
            (do (ws-send! ws (ws-frame true 10 p))
                (.onPing listener ws (java.nio.ByteBuffer/wrap p))
                (recur op parts))
            (= 10 opcode)
            (do (.onPong listener ws (java.nio.ByteBuffer/wrap p)) (recur op parts))
            (= 8 opcode)
            (let [code (if (>= (alength p) 2)
                         (bit-or (bit-shift-left (bit-and (aget p 0) 0xff) 8) (bit-and (aget p 1) 0xff))
                         1005)
                  reason (if (> (alength p) 2) (String. p 2 (- (alength p) 2) "UTF-8") "")]
              (vswap! st assoc :input-closed true)
              (.sendClose ws (if (= 1005 code) 1000 code) "")
              (.abort ws)
              (.onClose listener ws (int code) reason))
            :else (recur op parts))
          (ws-ended! ws listener 1006)))
      (catch Throwable e
        (when-not (:input-closed @st)
          (vswap! st assoc :input-closed true)
          (.abort ws)
          (.onError listener ws e))))))

(defn- ws-request
  "The upgrade request for URI, with KEY and the builder's state B."
  [b uri port key]
  (str "GET " (let [p (.getRawPath uri)] (if (empty? p) "/" p)) (some->> (.getRawQuery uri) (str "?"))
       " HTTP/1.1\r\nHost: " (.getHost uri) (when (pos? (.getPort uri)) (str ":" port))
       "\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: " key
       "\r\nSec-WebSocket-Version: 13\r\n"
       (when (seq (:protocols b)) (str "Sec-WebSocket-Protocol: " (clojure.string/join ", " (:protocols b)) "\r\n"))
       (apply str (for [[k v] (:headers b)] (str k ": " v "\r\n")))
       "\r\n"))

(defn- ws-fields [head]
  (into {} (keep (fn [l] (when-let [[_ k v] (re-matches #"([^:]+):\s*(.*)" l)]
                           [(clojure.string/lower-case k) (clojure.string/trim v)])))
        (rest (clojure.string/split-lines head))))

(defn- ws-connect
  "Connects to URI with the builder's state B, upgrades, and starts the reader."
  [b uri listener]
  (when (= "wss" (.getScheme uri))
    (throw (UnsupportedOperationException. "snabb's WebSocket client speaks ws:// only, not wss://")))
  (let [port (let [p (.getPort uri)] (if (neg? p) 80 p))
        fd (snabb.impl/sock-connect* (.getHost uri) port (or (:timeout b) 10000))
        key (.encodeToString (java.util.Base64/getEncoder) (byte-array (repeatedly 16 #(unchecked-byte (rand-int 256)))))]
    (try
      (snabb.impl/sock-write* fd (.getBytes (ws-request b uri port key) "UTF-8"))
      (let [head (ws-head fd)
            fields (ws-fields head)
            want (.encodeToString (java.util.Base64/getEncoder)
                                  (.digest (java.security.MessageDigest/getInstance "SHA-1")
                                           (.getBytes (str key ws-guid) "ISO-8859-1")))]
        (when-not (re-find #"^HTTP/1\.1 101" head)
          (throw (java.io.IOException. (str "WebSocket upgrade refused: " (first (clojure.string/split-lines head))))))
        (when-not (= want (fields "sec-websocket-accept"))
          (throw (java.io.IOException. "WebSocket upgrade: wrong Sec-WebSocket-Accept")))
        (let [ws (new* WebSocketImpl (volatile! {:fd fd :subprotocol (fields "sec-websocket-protocol")}))]
          (.onOpen listener ws)
          (future (ws-read-loop ws listener))
          ws))
      (catch Throwable e (snabb.impl/sock-close* fd) (throw e)))))

(defhost WebSocketBuilder "jdk.internal.net.http.websocket.BuilderImpl" [st]
  {}
  (header [this k v] (vswap! st update :headers (fnil conj []) [k v]) this)
  (connectTimeout [this d] (vswap! st assoc :timeout (.toMillis d)) this)
  (subprotocols [this p & more]
    (vswap! st assoc :protocols (into [p] (mapcat #(if (string? %) [%] (seq %)) more)))
    this)
  (buildAsync [_ uri listener]
    (let [f (java.util.concurrent.CompletableFuture.)]
      (try (.complete f (ws-connect @st uri listener))
           (catch Throwable e (.completeExceptionally f e)))
      f)))

(defn- websocket-builder [] (new* WebSocketBuilder (volatile! {})))

;; ---------------------------------------------------------------- sockets
;; java.net.Socket and ServerSocket, and the java.nio channels and Selector
;; over lib_net's descriptors. Options are kept, as getOption reads them;
;; the descriptor runs with the system's defaults.

(defhost SocketOption "sun.nio.ch.ExtendedSocketOption" [nm t]
  {}
  (name [_] nm)
  (type [_] t)
  (toString [_] nm))

(defn- options-of [names] (into {} (map (fn [[n t]] [n (new* SocketOption n t)])) names))

(def ^:private standard-options
  (options-of [["SO_KEEPALIVE" Boolean] ["SO_REUSEADDR" Boolean] ["SO_REUSEPORT" Boolean] ["TCP_NODELAY" Boolean]
               ["SO_RCVBUF" Integer] ["SO_SNDBUF" Integer] ["SO_LINGER" Integer] ["IP_TOS" Integer]]))

(def ^:private extended-options
  (options-of [["TCP_KEEPIDLE" Integer] ["TCP_KEEPINTERVAL" Integer] ["TCP_KEEPCOUNT" Integer] ["TCP_QUICKACK" Boolean]
               ["SO_INCOMING_NAPI_ID" Integer]]))

(def StandardSocketOptions (snabb.impl/host-class* "java.net.StandardSocketOptions" nil [] [] {}))
(snabb.impl/host-statics!* StandardSocketOptions standard-options)
(def ExtendedSocketOptions (snabb.impl/host-class* "jdk.net.ExtendedSocketOptions" nil [] [] {}))
(snabb.impl/host-statics!* ExtendedSocketOptions extended-options)

(def ^:private option-defaults
  {"SO_KEEPALIVE" false "TCP_NODELAY" false "SO_REUSEADDR" false "SO_REUSEPORT" false
   "SO_RCVBUF" 131072 "SO_SNDBUF" 16384 "SO_LINGER" -1 "IP_TOS" 0
   "TCP_KEEPIDLE" 7200 "TCP_KEEPINTERVAL" 75 "TCP_KEEPCOUNT" 9 "TCP_QUICKACK" true "SO_INCOMING_NAPI_ID" 0})

(defn- socket-option [st opt] (get (:opts @st) (str opt) (option-defaults (str opt))))

(defn- fd! [st]
  (or (:fd @st) (throw (java.net.SocketException. (if (:closed @st) "Socket is closed" "Socket is not connected")))))

(defhost SocketInputStream "sun.nio.ch.NioSocketImpl$1" [st]
  {:super snabb.jdk/InputStream}
  (read [_] (if-let [b (snabb.impl/sock-read* (fd! st) 1 (or (:timeout @st) 0))] (bit-and (aget b 0) 0xff) -1))
  (read [this arr] (.read this arr 0 (alength arr)))
  (read [_ arr off len]
    (if (zero? len)
      0
      (if-let [b (snabb.impl/sock-read* (fd! st) len (or (:timeout @st) 0))]
        (do (System/arraycopy b 0 arr off (alength b)) (alength b))
        -1)))
  (readAllBytes [_]
    (let [out (java.io.ByteArrayOutputStream.)]
      (loop [n 0]
        (when-let [b (and (< n 100000000) (snabb.impl/sock-read* (fd! st) 65536 (or (:timeout @st) 0)))]
          (.write out b)
          (recur (inc n))))
      (.toByteArray out)))
  (available [_] (if (and (:fd @st) (snabb.impl/sock-ready* (:fd @st) true 0)) 1 0))
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd) (vswap! st assoc :fd nil :closed true)) nil))

(defhost SocketOutputStream "sun.nio.ch.NioSocketImpl$2" [st]
  {:super snabb.jdk/OutputStream}
  (write [this b] (if (integer? b) (snabb.impl/sock-write* (fd! st) (byte-array [(unchecked-byte b)])) (snabb.impl/sock-write* (fd! st) b)) nil)
  (write [_ b off len] (snabb.impl/sock-write* (fd! st) (byte-array (take len (drop off (seq b))))) nil)
  (flush [_] nil)
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd) (vswap! st assoc :fd nil :closed true)) nil))

(declare Socket)

(defn- socket-connect! [st host port timeout]
  (when (:closed @st) (throw (java.net.SocketException. "Socket is closed")))
  (let [fd (snabb.impl/sock-connect* host port (or timeout 0))]
    (vswap! st assoc :fd fd :host host :port port)
    nil))

(defn- endpoint [addr]
  [(or (.getHostString addr) "localhost") (.getPort addr)])

(defhost Socket "java.net.Socket" [st]
  {:ifaces [java.io.Closeable]
   :new (fn ([] (new* Socket (volatile! {:opts {}})))
          ([host port] (let [s (new* Socket (volatile! {:opts {}}))]
                         (socket-connect! (snabb.impl/field* s 0) (if (instance? InetAddress host) (.getHostAddress host) (or host "localhost")) port nil)
                         s)))}
  (connect [this addr] (.connect this addr 0))
  (connect [_ addr timeout] (let [[h p] (endpoint addr)] (socket-connect! st h p timeout)))
  (getInputStream [_] (fd! st) (new* SocketInputStream st))
  (getOutputStream [_] (fd! st) (new* SocketOutputStream st))
  (isConnected [_] (some? (:port @st)))
  (isClosed [_] (boolean (:closed @st)))
  (isBound [_] (some? (:port @st)))
  (getPort [_] (or (:port @st) 0))
  (getLocalPort [_] (if-let [fd (:fd @st)] (snabb.impl/sock-port* fd true) -1))
  (getInetAddress [_] (some-> (:host @st) java.net.InetAddress/getByName))
  (getRemoteSocketAddress [_] (when (:port @st) (InetSocketAddress. (:host @st) (:port @st))))
  (setSoTimeout [_ ms] (vswap! st assoc :timeout ms) nil)
  (getSoTimeout [_] (or (:timeout @st) 0))
  (setTcpNoDelay [_ b] (vswap! st assoc-in [:opts "TCP_NODELAY"] b) nil)
  (getTcpNoDelay [_] (socket-option st "TCP_NODELAY"))
  (setKeepAlive [_ b] (vswap! st assoc-in [:opts "SO_KEEPALIVE"] b) nil)
  (getKeepAlive [_] (socket-option st "SO_KEEPALIVE"))
  (setReuseAddress [_ b] (vswap! st assoc-in [:opts "SO_REUSEADDR"] b) nil)
  (supportedOptions [_] (java.util.HashSet. (set (concat (vals standard-options) (vals extended-options)))))
  (setOption [this opt v] (vswap! st assoc-in [:opts (str opt)] v) this)
  (getOption [_ opt] (socket-option st opt))
  (shutdownInput [_] nil)
  (shutdownOutput [_] nil)
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd)) (vswap! st assoc :fd nil :closed true) nil)
  (toString [_] (if (:port @st) (str "Socket[addr=" (:host @st) ",port=" (:port @st) "]") "Socket[unconnected]")))

(defn- socket-of-fd [fd]
  (new* Socket (volatile! {:opts {} :fd fd :host "127.0.0.1" :port (snabb.impl/sock-port* fd false)})))

(defn- listen! [st host port backlog]
  (let [fd (snabb.impl/sock-listen* (if (= "localhost" host) "127.0.0.1" (or host "0.0.0.0")) port (or backlog 50))]
    (vswap! st assoc :fd fd)
    nil))

(defhost ServerSocket "java.net.ServerSocket" [st]
  {:ifaces [java.io.Closeable]
   :new (fn ([] (new* ServerSocket (volatile! {})))
          ([port] (let [s (new* ServerSocket (volatile! {}))] (listen! (snabb.impl/field* s 0) nil port nil) s))
          ([port backlog] (let [s (new* ServerSocket (volatile! {}))] (listen! (snabb.impl/field* s 0) nil port backlog) s))
          ([port backlog addr] (let [s (new* ServerSocket (volatile! {}))] (listen! (snabb.impl/field* s 0) (some-> addr .getHostAddress) port backlog) s)))}
  (bind [this addr] (.bind this addr 50))
  (bind [_ addr backlog] (let [[h p] (if addr (endpoint addr) [nil 0])] (listen! st h p backlog)))
  (accept [_]
    (let [fd (or (:fd @st) (throw (java.net.SocketException. "Socket is not bound yet")))]
      (if-let [c (snabb.impl/sock-accept* fd (or (:timeout @st) 0))]
        (socket-of-fd c)
        (throw (java.net.SocketTimeoutException. "Accept timed out")))))
  (getLocalPort [_] (if-let [fd (:fd @st)] (snabb.impl/sock-port* fd true) -1))
  (getLocalSocketAddress [this] (InetSocketAddress. "0.0.0.0" (.getLocalPort this)))
  (setSoTimeout [_ ms] (vswap! st assoc :timeout ms) nil)
  (getSoTimeout [_] (or (:timeout @st) 0))
  (setReuseAddress [_ _] nil)
  (isBound [_] (some? (:fd @st)))
  (isClosed [_] (boolean (:closed @st)))
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd)) (vswap! st assoc :fd nil :closed true) nil)
  (toString [this] (str "ServerSocket[addr=0.0.0.0/0.0.0.0,localport=" (.getLocalPort this) "]")))

;; ---------------------------------------------------------------- channels and selectors

(def SelectionKey (snabb.host/interface* "java.nio.channels.SelectionKey"))
(snabb.impl/host-statics!* SelectionKey {"OP_READ" 1 "OP_WRITE" 4 "OP_CONNECT" 8 "OP_ACCEPT" 16})

(defhost Key "sun.nio.ch.SelectionKeyImpl" [ch sel st]
  {:ifaces [SelectionKey]}
  (channel [_] ch)
  (selector [_] sel)
  (interestOps [_] (:interest @st))
  (interestOps [this ops] (vswap! st assoc :interest ops) this)
  (readyOps [_] (:ready @st 0))
  (isAcceptable [_] (pos? (bit-and (:ready @st 0) 16)))
  (isReadable [_] (pos? (bit-and (:ready @st 0) 1)))
  (isWritable [_] (pos? (bit-and (:ready @st 0) 4)))
  (isConnectable [_] (pos? (bit-and (:ready @st 0) 8)))
  (attachment [_] (:attachment @st))
  (attach [_ x] (let [old (:attachment @st)] (vswap! st assoc :attachment x) old))
  (isValid [_] (not (:cancelled @st)))
  (cancel [_] (vswap! st assoc :cancelled true) nil))

(defn- channel-fd [ch] (:fd @(snabb.impl/field* ch 0)))

(defn- ready-ops [k]
  (let [fd (channel-fd (.channel k))
        interest (.interestOps k)
        r (if (and fd (pos? (bit-and interest 17)) (snabb.impl/sock-ready* fd true 0)) (bit-and interest 17) 0)
        w (if (and fd (pos? (bit-and interest 12)) (snabb.impl/sock-ready* fd false 0)) (bit-and interest 12) 0)]
    (bit-or r w)))

(defhost SelectorImpl "sun.nio.ch.EPollSelectorImpl" [st]
  {:ifaces [java.io.Closeable]}
  (select [this] (.select this 0))
  (select [this ms]
    ;; One thread: poll the keys every few milliseconds until one is
    ;; ready or the time is up (0 waits).
    (let [deadline (when (pos? ms) (+ (System/currentTimeMillis) ms))]
      (loop [i 0]
        (let [n (.selectNow this)]
          (if (or (pos? n) (:woken @st) (and deadline (>= (System/currentTimeMillis) deadline)) (> i 10000000))
            (do (vswap! st assoc :woken false) n)
            (do (Thread/sleep 2) (recur (inc i))))))))
  (selectNow [_]
    (let [ready (filter (fn [k] (and (.isValid k) (let [r (ready-ops k)] (vswap! (snabb.impl/field* k 2) assoc :ready r) (pos? r)))) (:keys @st))]
      (doseq [k ready] (.add (:selected @st) k))
      (count ready)))
  (selectedKeys [_] (:selected @st))
  (keys [_] (java.util.HashSet. (set (:keys @st))))
  (wakeup [this] (vswap! st assoc :woken true) this)
  (isOpen [_] (not (:closed @st)))
  (close [_] (vswap! st assoc :closed true :keys []) nil))

(def Selector (snabb.host/interface* "java.nio.channels.Selector"))
(snabb.impl/host-statics!* Selector {"open" (fn [] (new* SelectorImpl (volatile! {:keys [] :selected (java.util.HashSet.)})))})

(defn- register! [ch sel ops att]
  (let [k (new* Key ch sel (volatile! {:interest ops :attachment att}))]
    (vswap! (snabb.impl/field* sel 0) update :keys conj k)
    k))

(declare SocketChannelImpl UnixDomainSocketAddress)

(defenum StandardProtocolFamily "java.net.StandardProtocolFamily" ["INET" "INET6" "UNIX"])

(defhost ServerSocketChannelImpl "sun.nio.ch.ServerSocketChannelImpl" [st]
  {:ifaces [java.io.Closeable]}
  (configureBlocking [this b] (vswap! st assoc :blocking b) this)
  (isBlocking [_] (:blocking @st true))
  (setOption [this _ _] this)
  (bind [this addr] (.bind this addr 50))
  (bind [this addr backlog]
    (if (instance? UnixDomainSocketAddress addr)
      (vswap! st assoc :fd (snabb.impl/sock-listen-unix* (str (.getPath addr)) (or backlog 50)) :unix addr)
      (let [[h p] (if addr (endpoint addr) [nil 0])] (listen! st h p backlog)))
    this)
  (getLocalAddress [_]
    (when (:closed @st) (throw (java.nio.channels.ClosedChannelException.)))
    (or (:unix @st) (InetSocketAddress. "0.0.0.0" (snabb.impl/sock-port* (fd! st) true))))
  (register [this sel ops] (register! this sel ops nil))
  (register [this sel ops att] (register! this sel ops att))
  (accept [_]
    (let [fd (fd! st)]
      (when (or (:blocking @st true) (snabb.impl/sock-ready* fd true 0))
        (when-let [c (snabb.impl/sock-accept* fd 0)]
          (new* SocketChannelImpl (volatile! {:fd c :blocking true}))))))
  (socket [_] (new* ServerSocket st))
  (isOpen [_] (not (:closed @st)))
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd)) (vswap! st assoc :fd nil :closed true) nil))

;; A Unix domain socket's address: its path (Java 16).
(defhost UnixDomainSocketAddress "java.net.UnixDomainSocketAddress" [path]
  {:statics {"of" (fn [p] (new* UnixDomainSocketAddress (if (string? p) (java.nio.file.Paths/get p (into-array String [])) p)))}}
  (getPath [_] path)
  (equals [_ o] (and (instance? UnixDomainSocketAddress o) (= (str path) (str (.getPath o)))))
  (hashCode [_] (hash (str path)))
  (toString [_] (str path)))

(defhost SocketChannelImpl "sun.nio.ch.SocketChannelImpl" [st]
  {:ifaces [java.io.Closeable]}
  (configureBlocking [this b] (vswap! st assoc :blocking b) this)
  (isBlocking [_] (:blocking @st true))
  (connect [_ addr]
    (if (instance? UnixDomainSocketAddress addr)
      (vswap! st assoc :fd (snabb.impl/sock-connect-unix* (str (.getPath addr))) :unix (str (.getPath addr)))
      (let [[h p] (endpoint addr)] (socket-connect! st h p 0)))
    true)
  (finishConnect [_] true)
  (isConnected [_] (some? (:fd @st)))
  (setOption [this _ _] this)
  (register [this sel ops] (register! this sel ops nil))
  (register [this sel ops att] (register! this sel ops att))
  (read [_ buf]
    (let [fd (fd! st)]
      (if (and (not (:blocking @st true)) (not (snabb.impl/sock-ready* fd true 0)))
        0
        (if-let [b (snabb.impl/sock-read* fd (.remaining buf) 0)]
          (do (.put buf b) (alength b))
          -1))))
  (write [_ buf]
    (let [a (byte-array (.remaining buf))]
      (.get buf a)
      (snabb.impl/sock-write* (fd! st) a)
      (alength a)))
  (socket [_] (new* Socket st))
  (getRemoteAddress [_] (InetSocketAddress. "127.0.0.1" (snabb.impl/sock-port* (fd! st) false)))
  (isOpen [_] (not (:closed @st)))
  (close [_] (when-let [fd (:fd @st)] (snabb.impl/sock-close* fd)) (vswap! st assoc :fd nil :closed true) nil))

;; Streams over a channel: its socket's (blocking reads and writes).
(def Channels (snabb.impl/host-class* "java.nio.channels.Channels" nil [] [] {}))
(snabb.impl/host-statics!* Channels {"newInputStream" (fn [ch] (new* SocketInputStream (snabb.impl/field* ch 0)))
                                      "newOutputStream" (fn [ch] (new* SocketOutputStream (snabb.impl/field* ch 0)))})

(def ServerSocketChannel (snabb.host/interface* "java.nio.channels.ServerSocketChannel"))
;; open takes a protocol family too (UNIX for a Unix domain socket).
(snabb.impl/host-statics!* ServerSocketChannel {"open" (fn ([] (new* ServerSocketChannelImpl (volatile! {:blocking true})))
                                                           ([_family] (new* ServerSocketChannelImpl (volatile! {:blocking true}))))})
(def SocketChannel (snabb.host/interface* "java.nio.channels.SocketChannel"))
(snabb.impl/host-statics!* SocketChannel {"open" (fn ([] (new* SocketChannelImpl (volatile! {:blocking true})))
                                                     ([x] (if (instance? StandardProtocolFamily x)
                                                            (new* SocketChannelImpl (volatile! {:blocking true}))
                                                            (doto (new* SocketChannelImpl (volatile! {:blocking true})) (.connect x)))))})

;; ---------------------------------------------------------------- javax.net.ssl
;; An SSLSocket's handshake is a TLS connection of its own (tls-handshake*),
;; made after the plain connect that createSocket does.

(defhost SSLSocket "sun.security.ssl.SSLSocketImpl" [sock host port]
  {:ifaces [java.io.Closeable]}
  (startHandshake [_] (snabb.impl/tls-handshake* host port) nil)
  (isConnected [_] (.isConnected sock))
  (getPort [_] port)
  (close [_] (.close sock)))

(defhost SSLSocketFactory "sun.security.ssl.SSLSocketFactoryImpl" []
  {}
  (createSocket [_ host port] (new* SSLSocket (Socket. host port) host port))
  (createSocket [_ s host port _auto-close] (new* SSLSocket s host port)))

(def ^:private default-ssl-factory (new* SSLSocketFactory))

(def SSLSocketFactoryClass (snabb.impl/host-class* "javax.net.ssl.SSLSocketFactory" nil [] [] {}))
(snabb.impl/host-statics!* SSLSocketFactoryClass {"getDefault" (fn [] default-ssl-factory)})

;; SecureRandom on the kernel's CSPRNG (random-bytes*).
(defn- random-long []
  (reduce (fn [acc b] (bit-or (bit-shift-left acc 8) (bit-and b 0xff))) 0 (snabb.impl/random-bytes* 8)))

(defhost SecureRandom "java.security.SecureRandom" []
  {:new (fn ([] (new* SecureRandom)) ([_seed] (new* SecureRandom)))}
  (nextBytes [_ arr]
    (let [bs (snabb.impl/random-bytes* (alength arr))]
      (dotimes [i (alength arr)] (aset-byte arr i (aget bs i)))
      nil))
  (nextLong [_] (random-long))
  (nextInt [_] (unchecked-int (random-long)))
  (nextInt [_ bound]
    (when-not (pos? bound) (throw (IllegalArgumentException. "bound must be positive")))
    (mod (bit-shift-right (random-long) 1) bound))
  (nextDouble [_] (/ (double (unsigned-bit-shift-right (random-long) 11)) 9007199254740992.0))
  (nextBoolean [_] (neg? (random-long)))
  (getAlgorithm [_] "NativePRNG")
  (toString [_] "NativePRNG"))

(snabb.impl/host-statics!* SecureRandom {"getInstanceStrong" (fn [] (new* SecureRandom))
                                          "getInstance" (fn [& _] (new* SecureRandom))})

;; TLS here verifies servers against the system's CA certificates (lib_net.zig).
;; The trust and key manager types exist so code that builds an SSLContext
;; from them loads and runs; key and trust stores themselves cannot be
;; loaded, so code that reads one fails there, where it reads the store.
(def TrustManager (snabb.host/interface* "javax.net.ssl.TrustManager"))
(def X509TrustManager (snabb.host/interface* "javax.net.ssl.X509TrustManager"))
(def KeyManager (snabb.host/interface* "javax.net.ssl.KeyManager"))
(def X509Certificate (snabb.host/interface* "java.security.cert.X509Certificate"))

(defhost KeyStore "java.security.KeyStore" [type]
  {}
  (getType [_] type)
  (load [_ _in _pass] (throw (java.security.GeneralSecurityException. "snabb loads no key stores"))))
(snabb.impl/host-statics!* KeyStore {"getInstance" (fn [t] (new* KeyStore t))
                                      "getDefaultType" (fn [] "pkcs12")})

(defhost KeyManagerFactory "javax.net.ssl.KeyManagerFactory" [alg]
  {}
  (getAlgorithm [_] alg)
  (init [_ _ks _pass] nil)
  (getKeyManagers [_] (into-array KeyManager [])))
(snabb.impl/host-statics!* KeyManagerFactory {"getInstance" (fn [a] (new* KeyManagerFactory a))
                                               "getDefaultAlgorithm" (fn [] "SunX509")})

(defhost TrustManagerFactory "javax.net.ssl.TrustManagerFactory" [alg]
  {}
  (getAlgorithm [_] alg)
  (init [_ _ks] nil)
  (getTrustManagers [_] (into-array TrustManager [])))
(snabb.impl/host-statics!* TrustManagerFactory {"getInstance" (fn [a] (new* TrustManagerFactory a))
                                                 "getDefaultAlgorithm" (fn [] "PKIX")})

;; An SSLContext keeps what init was given; HttpClient's sslContext takes it.
(defhost SSLContext "javax.net.ssl.SSLContext" [protocol st]
  {}
  (getProtocol [_] protocol)
  (init [_ km tm sr] (vreset! st {:key-managers km :trust-managers tm :random sr}) nil)
  (getSocketFactory [_] default-ssl-factory))

(def ^:private default-ssl-context (new* SSLContext "Default" (volatile! {})))

;; Kept as given; the TLS handshake chooses its own suites and versions.
(defhost SSLParameters "javax.net.ssl.SSLParameters" [st]
  {:new (fn ([] (new* SSLParameters (volatile! {})))
          ([ciphers] (new* SSLParameters (volatile! {:ciphers ciphers})))
          ([ciphers protocols] (new* SSLParameters (volatile! {:ciphers ciphers :protocols protocols}))))}
  (setCipherSuites [_ cs] (vswap! st assoc :ciphers cs) nil)
  (getCipherSuites [_] (:ciphers @st))
  (setProtocols [_ ps] (vswap! st assoc :protocols ps) nil)
  (getProtocols [_] (:protocols @st)))
(snabb.impl/host-statics!* SSLContext {"getInstance" (fn ([p] (new* SSLContext p (volatile! {}))) ([p _provider] (new* SSLContext p (volatile! {}))))
                                        "getDefault" (fn [] default-ssl-context)})
