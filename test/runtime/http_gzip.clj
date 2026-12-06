;; A gzip or deflate HTTP response must come back as Java's HttpClient and
;; babashka.http-client give it, whatever shape its deflate stream has
;; (T316). Zig 0.15's flate decompressor panicked, reached unreachable code,
;; on a fixed-Huffman block whose match crossed its window's end: Ashby's
;; job boards sent such streams, and snabb died fetching them. Streams here
;; are built by hand (fixed-Huffman and stored blocks, the shapes gzip -6
;; never writes) and served from a local server, so no network is needed.
;;   build/snabb test/runtime/http_gzip.clj      (bb, a real Babashka, agrees)
(require '[babashka.http-client :as http]
         '[org.httpkit.server :as server]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop])
(import '[java.io ByteArrayInputStream ByteArrayOutputStream]
        '[java.util.zip CRC32])

;; ------------------------------------------------------------ a deflater
;; RFC 1951 by hand: ops are [:lit byte] and [:match length distance],
;; grouped in blocks, each :fixed (fixed Huffman codes) or :stored.

(def len-base [3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258])
(def len-extra [0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0])
(def dist-base [1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577])
(def dist-extra [0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13])

(defn code-of [bases v]
  (loop [i (dec (count bases))] (if (<= (bases i) v) i (recur (dec i)))))

(defn bit-writer [] (volatile! {:out (ByteArrayOutputStream.) :acc 0 :n 0}))

(defn put-bits!
  "n bits of v, least significant first, as deflate packs its fields."
  [w v n]
  (dotimes [i n]
    (let [{:keys [out acc n]} @w
          acc (bit-or acc (bit-shift-left (bit-and (bit-shift-right v i) 1) n))]
      (if (= n 7)
        (do (.write ^ByteArrayOutputStream out (int acc)) (vswap! w assoc :acc 0 :n 0))
        (vswap! w assoc :acc acc :n (inc n))))))

(defn put-code!
  "A Huffman code of n bits, most significant first."
  [w code n]
  (doseq [i (range (dec n) -1 -1)] (put-bits! w (bit-and (bit-shift-right code i) 1) 1)))

(defn align! [w] (while (pos? (:n @w)) (put-bits! w 0 1)))

(defn put-lit-len! [w sym]
  (cond (<= sym 143) (put-code! w (+ 0x30 sym) 8)
        (<= sym 255) (put-code! w (+ 0x190 (- sym 144)) 9)
        (<= sym 279) (put-code! w (- sym 256) 7)
        :else (put-code! w (+ 0xc0 (- sym 280)) 8)))

(defn apply-op [out op]
  (case (first op)
    :lit (conj out (second op))
    :match (let [[_ len dist] op
                 start (- (count out) dist)]
             (loop [out out i 0]
               (if (= i len) out (recur (conj out (nth out (+ start i))) (inc i)))))))

(defn deflate-raw
  "[raw deflate bytes, the bytes they inflate to] for blocks of ops."
  [blocks]
  (let [w (bit-writer)]
    (loop [bs blocks data []]
      (if-let [[kind ops] (first bs)]
        (let [final (if (next bs) 0 1)]
          (case kind
            :fixed (do (put-bits! w final 1) (put-bits! w 1 2)
                       (doseq [[k a b] ops]
                         (if (= k :lit)
                           (put-lit-len! w a)
                           (let [lc (code-of len-base a) dc (code-of dist-base b)]
                             (put-lit-len! w (+ 257 lc))
                             (put-bits! w (- a (len-base lc)) (len-extra lc))
                             (put-code! w dc 5)
                             (put-bits! w (- b (dist-base dc)) (dist-extra dc)))))
                       (put-lit-len! w 256))
            :stored (let [lits (map second ops) n (count lits)]
                      (put-bits! w final 1) (put-bits! w 0 2) (align! w)
                      (put-bits! w n 16) (put-bits! w (bit-xor n 0xffff) 16)
                      (doseq [b lits] (put-bits! w b 8))))
          (recur (next bs) (reduce apply-op data ops)))
        (do (align! w)
            [(.toByteArray ^ByteArrayOutputStream (:out @w))
             (byte-array (map unchecked-byte data))])))))

(defn adler32 [^bytes data]
  (let [[a b] (reduce (fn [[a b] x] (let [a (mod (+ a (bit-and x 0xff)) 65521)] [a (mod (+ b a) 65521)]))
                      [1 0] data)]
    (+ (* b 65536) a)))

(defn le32 [v] (map #(unchecked-byte (bit-and (bit-shift-right v (* 8 %)) 0xff)) (range 4)))

(defn gzip-member [blocks]
  (let [[raw data] (deflate-raw blocks)
        crc (doto (CRC32.) (.update ^bytes data))]
    [(concat [0x1f 0x8b 8 0 0 0 0 0 0 0xff] raw (le32 (.getValue crc)) (le32 (alength ^bytes data))) data]))

(defn frame
  "[the body as sent, the bytes it means, its Content-Encoding]."
  [framing members]
  (case framing
    :gzip (let [ms (map gzip-member members)]
            [(byte-array (map unchecked-byte (mapcat first ms))) (byte-array (mapcat (comp seq second) ms)) "gzip"])
    :zlib (let [[raw data] (deflate-raw (first members))
                a (adler32 data)]
            [(byte-array (map unchecked-byte (concat [0x78 0x01] raw (map #(bit-and (bit-shift-right a (* 8 %)) 0xff) [3 2 1 0]))))
             data "deflate"])
    :raw (let [[raw data] (deflate-raw (first members))] [raw data "deflate"])))

;; ------------------------------------------------------------ the server

(def responses (atom {}))

(defn handler [{:keys [uri]}]
  (if-let [{:keys [body enc stream?]} (get @responses uri)]
    {:status 200
     :headers {"Content-Encoding" enc "Content-Type" "application/json"}
     :body (if stream? (ByteArrayInputStream. body) body)}
    {:status 404 :body ""}))

(def stop (server/run-server handler {:ip "127.0.0.1" :port 0}))
(def port (:local-port (meta stop)))

(defn fetch
  "What babashka.http-client returns for this body: its bytes, or the exception."
  [body enc stream?]
  (let [path (str "/" (random-uuid))]
    (swap! responses assoc path {:body body :enc enc :stream? stream?})
    (try (:body (http/get (str "http://127.0.0.1:" port path) {:as :bytes}))
         (catch Exception e e)
         (finally (swap! responses dissoc path)))))

(def failures (atom 0))

(defn check [what ok? detail]
  (println (if ok? "ok  " "FAIL") what (if ok? "" detail))
  (when-not ok? (swap! failures inc)))

;; ------------------------------------------------------------ cases

;; The shape that panicked: in one fixed-Huffman block, a literal and then
;; matches of 258 bytes, so one match crosses the 32 KB window's end.
(let [[body data enc] (frame :gzip [[[:fixed (cons [:lit 97] (repeat 400 [:match 258 1]))]]])
      got (fetch body enc false)]
  (check "a fixed-Huffman gzip body whose match crosses the window inflates"
         (and (bytes? got) (= (seq data) (seq got)))
         (if (bytes? got) (str (count got) " bytes, not " (count data)) (pr-str got))))

;; Any stream: random literals and matches in fixed and stored blocks,
;; framed as gzip (one member or several), zlib or raw deflate, sent with a
;; Content-Length or chunked.
(def gen-blocks
  (gen/let [n-blocks (gen/choose 1 4)
            blocks (gen/vector
                    (gen/let [kind (gen/frequency [[4 (gen/return :fixed)] [1 (gen/return :stored)]])
                              n (gen/frequency [[3 (gen/choose 1 40)] [2 (gen/choose 100 400)]])
                              ops (gen/vector
                                   (gen/frequency
                                    [[3 (gen/fmap (fn [b] [:lit b]) (gen/choose 0 255))]
                                     [2 (gen/let [len (gen/frequency [[1 (gen/choose 3 258)] [2 (gen/return 258)]])
                                                  dist (gen/frequency [[3 (gen/choose 1 8)] [1 (gen/choose 1 32768)]])]
                                          [:match len dist])]])
                                   n)]
                      [kind ops])
                    n-blocks)]
    blocks))

(defn legal
  "blocks with each match's distance cut to the output before it, and a
  stored block's matches made literals."
  [blocks]
  (loop [bs blocks have 0 acc []]
    (if-let [[kind ops] (first bs)]
      (let [[ops have] (reduce (fn [[out have] [k a b]]
                                 (cond (or (= k :lit) (zero? have) (= kind :stored))
                                       [(conj out [:lit (if (= k :lit) a (bit-and a 0xff))]) (inc have)]
                                       :else [(conj out [:match a (min b have)]) (+ have a)]))
                               [[] have] ops)]
        (recur (next bs) have (conj acc [kind ops])))
      acc)))

(def prop-shapes
  (prop/for-all [framing (gen/elements [:gzip :gzip :zlib :raw])
                 members (gen/vector (gen/fmap legal gen-blocks) 1 3)
                 stream? gen/boolean]
    (let [members (if (= framing :gzip) members (take 1 members))
          [body data enc] (frame framing members)
          got (fetch body enc stream?)]
      (and (bytes? got) (= (seq data) (seq got))))))

(let [r (tc/quick-check 60 prop-shapes {:seed 316})]
  (check "60 generated gzip and deflate response shapes come back as the bytes they mean"
         (:pass? r) (pr-str (select-keys r [:seed :num-tests :shrunk]))))

(stop)
(System/exit (if (zero? @failures) 0 1))
