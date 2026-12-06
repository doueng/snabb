;; java.time as scripts use it, written in Clojure: instants, durations,
;; local dates and times, zones (offsets from the zone files, by musl in
;; lib_time.zig), formatters and adjusters. Calendar arithmetic is the
;; proleptic Gregorian of Howard Hinnant's civil-date algorithms.
(ns snabb.time
  (:require [snabb.host :refer [defhost defenum new*]]))

;; The interfaces of the date-times, for instance?.
(def TemporalAccessor (snabb.host/interface* "java.time.temporal.TemporalAccessor"))
(def Temporal (snabb.host/interface* "java.time.temporal.Temporal"))

(declare Instant Duration LocalDate LocalTime LocalDateTime ZonedDateTime ZoneId ZoneOffset
         DayOfWeek Month ChronoUnit instant* duration* duration-of-nanos local-date* local-time* ldt* zdt* zone-offset*
         zdt-of-instant zdt-of-local call-op odt*)

(defn- fld [x i] (snabb.impl/field* x i))

(defn- dt-ex [msg] (throw (java.time.DateTimeException. msg)))

;; ---------------------------------------------------------------- calendar

(defn- days-from-civil [y m d]
  (let [y (if (<= m 2) (dec y) y)
        era (Math/floorDiv (long y) 400)
        yoe (- y (* era 400))
        doy (+ (quot (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (dec d))
        doe (+ (* yoe 365) (quot yoe 4) (- (quot yoe 100)) doy)]
    (+ (* era 146097) doe -719468)))

(defn- civil-from-days [z]
  (let [z (+ z 719468)
        era (Math/floorDiv (long z) 146097)
        doe (- z (* era 146097))
        yoe (quot (+ doe (- (quot doe 1460)) (quot doe 36524) (- (quot doe 146096))) 365)
        y (+ yoe (* era 400))
        doy (- doe (+ (* 365 yoe) (quot yoe 4) (- (quot yoe 100))))
        mp (quot (+ (* 5 doy) 2) 153)
        d (inc (- doy (quot (+ (* 153 mp) 2) 5)))
        m (if (< mp 10) (+ mp 3) (- mp 9))]
    [(if (<= m 2) (inc y) y) m d]))

(defn- leap? [y] (and (zero? (mod y 4)) (or (pos? (mod y 100)) (zero? (mod y 400)))))

(defn- month-length [y m]
  (case (int m) 2 (if (leap? y) 29 28) (4 6 9 11) 30 31))

(defn- pad [n w] (let [s (str (Math/abs (long n)))] (str (when (neg? n) "-") (apply str (repeat (- w (count s)) \0)) s)))

(defn- fraction
  "Java's ISO fraction: nothing for 0, else 3, 6 or 9 digits."
  [nano]
  (cond (zero? nano) ""
        (zero? (mod nano 1000000)) (str "." (pad (quot nano 1000000) 3))
        (zero? (mod nano 1000)) (str "." (pad (quot nano 1000) 6))
        :else (str "." (pad nano 9))))

(defn- date-str [y m d]
  (str (cond (> y 9999) (str "+" y) (neg? y) (str "-" (pad (- y) 4)) :else (pad y 4)) "-" (pad m 2) "-" (pad d 2)))

(defn- time-str [h mi s n]
  (str (pad h 2) ":" (pad mi 2) (when (or (pos? s) (pos? n)) (str ":" (pad s 2) (fraction n)))))

(defn- offset-str [secs]
  (if (zero? secs)
    "Z"
    (let [a (Math/abs (long secs))]
      (str (if (neg? secs) "-" "+") (pad (quot a 3600) 2) ":" (pad (mod (quot a 60) 60) 2)
           (when (pos? (mod a 60)) (str ":" (pad (mod a 60) 2)))))))

(def ^:private day-names ["Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"])
(def ^:private month-names ["January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"])

(defn- dow-of-epoch-day
  "1 (Monday) to 7 (Sunday)."
  [ed]
  (inc (mod (+ ed 3) 7)))

;; ---------------------------------------------------------------- enums

(defenum DayOfWeek "java.time.DayOfWeek" ["MONDAY" "TUESDAY" "WEDNESDAY" "THURSDAY" "FRIDAY" "SATURDAY" "SUNDAY"]
  {:getValue (fn [this] (inc (.ordinal this)))
   :plus (fn [this n] (aget (DayOfWeek/values) (mod (+ (.ordinal this) n) 7)))
   :minus (fn [this n] (aget (DayOfWeek/values) (mod (- (.ordinal this) n) 7)))
   :getDisplayName (fn [this style _locale]
                     (let [full (nth day-names (.ordinal this))]
                       (case (str style) ("SHORT" "SHORT_STANDALONE") (subs full 0 3) ("NARROW" "NARROW_STANDALONE") (subs full 0 1) full)))})

(snabb.impl/host-statics!* DayOfWeek {"of" (fn [n] (if (<= 1 n 7) (aget (DayOfWeek/values) (dec n)) (dt-ex (str "Invalid value for DayOfWeek: " n))))})

(defenum Month "java.time.Month" ["JANUARY" "FEBRUARY" "MARCH" "APRIL" "MAY" "JUNE" "JULY" "AUGUST" "SEPTEMBER" "OCTOBER" "NOVEMBER" "DECEMBER"]
  {:getValue (fn [this] (inc (.ordinal this)))
   :plus (fn [this n] (aget (Month/values) (mod (+ (.ordinal this) n) 12)))
   :minus (fn [this n] (aget (Month/values) (mod (- (.ordinal this) n) 12)))
   :length (fn [this leap] (month-length (if leap 2000 2001) (inc (.ordinal this))))
   :maxLength (fn [this] (month-length 2000 (inc (.ordinal this))))
   :getDisplayName (fn [this style _locale]
                     (let [full (nth month-names (.ordinal this))]
                       (case (str style) ("SHORT" "SHORT_STANDALONE") (subs full 0 3) ("NARROW" "NARROW_STANDALONE") (subs full 0 1) full)))})

(snabb.impl/host-statics!* Month {"of" (fn [n] (if (<= 1 n 12) (aget (Month/values) (dec n)) (dt-ex (str "Invalid value for MonthOfYear: " n))))})

(defenum TextStyle "java.time.format.TextStyle" ["FULL" "FULL_STANDALONE" "SHORT" "SHORT_STANDALONE" "NARROW" "NARROW_STANDALONE"])

(def ^:private unit-nanos
  {"NANOS" 1 "MICROS" 1000 "MILLIS" 1000000 "SECONDS" 1000000000 "MINUTES" 60000000000
   "HOURS" 3600000000000 "HALF_DAYS" 43200000000000 "DAYS" 86400000000000 "WEEKS" 604800000000000})

(defenum ChronoUnit "java.time.temporal.ChronoUnit"
  ["NANOS" "MICROS" "MILLIS" "SECONDS" "MINUTES" "HOURS" "HALF_DAYS" "DAYS" "WEEKS" "MONTHS" "YEARS" "DECADES" "CENTURIES" "MILLENNIA" "ERAS" "FOREVER"]
  {:toString (fn [this] (-> (snabb.impl/field* this 0) clojure.string/lower-case (clojure.string/split #"_")
                            (->> (map clojure.string/capitalize) (apply str))))
   :getDuration (fn [this] (duration-of-nanos (unit-nanos (.name this))))
   :between (fn [this a b] (.until a b this))
   :isDateBased (fn [this] (>= (.ordinal this) 7))
   :isTimeBased (fn [this] (< (.ordinal this) 7))})

;; ---------------------------------------------------------------- zones

(defn- region-offset
  "[offset-seconds abbreviation] of zone id at epoch second sec, or nil."
  [id sec]
  (snabb.impl/tz-offset* id sec))

(defn- parse-offset
  "Seconds of an offset id: Z, +h, +hh, +hh:mm, +hhmm, +hh:mm:ss; or nil."
  [s]
  (if (#{"Z" "z"} s)
    0
    (when-let [[_ sign h m sec] (re-matches #"([+-])(\d{1,2})(?::?(\d{2}))?(?::?(\d{2}))?" s)]
      (let [t (+ (* 3600 (parse-long h)) (* 60 (or (some-> m parse-long) 0)) (or (some-> sec parse-long) 0))]
        (when (<= t 64800) (if (= sign "-") (- t) t))))))

(def ZoneId (snabb.impl/host-class* "java.time.ZoneId" nil [] [] {}))

(defhost ZoneRegion "java.time.ZoneRegion" [id]
  {:super ZoneId}
  (getId [_] id)
  (toString [_] id)
  (normalized [this] this)
  (getRules [this] this)
  (getOffset [_ inst] (zone-offset* (first (region-offset id (if (instance? Instant inst) (.getEpochSecond inst) inst)))))
  (isFixedOffset [_] false)
  (equals [_ o] (and (instance? ZoneId o) (= id (.getId o))))
  (hashCode [_] (hash id)))

(defhost ZoneOffset "java.time.ZoneOffset" [secs]
  {:super ZoneId :ifaces [Comparable TemporalAccessor]}
  (getTotalSeconds [_] secs)
  (getId [_] (offset-str secs))
  (toString [_] (offset-str secs))
  (normalized [this] this)
  (getRules [this] this)
  (getOffset [this _inst] this)
  (isFixedOffset [_] true)
  (compareTo [_ o] (compare (.getTotalSeconds o) secs))
  (equals [_ o] (and (instance? ZoneOffset o) (= secs (.getTotalSeconds o))))
  (hashCode [_] (hash secs)))

(def ^:private offsets (atom {}))

(defn- zone-offset* [secs]
  (or (@offsets secs) (let [z (new* ZoneOffset secs)] (swap! offsets assoc secs z) z)))

(defn- zone-of [s]
  (let [s (str s)]
    (or (when-let [o (parse-offset s)] (zone-offset* o))
        (when-let [[_ pre off] (re-matches #"(UTC|GMT|UT)([+-].*)?" s)]
          (if off
            (new* ZoneRegion (str pre (offset-str (or (parse-offset off) (dt-ex (str "Invalid ID for offset-based ZoneId: " s))))))
            (new* ZoneRegion s)))
        (when (region-offset s 0) (new* ZoneRegion s))
        (if (re-matches #"[A-Za-z][A-Za-z0-9~/._+-]+" s)
          (throw (java.time.zone.ZoneRulesException. (str "Unknown time-zone ID: " s)))
          (dt-ex (str "Invalid ID for region-based ZoneId, invalid format: " s))))))

(defn- offset-at
  "Offset seconds of zone at epoch second sec."
  [zone sec]
  (if (instance? ZoneOffset zone)
    (.getTotalSeconds zone)
    (let [id (.getId zone)]
      (if-let [[_ _ off] (re-matches #"(UTC|GMT|UT)([+-].*)?" id)]
        (if off (parse-offset off) 0)
        (or (first (region-offset id sec)) 0)))))

(defn- system-zone []
  ;; user.timezone wins when set, as Java reads it for the default zone.
  (let [p (System/getProperty "user.timezone")]
    (zone-of (if (seq p) p (snabb.impl/tz-default*)))))

(snabb.impl/host-statics!* ZoneId {"of" (fn ([s] (zone-of s)) ([s _aliases] (zone-of s)))
                                    "systemDefault" system-zone
                                    "SHORT_IDS" {}})
(snabb.impl/host-statics!* ZoneOffset {"UTC" (zone-offset* 0)
                                        "MIN" (zone-offset* -64800)
                                        "MAX" (zone-offset* 64800)
                                        "of" (fn [s] (zone-offset* (or (parse-offset s) (dt-ex (str "Invalid ID for ZoneOffset, invalid format: " s)))))
                                        "ofHours" (fn [h] (zone-offset* (* 3600 h)))
                                        "ofHoursMinutes" (fn [h m] (zone-offset* (+ (* 3600 h) (* 60 m))))
                                        "ofTotalSeconds" (fn [s] (zone-offset* s))})

;; ---------------------------------------------------------------- Duration

(defn- duration* [sec nano]
  (let [sec (+ sec (Math/floorDiv (long nano) 1000000000))
        nano (Math/floorMod (long nano) 1000000000)]
    (new* Duration sec nano)))

(defn- duration-of-nanos [n] (duration* 0 n))

(defn- nanos-of [d] (+ (* (fld d 0) 1000000000) (fld d 1)))

(defn- unit-duration [n unit]
  (let [u (str unit)]
    (if-let [k (unit-nanos (.name unit))]
      (duration-of-nanos (* n k))
      (dt-ex (str "Unit must not have an estimated duration")))))

(defn- duration-str [seconds nanos]
  (if (and (zero? seconds) (zero? nanos))
    "PT0S"
    (let [eff (if (and (neg? seconds) (pos? nanos)) (inc seconds) seconds)
          hours (quot eff 3600)
          minutes (quot (rem eff 3600) 60)
          secs (rem eff 60)
          head (str "PT" (when-not (zero? hours) (str hours "H")) (when-not (zero? minutes) (str minutes "M")))]
      (if (and (zero? secs) (zero? nanos) (> (count head) 2))
        head
        (str head
             (if (and (neg? seconds) (pos? nanos)) (if (zero? secs) "-0" secs) secs)
             (when (pos? nanos)
               (let [digits (str (if (neg? seconds) (- 2000000000 nanos) (+ nanos 1000000000)))]
                 (str "." (clojure.string/replace (subs digits 1) #"0+$" ""))))
             "S")))))

(declare epoch-nanos)

(defhost Duration "java.time.Duration" [sec nano]
  {:ifaces [Comparable]}
  (getSeconds [_] sec)
  (toSeconds [_] sec)
  (getNano [_] nano)
  (toNanos [this] (nanos-of this))
  (toMillis [_] (+ (* sec 1000) (quot nano 1000000)))
  (toMinutes [_] (quot sec 60))
  (toHours [_] (quot sec 3600))
  (toDays [_] (quot sec 86400))
  (toDaysPart [_] (quot sec 86400))
  (toHoursPart [_] (rem (quot sec 3600) 24))
  (toMinutesPart [_] (rem (quot sec 60) 60))
  (toSecondsPart [_] (rem sec 60))
  (toMillisPart [_] (quot nano 1000000))
  (toNanosPart [_] nano)
  (plus [this d] (duration* (+ sec (fld d 0)) (+ nano (fld d 1))))
  (plus [this n unit] (.plus this (unit-duration n unit)))
  (minus [this d] (duration* (- sec (fld d 0)) (- nano (fld d 1))))
  (minus [this n unit] (.minus this (unit-duration n unit)))
  (plusNanos [_ n] (duration* sec (+ nano n)))
  (plusMillis [_ n] (duration* sec (+ nano (* n 1000000))))
  (plusSeconds [_ n] (duration* (+ sec n) nano))
  (plusMinutes [_ n] (duration* (+ sec (* 60 n)) nano))
  (plusHours [_ n] (duration* (+ sec (* 3600 n)) nano))
  (plusDays [_ n] (duration* (+ sec (* 86400 n)) nano))
  (minusNanos [_ n] (duration* sec (- nano n)))
  (minusMillis [_ n] (duration* sec (- nano (* n 1000000))))
  (minusSeconds [_ n] (duration* (- sec n) nano))
  (minusMinutes [_ n] (duration* (- sec (* 60 n)) nano))
  (minusHours [_ n] (duration* (- sec (* 3600 n)) nano))
  (minusDays [_ n] (duration* (- sec (* 86400 n)) nano))
  (multipliedBy [this k] (duration-of-nanos (* (nanos-of this) k)))
  (dividedBy [this k] (if (instance? Duration k) (quot (nanos-of this) (nanos-of k)) (duration-of-nanos (quot (nanos-of this) k))))
  (negated [this] (duration-of-nanos (- (nanos-of this))))
  (abs [this] (if (neg? sec) (.negated this) this))
  (isNegative [_] (neg? sec))
  (isPositive [_] (or (pos? sec) (and (zero? sec) (pos? nano))))
  (isZero [_] (and (zero? sec) (zero? nano)))
  (withSeconds [_ s] (duration* s nano))
  (withNanos [_ n] (duration* sec n))
  (compareTo [this o] (compare (nanos-of this) (nanos-of o)))
  (equals [this o] (and (instance? Duration o) (= (nanos-of this) (nanos-of o))))
  (hashCode [_] (hash [sec nano]))
  (toString [_] (duration-str sec nano)))

(defn- parse-duration [s]
  (let [m (re-matches #"([-+]?)P(?:([-+]?\d+)D)?(?:T(?:([-+]?\d+)H)?(?:([-+]?\d+)M)?(?:([-+]?\d+)(?:[.,](\d{0,9}))?S)?)?" (clojure.string/upper-case s))]
    (when-not m (throw (java.time.format.DateTimeParseException. (str "Text cannot be parsed to a Duration"))))
    (let [[_ sign d h mi sec frac] m
          n #(if % (parse-long (clojure.string/replace % "+" "")) 0)
          total (+ (* 86400 (n d)) (* 3600 (n h)) (* 60 (n mi)) (n sec))
          fr (if frac (* (if (clojure.string/starts-with? (or sec "") "-") -1 1) (parse-long (subs (str frac "000000000") 0 9))) 0)
          dur (duration* total fr)]
      (if (= sign "-") (.negated dur) dur))))

(snabb.impl/host-statics!*
 Duration
 {"ZERO" (duration* 0 0)
  "ofNanos" (fn [n] (duration-of-nanos n))
  "ofMillis" (fn [n] (duration* (Math/floorDiv (long n) 1000) (* 1000000 (Math/floorMod (long n) 1000))))
  "ofSeconds" (fn ([s] (duration* s 0)) ([s n] (duration* s n)))
  "ofMinutes" (fn [n] (duration* (* 60 n) 0))
  "ofHours" (fn [n] (duration* (* 3600 n) 0))
  "ofDays" (fn [n] (duration* (* 86400 n) 0))
  "of" (fn [n unit] (unit-duration n unit))
  "parse" parse-duration
  "between" (fn [a b] (duration-of-nanos (- (epoch-nanos b) (epoch-nanos a))))})

;; ---------------------------------------------------------------- Instant

(defn- instant* [sec nano]
  (new* Instant (+ sec (Math/floorDiv (long nano) 1000000000)) (Math/floorMod (long nano) 1000000000)))

(defn- instant-str [sec nano]
  (let [days (Math/floorDiv (long sec) 86400)
        sod (Math/floorMod (long sec) 86400)
        [y m d] (civil-from-days days)]
    (str (date-str y m d) "T" (pad (quot sod 3600) 2) ":" (pad (rem (quot sod 60) 60) 2) ":" (pad (rem sod 60) 2) (fraction nano) "Z")))

(defn- truncate-nanos [n unit]
  (let [u (or (unit-nanos (.name unit)) (dt-ex "Unit is too large to be used for truncation"))]
    (- n (Math/floorMod (long n) (long u)))))

(defhost Instant "java.time.Instant" [sec nano]
  {:ifaces [Comparable Temporal TemporalAccessor]}
  (getEpochSecond [_] sec)
  (getNano [_] nano)
  (toEpochMilli [_] (+ (* sec 1000) (quot nano 1000000)))
  (plus [_ d] (if (instance? Duration d) (instant* (+ sec (fld d 0)) (+ nano (fld d 1))) (dt-ex "Unsupported amount")))
  (plus [this n unit] (.plus this (unit-duration n unit)))
  (minus [_ d] (instant* (- sec (fld d 0)) (- nano (fld d 1))))
  (minus [this n unit] (.minus this (unit-duration n unit)))
  (plusSeconds [_ n] (instant* (+ sec n) nano))
  (plusMillis [_ n] (instant* sec (+ nano (* n 1000000))))
  (plusNanos [_ n] (instant* sec (+ nano n)))
  (minusSeconds [_ n] (instant* (- sec n) nano))
  (minusMillis [_ n] (instant* sec (- nano (* n 1000000))))
  (minusNanos [_ n] (instant* sec (- nano n)))
  (isBefore [this o] (neg? (.compareTo this o)))
  (isAfter [this o] (pos? (.compareTo this o)))
  (atZone [this zone] (zdt-of-instant this zone))
  (atOffset [this zone] (zdt-of-instant this zone))
  (truncatedTo [_ unit] (let [n (truncate-nanos (+ (* (mod sec 86400) 1000000000) nano) unit)]
                          (instant* (- sec (mod sec 86400)) n)))
  (until [this end unit] (quot (- (epoch-nanos end) (epoch-nanos this)) (unit-nanos (.name unit))))
  (getLong [_ field] (case (str field) "InstantSeconds" sec "NanoOfSecond" nano "MilliOfSecond" (quot nano 1000000) "MicroOfSecond" (quot nano 1000)))
  (compareTo [_ o] (let [c (compare sec (fld o 0))] (if (zero? c) (compare nano (fld o 1)) c)))
  (equals [_ o] (and (instance? Instant o) (= sec (fld o 0)) (= nano (fld o 1))))
  (hashCode [_] (hash [sec nano]))
  (toString [_] (instant-str sec nano)))

(declare parse-iso-instant)

(snabb.impl/host-statics!*
 Instant
 {"EPOCH" (instant* 0 0)
  "MIN" (instant* -31557014167219200 0)
  "MAX" (instant* 31556889864403199 999999999)
  "now" (fn ([] (let [[s n] (snabb.impl/time-now*)] (instant* s n))) ([_clock] (let [[s n] (snabb.impl/time-now*)] (instant* s n))))
  "ofEpochMilli" (fn [ms] (instant* (Math/floorDiv (long ms) 1000) (* 1000000 (Math/floorMod (long ms) 1000))))
  "ofEpochSecond" (fn ([s] (instant* s 0)) ([s n] (instant* s n)))
  "parse" (fn [s] (parse-iso-instant s))
  "from" (fn [t] (.toInstant t))})

;; ---------------------------------------------------------------- LocalDate

(defn- month-num [m] (if (number? m) m (.getValue m)))

(defn- local-date* [y m d]
  (let [m (month-num m)]
    (when-not (<= 1 m 12) (dt-ex (str "Invalid value for MonthOfYear (valid values 1 - 12): " m)))
    (when-not (<= 1 d 31) (dt-ex (str "Invalid value for DayOfMonth (valid values 1 - 28/31): " d)))
    (when (> d (month-length y m))
      (dt-ex (if (and (= m 2) (= d 29))
               (str "Invalid date 'February 29' as '" y "' is not a leap year")
               (str "Invalid date '" (clojure.string/upper-case (nth month-names (dec m))) " " d "'"))))
    (new* LocalDate y m d)))

(defn- date-of-epoch-day [ed] (apply new* LocalDate (civil-from-days ed)))

(defn- epoch-day [date] (days-from-civil (fld date 0) (fld date 1) (fld date 2)))

(defn- plus-months [date n]
  (let [total (+ (* 12 (fld date 0)) (dec (fld date 1)) n)
        y (Math/floorDiv (long total) 12)
        m (inc (Math/floorMod (long total) 12))]
    (new* LocalDate y m (min (fld date 2) (month-length y m)))))

(defn- months-between [a b]
  (let [pm (fn [d] (+ (* 12 (fld d 0)) (dec (fld d 1))))
        packed (fn [d] (+ (* 32 (pm d)) (fld d 2)))]
    (quot (- (packed b) (packed a)) 32)))

(defn- date-until [a b unit]
  (case (.name unit)
    "DAYS" (- (epoch-day b) (epoch-day a))
    "WEEKS" (quot (- (epoch-day b) (epoch-day a)) 7)
    "MONTHS" (months-between a b)
    "YEARS" (quot (months-between a b) 12)
    "DECADES" (quot (months-between a b) 120)
    "CENTURIES" (quot (months-between a b) 1200)
    (dt-ex (str "Unsupported unit: " unit))))

(defn- date-plus [date n unit]
  (case (.name unit)
    "DAYS" (date-of-epoch-day (+ (epoch-day date) n))
    "WEEKS" (date-of-epoch-day (+ (epoch-day date) (* 7 n)))
    "MONTHS" (plus-months date n)
    "YEARS" (plus-months date (* 12 n))
    "DECADES" (plus-months date (* 120 n))
    "CENTURIES" (plus-months date (* 1200 n))
    (dt-ex (str "Unsupported unit: " unit))))

(declare format-temporal adjust)


;; ---------------------------------------------------------------- ChronoField

(def ^:private chrono-fields
  ;; [constant toString getter-on-a-temporal]
  [["NANO_OF_SECOND" "NanoOfSecond" #(.getNano %)]
   ["NANO_OF_DAY" "NanoOfDay" #(.toNanoOfDay (.toLocalTime %))]
   ["MICRO_OF_SECOND" "MicroOfSecond" #(quot (.getNano %) 1000)]
   ["MICRO_OF_DAY" "MicroOfDay" #(quot (.toNanoOfDay (.toLocalTime %)) 1000)]
   ["MILLI_OF_SECOND" "MilliOfSecond" #(quot (.getNano %) 1000000)]
   ["MILLI_OF_DAY" "MilliOfDay" #(quot (.toNanoOfDay (.toLocalTime %)) 1000000)]
   ["SECOND_OF_MINUTE" "SecondOfMinute" #(.getSecond %)]
   ["SECOND_OF_DAY" "SecondOfDay" #(.toSecondOfDay (.toLocalTime %))]
   ["MINUTE_OF_HOUR" "MinuteOfHour" #(.getMinute %)]
   ["MINUTE_OF_DAY" "MinuteOfDay" #(+ (* 60 (.getHour %)) (.getMinute %))]
   ["HOUR_OF_AMPM" "HourOfAmPm" #(mod (.getHour %) 12)]
   ["CLOCK_HOUR_OF_AMPM" "ClockHourOfAmPm" #(let [h (mod (.getHour %) 12)] (if (zero? h) 12 h))]
   ["HOUR_OF_DAY" "HourOfDay" #(.getHour %)]
   ["CLOCK_HOUR_OF_DAY" "ClockHourOfDay" #(let [h (.getHour %)] (if (zero? h) 24 h))]
   ["AMPM_OF_DAY" "AmPmOfDay" #(quot (.getHour %) 12)]
   ["DAY_OF_WEEK" "DayOfWeek" #(.getValue (.getDayOfWeek %))]
   ["ALIGNED_DAY_OF_WEEK_IN_MONTH" "AlignedDayOfWeekInMonth" #(inc (mod (dec (.getDayOfMonth %)) 7))]
   ["ALIGNED_DAY_OF_WEEK_IN_YEAR" "AlignedDayOfWeekInYear" #(inc (mod (dec (.getDayOfYear %)) 7))]
   ["DAY_OF_MONTH" "DayOfMonth" #(.getDayOfMonth %)]
   ["DAY_OF_YEAR" "DayOfYear" #(.getDayOfYear %)]
   ["EPOCH_DAY" "EpochDay" #(.toEpochDay (.toLocalDate %))]
   ["ALIGNED_WEEK_OF_MONTH" "AlignedWeekOfMonth" #(inc (quot (dec (.getDayOfMonth %)) 7))]
   ["ALIGNED_WEEK_OF_YEAR" "AlignedWeekOfYear" #(inc (quot (dec (.getDayOfYear %)) 7))]
   ["MONTH_OF_YEAR" "MonthOfYear" #(.getMonthValue %)]
   ["PROLEPTIC_MONTH" "ProlepticMonth" #(+ (* 12 (.getYear %)) (dec (.getMonthValue %)))]
   ["YEAR_OF_ERA" "YearOfEra" #(let [y (.getYear %)] (if (pos? y) y (- 1 y)))]
   ["YEAR" "Year" #(.getYear %)]
   ["ERA" "Era" #(if (pos? (.getYear %)) 1 0)]
   ["INSTANT_SECONDS" "InstantSeconds" #(.toEpochSecond %)]
   ["OFFSET_SECONDS" "OffsetSeconds" #(.getTotalSeconds (.getOffset %))]])

(defenum ChronoField "java.time.temporal.ChronoField"
  (mapv first chrono-fields)
  {:toString (fn [this] (nth (nth chrono-fields (.ordinal this)) 1))
   :isDateBased (fn [this] (<= 15 (.ordinal this) 27))
   :isTimeBased (fn [this] (< (.ordinal this) 15))})

(def ^:private date-fields (set (map first (subvec chrono-fields 15 28))))
(def ^:private time-fields (set (map first (subvec chrono-fields 0 15))))

(defn- field-supported? [kind field]
  (let [n (.name field)]
    (case kind
      :date (contains? date-fields n)
      :time (contains? time-fields n)
      :date-time (or (contains? date-fields n) (contains? time-fields n))
      :zoned true)))

(defn- field-get [kind t field]
  (when-not (field-supported? kind field)
    (throw (java.time.temporal.UnsupportedTemporalTypeException. (str "Unsupported field: " field))))
  ((nth (nth chrono-fields (.ordinal field)) 2) t))

(defn- temporal-query [t q] (if (fn? q) (q t) (.queryFrom q t)))

(defhost LocalDate "java.time.LocalDate" [y m d]
  {:ifaces [Comparable Temporal TemporalAccessor]}
  (toLocalDate [this] this)
  (get [this f] (field-get :date this f))
  (getLong [this f] (long (field-get :date this f)))
  (isSupported [_ f] (if (instance? ChronoField f) (field-supported? :date f) (contains? #{"Days" "Weeks" "Months" "Years" "Decades" "Centuries" "Millennia" "Eras"} (str f))))
  (query [this q] (temporal-query this q))
  (getYear [_] y)
  (getMonthValue [_] m)
  (getMonth [_] (Month/of m))
  (getDayOfMonth [_] d)
  (getDayOfYear [_] (inc (- (days-from-civil y m d) (days-from-civil y 1 1))))
  (getDayOfWeek [_] (DayOfWeek/of (dow-of-epoch-day (days-from-civil y m d))))
  (lengthOfMonth [_] (month-length y m))
  (lengthOfYear [_] (if (leap? y) 366 365))
  (isLeapYear [_] (leap? y))
  (toEpochDay [_] (days-from-civil y m d))
  (plusDays [this n] (date-plus this n ChronoUnit/DAYS))
  (plusWeeks [this n] (date-plus this n ChronoUnit/WEEKS))
  (plusMonths [this n] (plus-months this n))
  (plusYears [this n] (plus-months this (* 12 n)))
  (minusDays [this n] (date-plus this (- n) ChronoUnit/DAYS))
  (minusWeeks [this n] (date-plus this (- n) ChronoUnit/WEEKS))
  (minusMonths [this n] (plus-months this (- n)))
  (minusYears [this n] (plus-months this (* -12 n)))
  (plus [this n unit] (date-plus this n unit))
  (minus [this n unit] (date-plus this (- n) unit))
  (withDayOfMonth [_ n] (local-date* y m n))
  (withMonth [_ n] (local-date* y n (min d (month-length y n))))
  (withYear [_ n] (local-date* n m (min d (month-length n m))))
  (withDayOfYear [_ n] (date-of-epoch-day (+ (days-from-civil y 1 1) (dec n))))
  (with [this adj] (adjust adj this))
  (atStartOfDay [this] (ldt* this (local-time* 0 0 0 0)))
  (atStartOfDay [this zone] (zdt-of-local (ldt* this (local-time* 0 0 0 0)) zone))
  (atTime [this t] (ldt* this t))
  (atTime [this h mi] (ldt* this (local-time* h mi 0 0)))
  (atTime [this h mi s] (ldt* this (local-time* h mi s 0)))
  (atTime [this h mi s n] (ldt* this (local-time* h mi s n)))
  (isBefore [this o] (neg? (.compareTo this o)))
  (isAfter [this o] (pos? (.compareTo this o)))
  (isEqual [this o] (zero? (.compareTo this o)))
  (until [this end unit] (date-until this end unit))
  (datesUntil [this end] (map date-of-epoch-day (range (epoch-day this) (epoch-day end))))
  (format [this fmt] (format-temporal fmt this))
  (compareTo [_ o] (let [c (- y (fld o 0))] (if (zero? c) (let [c (- m (fld o 1))] (if (zero? c) (- d (fld o 2)) c)) c)))
  (equals [_ o] (and (instance? LocalDate o) (= [y m d] [(fld o 0) (fld o 1) (fld o 2)])))
  (hashCode [_] (hash [y m d]))
  (toString [_] (date-str y m d)))

;; ---------------------------------------------------------------- LocalTime

(defn- local-time* [h mi s n]
  (when-not (<= 0 h 23) (dt-ex (str "Invalid value for HourOfDay (valid values 0 - 23): " h)))
  (when-not (<= 0 mi 59) (dt-ex (str "Invalid value for MinuteOfHour (valid values 0 - 59): " mi)))
  (when-not (<= 0 s 59) (dt-ex (str "Invalid value for SecondOfMinute (valid values 0 - 59): " s)))
  (when-not (<= 0 n 999999999) (dt-ex (str "Invalid value for NanoOfSecond (valid values 0 - 999999999): " n)))
  (new* LocalTime h mi s n))

(defn- nano-of-day [t] (+ (* (+ (* 3600 (fld t 0)) (* 60 (fld t 1)) (fld t 2)) 1000000000) (fld t 3)))

(def ^:private nanos-per-day 86400000000000)

(defn- time-of-nano-of-day [n]
  (let [n (Math/floorMod (long n) (long nanos-per-day))
        s (quot n 1000000000)]
    (new* LocalTime (quot s 3600) (rem (quot s 60) 60) (rem s 60) (rem n 1000000000))))

(defn- time-plus-nanos [t n] (time-of-nano-of-day (+ (nano-of-day t) n)))

(defhost LocalTime "java.time.LocalTime" [h mi s n]
  {:ifaces [Comparable Temporal TemporalAccessor]}
  (toLocalTime [this] this)
  (get [this f] (field-get :time this f))
  (getLong [this f] (long (field-get :time this f)))
  (isSupported [_ f] (if (instance? ChronoField f) (field-supported? :time f) (contains? #{"Nanos" "Micros" "Millis" "Seconds" "Minutes" "Hours" "HalfDays"} (str f))))
  (query [this q] (temporal-query this q))
  (getHour [_] h)
  (getMinute [_] mi)
  (getSecond [_] s)
  (getNano [_] n)
  (toSecondOfDay [_] (+ (* 3600 h) (* 60 mi) s))
  (toNanoOfDay [this] (nano-of-day this))
  (plusHours [this k] (time-plus-nanos this (* k 3600000000000)))
  (plusMinutes [this k] (time-plus-nanos this (* k 60000000000)))
  (plusSeconds [this k] (time-plus-nanos this (* k 1000000000)))
  (plusNanos [this k] (time-plus-nanos this k))
  (minusHours [this k] (time-plus-nanos this (* k -3600000000000)))
  (minusMinutes [this k] (time-plus-nanos this (* k -60000000000)))
  (minusSeconds [this k] (time-plus-nanos this (* k -1000000000)))
  (minusNanos [this k] (time-plus-nanos this (- k)))
  (plus [this k unit] (time-plus-nanos this (* k (unit-nanos (.name unit)))))
  (plus [this d] (time-plus-nanos this (nanos-of d)))
  (minus [this k unit] (time-plus-nanos this (- (* k (unit-nanos (.name unit))))))
  (minus [this d] (time-plus-nanos this (- (nanos-of d))))
  (withHour [_ k] (local-time* k mi s n))
  (withMinute [_ k] (local-time* h k s n))
  (withSecond [_ k] (local-time* h mi k n))
  (withNano [_ k] (local-time* h mi s k))
  (truncatedTo [this unit] (time-of-nano-of-day (truncate-nanos (nano-of-day this) unit)))
  (atDate [this date] (ldt* date this))
  (isBefore [this o] (neg? (.compareTo this o)))
  (isAfter [this o] (pos? (.compareTo this o)))
  (until [this end unit] (quot (- (nano-of-day end) (nano-of-day this)) (unit-nanos (.name unit))))
  (format [this fmt] (format-temporal fmt this))
  (compareTo [this o] (compare (nano-of-day this) (nano-of-day o)))
  (equals [this o] (and (instance? LocalTime o) (= (nano-of-day this) (nano-of-day o))))
  (hashCode [this] (hash (nano-of-day this)))
  (toString [_] (time-str h mi s n)))

;; ---------------------------------------------------------------- LocalDateTime

(defn- ldt* [date time] (new* LocalDateTime date time))

(defn- ldt-epoch-nanos
  "Nanoseconds from 1970-01-01T00:00 to ldt, as if it were UTC."
  [ldt]
  (+ (* (epoch-day (fld ldt 0)) nanos-per-day) (nano-of-day (fld ldt 1))))

(defn- ldt-of-epoch-nanos [n]
  (ldt* (date-of-epoch-day (Math/floorDiv (long n) (long nanos-per-day))) (time-of-nano-of-day n)))

(defn- ldt-plus [ldt k unit]
  (if (unit-nanos (.name unit))
    (ldt-of-epoch-nanos (+ (ldt-epoch-nanos ldt) (* k (unit-nanos (.name unit)))))
    (ldt* (date-plus (fld ldt 0) k unit) (fld ldt 1))))

(defn- ldt-until [a b unit]
  (if (unit-nanos (.name unit))
    (quot (- (ldt-epoch-nanos b) (ldt-epoch-nanos a)) (unit-nanos (.name unit)))
    (let [end-date (fld b 0)
          end-date (cond (and (.isAfter end-date (fld a 0)) (.isBefore (fld b 1) (fld a 1))) (.minusDays end-date 1)
                         (and (.isBefore end-date (fld a 0)) (.isAfter (fld b 1) (fld a 1))) (.plusDays end-date 1)
                         :else end-date)]
      (date-until (fld a 0) end-date unit))))

(defhost LocalDateTime "java.time.LocalDateTime" [date time]
  {:ifaces [Comparable Temporal TemporalAccessor]}
  (get [this f] (field-get :date-time this f))
  (getLong [this f] (long (field-get :date-time this f)))
  (isSupported [_ f] (if (instance? ChronoField f) (field-supported? :date-time f) (not= "Forever" (str f))))
  (query [this q] (temporal-query this q))
  (toLocalDate [_] date)
  (toLocalTime [_] time)
  (getYear [_] (.getYear date))
  (getMonthValue [_] (.getMonthValue date))
  (getMonth [_] (.getMonth date))
  (getDayOfMonth [_] (.getDayOfMonth date))
  (getDayOfYear [_] (.getDayOfYear date))
  (getDayOfWeek [_] (.getDayOfWeek date))
  (getHour [_] (.getHour time))
  (getMinute [_] (.getMinute time))
  (getSecond [_] (.getSecond time))
  (getNano [_] (.getNano time))
  (plusDays [this k] (ldt-plus this k ChronoUnit/DAYS))
  (plusWeeks [this k] (ldt-plus this k ChronoUnit/WEEKS))
  (plusMonths [this k] (ldt-plus this k ChronoUnit/MONTHS))
  (plusYears [this k] (ldt-plus this k ChronoUnit/YEARS))
  (plusHours [this k] (ldt-plus this k ChronoUnit/HOURS))
  (plusMinutes [this k] (ldt-plus this k ChronoUnit/MINUTES))
  (plusSeconds [this k] (ldt-plus this k ChronoUnit/SECONDS))
  (plusNanos [this k] (ldt-plus this k ChronoUnit/NANOS))
  (minusDays [this k] (ldt-plus this (- k) ChronoUnit/DAYS))
  (minusWeeks [this k] (ldt-plus this (- k) ChronoUnit/WEEKS))
  (minusMonths [this k] (ldt-plus this (- k) ChronoUnit/MONTHS))
  (minusYears [this k] (ldt-plus this (- k) ChronoUnit/YEARS))
  (minusHours [this k] (ldt-plus this (- k) ChronoUnit/HOURS))
  (minusMinutes [this k] (ldt-plus this (- k) ChronoUnit/MINUTES))
  (minusSeconds [this k] (ldt-plus this (- k) ChronoUnit/SECONDS))
  (minusNanos [this k] (ldt-plus this (- k) ChronoUnit/NANOS))
  (plus [this k unit] (ldt-plus this k unit))
  (plus [this d] (ldt-of-epoch-nanos (+ (ldt-epoch-nanos this) (nanos-of d))))
  (minus [this k unit] (ldt-plus this (- k) unit))
  (minus [this d] (ldt-of-epoch-nanos (- (ldt-epoch-nanos this) (nanos-of d))))
  (withYear [_ k] (ldt* (.withYear date k) time))
  (withMonth [_ k] (ldt* (.withMonth date k) time))
  (withDayOfMonth [_ k] (ldt* (.withDayOfMonth date k) time))
  (withHour [_ k] (ldt* date (.withHour time k)))
  (withMinute [_ k] (ldt* date (.withMinute time k)))
  (withSecond [_ k] (ldt* date (.withSecond time k)))
  (withNano [_ k] (ldt* date (.withNano time k)))
  (with [_ adj] (if (instance? LocalTime adj) (ldt* date adj) (ldt* (adjust adj date) time)))
  (truncatedTo [_ unit] (ldt* date (.truncatedTo time unit)))
  (atZone [this zone] (zdt-of-local this zone))
  (atOffset [this zone] (odt* (zdt-of-local this zone)))
  (toEpochSecond [this off] (- (Math/floorDiv (long (ldt-epoch-nanos this)) 1000000000) (.getTotalSeconds off)))
  (toInstant [this off] (instant* (- (Math/floorDiv (long (ldt-epoch-nanos this)) 1000000000) (.getTotalSeconds off)) (.getNano time)))
  (isBefore [this o] (neg? (.compareTo this o)))
  (isAfter [this o] (pos? (.compareTo this o)))
  (isEqual [this o] (zero? (.compareTo this o)))
  (until [this end unit] (ldt-until this end unit))
  (format [this fmt] (format-temporal fmt this))
  (compareTo [this o] (let [c (.compareTo (fld this 0) (fld o 0))] (if (zero? c) (.compareTo (fld this 1) (fld o 1)) c)))
  (equals [this o] (and (instance? LocalDateTime o) (= (ldt-epoch-nanos this) (ldt-epoch-nanos o))))
  (hashCode [this] (hash (ldt-epoch-nanos this)))
  (toString [_] (str date "T" time)))

;; ---------------------------------------------------------------- ZonedDateTime

(defn- zdt* [ldt offset zone] (new* ZonedDateTime ldt offset zone))

(defn- zdt-of-instant [inst zone]
  (let [off (offset-at zone (.getEpochSecond inst))]
    (zdt* (ldt-of-epoch-nanos (+ (* (+ (.getEpochSecond inst) off) 1000000000) (.getNano inst))) off zone)))

(defn- zdt-of-local
  "ldt in zone. In an overlap the earlier offset wins; in a gap the time
  moves later by the gap, as java.time resolves them."
  [ldt zone]
  (if (instance? ZoneOffset zone)
    (zdt* ldt (.getTotalSeconds zone) zone)
    (let [local-sec (Math/floorDiv (long (ldt-epoch-nanos ldt)) 1000000000)
          before (offset-at zone (- local-sec 86400))
          after (offset-at zone (+ local-sec 86400))
          valid (filter #(= % (offset-at zone (- local-sec %))) (distinct [before after]))]
      (cond (= 1 (count valid)) (zdt* ldt (first valid) zone)
            (seq valid) (zdt* ldt (max before after) zone)
            :else (zdt-of-instant (instant* (- local-sec before) (.getNano (fld ldt 1))) zone)))))

(defn- zdt-instant-sec [z] (- (Math/floorDiv (long (ldt-epoch-nanos (fld z 0))) 1000000000) (fld z 1)))

(defn- zdt-epoch-nanos [z] (- (ldt-epoch-nanos (fld z 0)) (* (fld z 1) 1000000000)))

(defn- zdt-plus [z k unit]
  (if (and (unit-nanos (.name unit)) (not= "DAYS" (.name unit)) (not= "WEEKS" (.name unit)) (not= "HALF_DAYS" (.name unit)))
    (zdt-of-instant (instant* 0 (+ (zdt-epoch-nanos z) (* k (unit-nanos (.name unit))))) (fld z 2))
    (zdt-of-local (ldt-plus (fld z 0) k unit) (fld z 2))))

(defn- with-local [z f] (zdt-of-local (f (fld z 0)) (fld z 2)))

(defhost ZonedDateTime "java.time.ZonedDateTime" [ldt off zone]
  {:ifaces [Comparable Temporal TemporalAccessor]}
  (get [this f] (field-get :zoned this f))
  (getLong [this f] (long (field-get :zoned this f)))
  (isSupported [_ f] true)
  (query [this q] (temporal-query this q))
  (toLocalDateTime [_] ldt)
  (toLocalDate [_] (.toLocalDate ldt))
  (toLocalTime [_] (.toLocalTime ldt))
  (toInstant [this] (instant* (zdt-instant-sec this) (.getNano ldt)))
  (toEpochSecond [this] (zdt-instant-sec this))
  (toOffsetDateTime [this] (odt* this))
  (getZone [_] zone)
  (getOffset [_] (zone-offset* off))
  (getYear [_] (.getYear ldt))
  (getMonthValue [_] (.getMonthValue ldt))
  (getMonth [_] (.getMonth ldt))
  (getDayOfMonth [_] (.getDayOfMonth ldt))
  (getDayOfYear [_] (.getDayOfYear ldt))
  (getDayOfWeek [_] (.getDayOfWeek ldt))
  (getHour [_] (.getHour ldt))
  (getMinute [_] (.getMinute ldt))
  (getSecond [_] (.getSecond ldt))
  (getNano [_] (.getNano ldt))
  (plusDays [this k] (zdt-plus this k ChronoUnit/DAYS))
  (plusWeeks [this k] (zdt-plus this k ChronoUnit/WEEKS))
  (plusMonths [this k] (zdt-plus this k ChronoUnit/MONTHS))
  (plusYears [this k] (zdt-plus this k ChronoUnit/YEARS))
  (plusHours [this k] (zdt-plus this k ChronoUnit/HOURS))
  (plusMinutes [this k] (zdt-plus this k ChronoUnit/MINUTES))
  (plusSeconds [this k] (zdt-plus this k ChronoUnit/SECONDS))
  (plusNanos [this k] (zdt-plus this k ChronoUnit/NANOS))
  (minusDays [this k] (zdt-plus this (- k) ChronoUnit/DAYS))
  (minusWeeks [this k] (zdt-plus this (- k) ChronoUnit/WEEKS))
  (minusMonths [this k] (zdt-plus this (- k) ChronoUnit/MONTHS))
  (minusYears [this k] (zdt-plus this (- k) ChronoUnit/YEARS))
  (minusHours [this k] (zdt-plus this (- k) ChronoUnit/HOURS))
  (minusMinutes [this k] (zdt-plus this (- k) ChronoUnit/MINUTES))
  (minusSeconds [this k] (zdt-plus this (- k) ChronoUnit/SECONDS))
  (minusNanos [this k] (zdt-plus this (- k) ChronoUnit/NANOS))
  (plus [this k unit] (zdt-plus this k unit))
  (plus [this d] (zdt-of-instant (instant* 0 (+ (zdt-epoch-nanos this) (nanos-of d))) zone))
  (minus [this k unit] (zdt-plus this (- k) unit))
  (minus [this d] (zdt-of-instant (instant* 0 (- (zdt-epoch-nanos this) (nanos-of d))) zone))
  (withYear [this k] (with-local this #(.withYear % k)))
  (withMonth [this k] (with-local this #(.withMonth % k)))
  (withDayOfMonth [this k] (with-local this #(.withDayOfMonth % k)))
  (withHour [this k] (with-local this #(.withHour % k)))
  (withMinute [this k] (with-local this #(.withMinute % k)))
  (withSecond [this k] (with-local this #(.withSecond % k)))
  (withNano [this k] (with-local this #(.withNano % k)))
  (with [this adj] (with-local this #(.with % adj)))
  (truncatedTo [this unit] (with-local this #(.truncatedTo % unit)))
  (withZoneSameInstant [this z] (zdt-of-instant (.toInstant this) z))
  (withZoneSameLocal [_ z] (zdt-of-local ldt z))
  (withFixedOffsetZone [_] (zdt* ldt off (zone-offset* off)))
  (isBefore [this o] (neg? (compare (zdt-epoch-nanos this) (epoch-nanos o))))
  (isAfter [this o] (pos? (compare (zdt-epoch-nanos this) (epoch-nanos o))))
  (isEqual [this o] (= (zdt-epoch-nanos this) (epoch-nanos o)))
  (until [this end unit]
    (if (unit-nanos (.name unit))
      (quot (- (epoch-nanos end) (zdt-epoch-nanos this)) (unit-nanos (.name unit)))
      (ldt-until ldt (fld (.withZoneSameInstant end zone) 0) unit)))
  (format [this fmt] (format-temporal fmt this))
  (compareTo [this o] (let [c (compare (zdt-epoch-nanos this) (zdt-epoch-nanos o))]
                        (if (zero? c) (compare (str this) (str o)) c)))
  (equals [_ o] (and (instance? ZonedDateTime o) (= ldt (fld o 0)) (= off (fld o 1)) (= zone (fld o 2))))
  (hashCode [_] (hash [ldt off (str zone)]))
  (toString [_] (str ldt (offset-str off) (when-not (instance? ZoneOffset zone) (str "[" zone "]")))))

;; ---------------------------------------------------------------- OffsetDateTime

;; A ZonedDateTime whose zone is its offset, under its own class: reads go
;; to it, and what returns a date-time returns an OffsetDateTime again.
(declare OffsetDateTime)

(defn- odt* [z] (new* OffsetDateTime (if (instance? ZoneOffset (fld z 2)) z (zdt* (fld z 0) (fld z 1) (zone-offset* (fld z 1))))))

(defn- odt-wrap [x] (if (instance? ZonedDateTime x) (odt* x) x))

(defn- epoch-nanos
  "Nanoseconds since the epoch of an instant-like temporal."
  [t]
  (cond (instance? Instant t) (+ (* (fld t 0) 1000000000) (fld t 1))
        (instance? ZonedDateTime t) (zdt-epoch-nanos t)
        (instance? OffsetDateTime t) (zdt-epoch-nanos (fld t 0))
        (instance? LocalDateTime t) (ldt-epoch-nanos t)
        (instance? LocalTime t) (nano-of-day t)
        :else (dt-ex (str "Unable to obtain Instant from TemporalAccessor: " t))))

;; ---------------------------------------------------------------- parsing

(defn- parse-ex [s idx]
  (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed at index " idx))))

;; ISO text as steps, matched in order as Java's parser does, so a parse
;; error names the index where the failing field starts. [:g re] captures,
;; [:l re] is a literal, and [:opt steps] backs off when its steps fail.
(def ^:private date-steps [[:g "[+-]?\\d{4,9}"] [:l "-"] [:g "\\d{2}"] [:l "-"] [:g "\\d{2}"]])
(def ^:private time-steps [[:g "\\d{2}"] [:l ":"] [:g "\\d{2}"]
                           [:opt [[:l ":"] [:g "\\d{2}"] [:opt [[:l "[.,]"] [:g "\\d{0,9}"]]]]]])

(defn- frac-nanos [f] (if f (parse-long (subs (str f "000000000") 0 9)) 0))

(defn- step-groups [steps]
  (reduce + (map (fn [[k x]] (case k :g 1 :l 0 :opt (step-groups x))) steps)))

(defn- run-steps
  "[end-pos groups] for steps matched in s from pos, or [:fail pos]."
  [steps s pos]
  (loop [steps steps pos pos groups []]
    (if-let [[k x] (first steps)]
      (if (= k :opt)
        (let [r (run-steps x s pos)]
          (if (= :fail (first r))
            (recur (rest steps) pos (into groups (repeat (step-groups x) nil)))
            (recur (rest steps) (first r) (into groups (second r)))))
        (if-let [m (re-find (re-pattern (str "^(?:" x ")")) (subs s pos))]
          (recur (rest steps) (+ pos (count m)) (if (= k :g) (conj groups m) groups))
          [:fail pos]))
      [pos groups])))

(defn- iso-match [steps s]
  (let [[a b] (run-steps steps s 0)]
    (cond (= a :fail) (parse-ex s b)
          (< a (count s)) (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed, unparsed text found at index " a)))
          :else (into [s] b))))

(defn- parse-date [s]
  (let [[_ y m d] (iso-match date-steps s)]
    (try (local-date* (parse-long (clojure.string/replace y "+" "")) (parse-long m) (parse-long d))
         (catch java.time.DateTimeException e
           (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed: " (ex-message e))))))))

(defn- parse-time [s]
  (let [[_ h mi sec f] (iso-match time-steps s)]
    (local-time* (parse-long h) (parse-long mi) (if sec (parse-long sec) 0) (frac-nanos f))))

(defn- parse-ldt [s]
  (let [[_ y m d h mi sec f] (iso-match (concat date-steps [[:l "T"]] time-steps) s)]
    (ldt* (local-date* (parse-long (clojure.string/replace y "+" "")) (parse-long m) (parse-long d))
          (local-time* (parse-long h) (parse-long mi) (if sec (parse-long sec) 0) (frac-nanos f)))))

(def ^:private offset-steps [[:g "Z|z|[+-]\\d{2}(?::?\\d{2}(?::?\\d{2})?)?"]])

(defn- parse-zdt [s]
  (let [[_ y m d h mi sec f off zone] (iso-match (concat date-steps [[:l "T"]] time-steps offset-steps [[:opt [[:l "\\["] [:g "[^\\]]+"] [:l "\\]"]]]]) s)
        ldt (ldt* (local-date* (parse-long (clojure.string/replace y "+" "")) (parse-long m) (parse-long d))
                  (local-time* (parse-long h) (parse-long mi) (if sec (parse-long sec) 0) (frac-nanos f)))
        offs (parse-offset off)]
    (if zone
      (let [z (zone-of zone)
            local-sec (Math/floorDiv (long (ldt-epoch-nanos ldt)) 1000000000)]
        (if (= offs (offset-at z (- local-sec offs)))
          (zdt* ldt offs z)
          (zdt-of-instant (instant* (- local-sec offs) (.getNano (fld ldt 1))) z)))
      (zdt* ldt offs (zone-offset* offs)))))

(defn- parse-iso-instant [s]
  (let [[_ y m d h mi sec f off] (iso-match (concat date-steps [[:l "T"]] time-steps offset-steps) s)
        days (days-from-civil (parse-long (clojure.string/replace y "+" "")) (parse-long m) (parse-long d))]
    (instant* (- (+ (* days 86400) (* 3600 (parse-long h)) (* 60 (parse-long mi)) (if sec (parse-long sec) 0)) (parse-offset off))
              (frac-nanos f))))

;; ---------------------------------------------------------------- formatters

(defn- pattern-tokens
  "DateTimeFormatter pattern p as [:field letter count] and [:lit text]."
  [p]
  (loop [i 0 out []]
    (if (>= i (count p))
      out
      (let [c (nth p i)]
        (cond (= c \') (let [j (clojure.string/index-of p "'" (inc i))
                             j (or j (throw (IllegalArgumentException. (str "Pattern ends with an incomplete string literal: " p))))]
                         (recur (inc j) (conj out [:lit (if (= j (inc i)) "'" (subs p (inc i) j))])))
              (or (= c \[) (= c \])) (recur (inc i) out)
              (Character/isLetter c) (let [j (loop [j i] (if (and (< j (count p)) (= c (nth p j))) (recur (inc j)) j))]
                                       (when-not (contains? (set "GuyDMLdQqYwWEecFaBhKkHmsSAnNVvzOXxZ") c)
                                         (throw (IllegalArgumentException. (str "Unknown pattern letter: " c))))
                                       (recur j (conj out [:field c (- j i)])))
              :else (recur (inc i) (conj out [:lit (str c)])))))))

(defn- temporal-parts
  "The fields of t (with zone when t is an Instant) as a map."
  [t zone]
  (let [t (if (and zone (instance? Instant t)) (zdt-of-instant t zone) t)
        date (cond (instance? LocalDate t) t
                   (instance? LocalDateTime t) (fld t 0)
                   (instance? ZonedDateTime t) (fld (fld t 0) 0))
        time (cond (instance? LocalTime t) t
                   (instance? LocalDateTime t) (fld t 1)
                   (instance? ZonedDateTime t) (fld (fld t 0) 1))]
    (when (instance? Instant t) (throw (java.time.temporal.UnsupportedTemporalTypeException. "Unsupported field: YearOfEra")))
    (merge (when date {:y (fld date 0) :M (fld date 1) :d (fld date 2) :date date})
           (when time {:H (fld time 0) :m (fld time 1) :s (fld time 2) :n (fld time 3) :time time})
           (when (instance? ZonedDateTime t)
             {:off (fld t 1) :zone (fld t 2) :epoch (zdt-instant-sec t)}))))

(defn- need [parts k field]
  (or (get parts k) (throw (java.time.temporal.UnsupportedTemporalTypeException. (str "Unsupported field: " field)))))

(defn- offset-x [secs n zulu?]
  (if (and zulu? (zero? secs))
    "Z"
    (let [a (Math/abs (long secs)) h (quot a 3600) mi (rem (quot a 60) 60)
          sign (if (neg? secs) "-" "+")]
      (case (int n)
        1 (str sign (pad h 2) (when (pos? mi) (pad mi 2)))
        2 (str sign (pad h 2) (pad mi 2))
        (str sign (pad h 2) ":" (pad mi 2))))))

(defn- format-field [parts c n]
  (case c
    (\y \u) (let [y (need parts :y "YearOfEra")] (if (= n 2) (pad (mod y 100) 2) (pad y n)))
    (\M \L) (let [m (need parts :M "MonthOfYear")]
              (case (int n) 1 (str m) 2 (pad m 2) 3 (subs (nth month-names (dec m)) 0 3) 4 (nth month-names (dec m)) (subs (nth month-names (dec m)) 0 1)))
    \d (pad (need parts :d "DayOfMonth") n)
    \D (pad (.getDayOfYear (need parts :date "DayOfYear")) n)
    (\E \e \c) (let [dow (dec (.getValue (.getDayOfWeek (need parts :date "DayOfWeek"))))
                      full (nth day-names dow)]
                  (if (and (not= c \E) (<= n 2))
                    (pad (inc (mod (inc dow) 7)) n)
                    (case (int n) (1 2 3) (subs full 0 3) 4 full (subs full 0 1))))
    \a (if (< (need parts :H "AmPmOfDay") 12) "AM" "PM")
    \H (pad (need parts :H "HourOfDay") n)
    \k (pad (let [h (need parts :H "ClockHourOfDay")] (if (zero? h) 24 h)) n)
    \K (pad (mod (need parts :H "HourOfAmPm") 12) n)
    \h (pad (let [h (mod (need parts :H "ClockHourOfAmPm") 12)] (if (zero? h) 12 h)) n)
    \m (pad (need parts :m "MinuteOfHour") n)
    \s (pad (need parts :s "SecondOfMinute") n)
    \S (subs (pad (need parts :n "NanoOfSecond") 9) 0 (min n 9))
    \n (pad (need parts :n "NanoOfSecond") n)
    \N (pad (nano-of-day (need parts :time "NanoOfDay")) n)
    \A (pad (quot (nano-of-day (need parts :time "MilliOfDay")) 1000000) n)
    \V (str (need parts :zone "ZoneId"))
    \z (let [z (need parts :zone "ZoneId")]
          (if (instance? ZoneOffset z)
            (if (zero? (:off parts)) "Z" (offset-x (:off parts) 3 false))
            (or (second (region-offset (.getId z) (:epoch parts))) (.getId z))))
    \Z (let [o (need parts :off "OffsetSeconds")]
          (case (int n) 4 (if (zero? o) "GMT" (str "GMT" (offset-x o 3 false))) 5 (offset-x o 3 true) (offset-x o 2 false)))
    \X (offset-x (need parts :off "OffsetSeconds") n true)
    \x (offset-x (need parts :off "OffsetSeconds") n false)
    \O (let [o (need parts :off "OffsetSeconds") a (Math/abs (long o))]
          (if (zero? o) "GMT" (str "GMT" (if (neg? o) "-" "+") (if (= n 4) (pad (quot a 3600) 2) (quot a 3600))
                                     (when (or (= n 4) (pos? (rem (quot a 60) 60))) (str ":" (pad (rem (quot a 60) 60) 2))))))
    \G "AD"
    (throw (IllegalArgumentException. (str "Unsupported pattern letter: " c)))))

(defn- iso-time [h mi s n]
  (str (pad h 2) ":" (pad mi 2) ":" (pad s 2)
       (when (pos? n) (str "." (clojure.string/replace (pad n 9) #"0+$" "")))))

(defn- iso-format [kind parts t]
  (let [date #(date-str (need parts :y "Year") (:M parts) (:d parts))
        time #(iso-time (need parts :H "HourOfDay") (:m parts) (:s parts) (:n parts))
        off #(offset-str (need parts :off "OffsetSeconds"))
        zone #(let [z (:zone parts)] (when (and z (not (instance? ZoneOffset z))) (str "[" z "]")))]
    (case kind
      :iso-local-date (date)
      :iso-local-time (time)
      :iso-local-date-time (str (date) "T" (time))
      :iso-date (str (date) (when (:off parts) (off)))
      :iso-time (str (time) (when (:off parts) (off)))
      :iso-offset-date-time (str (date) "T" (time) (off))
      :iso-zoned-date-time (str (date) "T" (time) (off) (zone))
      :iso-date-time (str (date) "T" (time) (when (:off parts) (str (off) (zone))))
      :basic-iso-date (str (pad (:y parts) 4) (pad (:M parts) 2) (pad (:d parts) 2)
                           (when (:off parts) (if (zero? (:off parts)) "Z" (offset-x (:off parts) 2 false))))
      :iso-instant (cond (instance? Instant t) (str t)
                         (instance? ZonedDateTime t) (str (.toInstant t))
                         :else (throw (java.time.temporal.UnsupportedTemporalTypeException. "Unsupported field: InstantSeconds")))
      :rfc-1123 (str (subs (nth day-names (dec (.getValue (.getDayOfWeek (:date parts))))) 0 3) ", "
                     (:d parts) " " (subs (nth month-names (dec (:M parts))) 0 3) " " (:y parts) " "
                     (pad (:H parts) 2) ":" (pad (:m parts) 2) ":" (pad (:s parts) 2) " "
                     (if (zero? (:off parts)) "GMT" (offset-x (:off parts) 2 false))))))

(def ^:private iso-names
  {:iso-local-date "ParseCaseSensitive(false)(Value(Year,4,10,EXCEEDS_PAD)'-'Value(MonthOfYear,2)'-'Value(DayOfMonth,2))"
   :iso-instant "ParseCaseSensitive(false)InstantSeconds"})

(defhost DateTimeFormatter "java.time.format.DateTimeFormatter" [kind tokens zone pattern]
  {}
  (format [_ t]
    (let [parts (temporal-parts t zone)]
      (if kind
        (iso-format kind parts t)
        (apply str (map (fn [[k a b]] (if (= k :lit) a (format-field parts a b))) tokens)))))
  (withZone [_ z] (new* DateTimeFormatter kind tokens z pattern))
  (withLocale [this _l] this)
  (withResolverStyle [this _s] this)
  (getZone [_] zone)
  (toFormat [this] this)
  (toString [_] (or pattern (iso-names kind) (str kind))))

(defn- formatter-of [p] (new* DateTimeFormatter nil (pattern-tokens p) nil p))

(defn- iso-formatter [kind] (new* DateTimeFormatter kind nil nil nil))

(defn- field-re [c n]
  (case c
    (\M \L) (case (int n) (1 2) (if (= n 1) "(\\d{1,2})" "(\\d{2})")
                3 (str "(" (clojure.string/join "|" (map #(subs % 0 3) month-names)) ")")
                (str "(" (clojure.string/join "|" month-names) ")"))
    (\E \e \c) (str "(" (clojure.string/join "|" (concat day-names (map #(subs % 0 3) day-names))) ")")
    \a "(AM|PM|am|pm)"
    (\y \u) (if (= n 2) "(\\d{2})" (if (<= n 4) "([+-]?\\d{4,9})" (str "(\\d{" n ",9})")))
    \S (str "(\\d{" n "})")
    (\V \z) "([A-Za-z_/+-]+)"
    (\X \x \Z) "(Z|[+-]\\d{2}(?::?\\d{2})?)"
    (if (= n 1) "(\\d{1,2})" (str "(\\d{" n "})"))))

(defn- parse-with
  "The fields s gives under formatter f, as a map, or a parse error."
  [f s]
  (when (fld f 0) (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed at index 0"))))
  (let [tokens (fld f 1)
        fields (filter #(= :field (first %)) tokens)
        re (re-pattern (apply str (map (fn [[k a b]] (if (= k :lit) (java.util.regex.Pattern/quote a) (field-re a b))) tokens)))
        m (or (re-matches re s) (parse-ex s 0))
        vals (if (string? m) [] (rest m))]
    (reduce (fn [acc [[_ c n] v]]
              (let [idx (fn [names x] (inc (first (keep-indexed #(when (or (= %2 x) (= (subs %2 0 3) x)) %1) names))))]
                (case c
                  (\y \u) (assoc acc :y (let [y (parse-long (clojure.string/replace v "+" ""))] (if (= n 2) (+ 2000 y) y)))
                  (\M \L) (assoc acc :M (if (>= n 3) (idx month-names v) (parse-long v)))
                  \d (assoc acc :d (parse-long v))
                  \H (assoc acc :H (parse-long v))
                  \h (assoc acc :h (parse-long v))
                  \a (assoc acc :pm (= "PM" (clojure.string/upper-case v)))
                  \m (assoc acc :m (parse-long v))
                  \s (assoc acc :s (parse-long v))
                  \S (assoc acc :n (frac-nanos v))
                  (\V \z) (assoc acc :zone (zone-of v))
                  (\X \x \Z) (assoc acc :off (parse-offset v))
                  acc)))
            {} (map vector fields vals))))

(defn- parsed-time [p]
  (let [h (or (:H p) (when (:h p) (+ (mod (:h p) 12) (if (:pm p) 12 0))) 0)]
    (local-time* h (or (:m p) 0) (or (:s p) 0) (or (:n p) 0))))

(defn- parsed-date [p s]
  (if (and (:y p) (:M p) (:d p))
    (local-date* (:y p) (:M p) (:d p))
    (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed: Unable to obtain LocalDate from TemporalAccessor")))))

(defn- parse-by [s f kind]
  (if-let [k (fld f 0)]
    (case kind
      :date (parse-date (if (= k :basic-iso-date) (str (subs s 0 4) "-" (subs s 4 6) "-" (subs s 6 8)) s))
      :time (parse-time s)
      :ldt (parse-ldt s)
      :zdt (parse-zdt s)
      :instant (parse-iso-instant s))
    (let [p (parse-with f s)]
      (case kind
        :date (parsed-date p s)
        :time (parsed-time p)
        :ldt (ldt* (parsed-date p s) (parsed-time p))
        :zdt (zdt-of-local (ldt* (parsed-date p s) (parsed-time p)) (or (:zone p) (some-> (:off p) zone-offset*) (fld f 2)
                                                                        (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed: Unable to obtain ZonedDateTime from TemporalAccessor")))))))))

(snabb.impl/host-statics!*
 DateTimeFormatter
 {"ofPattern" (fn ([p] (formatter-of p)) ([p _locale] (formatter-of p)))
  "ISO_LOCAL_DATE" (iso-formatter :iso-local-date)
  "ISO_LOCAL_TIME" (iso-formatter :iso-local-time)
  "ISO_LOCAL_DATE_TIME" (iso-formatter :iso-local-date-time)
  "ISO_DATE" (iso-formatter :iso-date)
  "ISO_TIME" (iso-formatter :iso-time)
  "ISO_DATE_TIME" (iso-formatter :iso-date-time)
  "ISO_OFFSET_DATE_TIME" (iso-formatter :iso-offset-date-time)
  "ISO_ZONED_DATE_TIME" (iso-formatter :iso-zoned-date-time)
  "ISO_INSTANT" (iso-formatter :iso-instant)
  "BASIC_ISO_DATE" (iso-formatter :basic-iso-date)
  "RFC_1123_DATE_TIME" (iso-formatter :rfc-1123)})

(defn- format-temporal [f t] (.format f t))

;; ---------------------------------------------------------------- adjusters

(defhost TemporalAdjuster "java.time.temporal.TemporalAdjuster" [f]
  {}
  (adjustInto [_ t] (.with t (new* TemporalAdjuster f))))

(defn- adjust [adj date]
  (cond (instance? TemporalAdjuster adj) ((fld adj 0) date)
        (instance? LocalDate adj) adj
        (instance? DayOfWeek adj) (date-plus date (- (.getValue adj) (.getValue (.getDayOfWeek date))) ChronoUnit/DAYS)
        (snabb.impl/method* adj :adjustInto) (.adjustInto adj date)
        :else (dt-ex (str "Unsupported adjuster: " adj))))

(defn- dow-shift [date dow pred]
  (let [cur (.getValue (.getDayOfWeek date)) want (.getValue dow)]
    (date-plus date (pred (- want cur)) ChronoUnit/DAYS)))

(defn- adjuster [f] (new* TemporalAdjuster f))

(defhost TemporalAdjusters "java.time.temporal.TemporalAdjusters" []
  {:statics {"next" (fn [dow] (adjuster #(dow-shift % dow (fn [d] (if (pos? d) d (+ d 7))))))
             "nextOrSame" (fn [dow] (adjuster #(dow-shift % dow (fn [d] (if (neg? d) (+ d 7) d)))))
             "previous" (fn [dow] (adjuster #(dow-shift % dow (fn [d] (if (neg? d) d (- d 7))))))
             "previousOrSame" (fn [dow] (adjuster #(dow-shift % dow (fn [d] (if (pos? d) (- d 7) d)))))
             "firstDayOfMonth" (fn [] (adjuster #(.withDayOfMonth % 1)))
             "lastDayOfMonth" (fn [] (adjuster #(.withDayOfMonth % (.lengthOfMonth %))))
             "firstDayOfNextMonth" (fn [] (adjuster #(.plusMonths (.withDayOfMonth % 1) 1)))
             "firstDayOfYear" (fn [] (adjuster #(local-date* (.getYear %) 1 1)))
             "lastDayOfYear" (fn [] (adjuster #(local-date* (.getYear %) 12 31)))
             "firstDayOfNextYear" (fn [] (adjuster #(local-date* (inc (.getYear %)) 1 1)))
             "firstInMonth" (fn [dow] (adjuster #(dow-shift (.withDayOfMonth % 1) dow (fn [d] (if (neg? d) (+ d 7) d)))))
             "lastInMonth" (fn [dow] (adjuster #(dow-shift (.withDayOfMonth % (.lengthOfMonth %)) dow (fn [d] (if (pos? d) (- d 7) d)))))
             "dayOfWeekInMonth" (fn [n dow] (adjuster #(let [first-in (dow-shift (.withDayOfMonth % 1) dow (fn [d] (if (neg? d) (+ d 7) d)))]
                                                           (date-plus first-in (* 7 (dec n)) ChronoUnit/DAYS))))
             "ofDateAdjuster" (fn [f] (adjuster #(call-op f %)))}})

(defn- call-op [f x] (if (fn? f) (f x) (.apply f x)))

;; ---------------------------------------------------------------- statics

(defn- now-zdt ([] (now-zdt (system-zone))) ([zone] (zdt-of-instant (Instant/now) (if (instance? ZoneId zone) zone (if (instance? ZoneOffset zone) zone (system-zone))))))

(snabb.impl/host-statics!*
 LocalDate
 {"now" (fn ([] (.toLocalDate (now-zdt))) ([z] (.toLocalDate (now-zdt z))))
  "of" (fn [y m d] (local-date* y m d))
  "ofEpochDay" date-of-epoch-day
  "ofYearDay" (fn [y n] (date-of-epoch-day (+ (days-from-civil y 1 1) (dec n))))
  "ofInstant" (fn [i z] (.toLocalDate (zdt-of-instant i z)))
  "parse" (fn ([s] (parse-date (str s))) ([s f] (parse-by (str s) f :date)))
  "from" (fn [t] (if (instance? LocalDate t) t (.toLocalDate t)))
  "EPOCH" (new* LocalDate 1970 1 1)
  "MIN" (new* LocalDate -999999999 1 1)
  "MAX" (new* LocalDate 999999999 12 31)})

(snabb.impl/host-statics!*
 LocalTime
 {"now" (fn ([] (.toLocalTime (now-zdt))) ([z] (.toLocalTime (now-zdt z))))
  "of" (fn ([h m] (local-time* h m 0 0)) ([h m s] (local-time* h m s 0)) ([h m s n] (local-time* h m s n)))
  "ofSecondOfDay" (fn [s] (time-of-nano-of-day (* s 1000000000)))
  "ofNanoOfDay" time-of-nano-of-day
  "parse" (fn ([s] (parse-time (str s))) ([s f] (parse-by (str s) f :time)))
  "from" (fn [t] (if (instance? LocalTime t) t (.toLocalTime t)))
  "MIDNIGHT" (new* LocalTime 0 0 0 0)
  "MIN" (new* LocalTime 0 0 0 0)
  "NOON" (new* LocalTime 12 0 0 0)
  "MAX" (new* LocalTime 23 59 59 999999999)})

(snabb.impl/host-statics!*
 LocalDateTime
 {"now" (fn ([] (.toLocalDateTime (now-zdt))) ([z] (.toLocalDateTime (now-zdt z))))
  "of" (fn ([d t] (ldt* d t))
           ([y mo d h mi] (ldt* (local-date* y mo d) (local-time* h mi 0 0)))
           ([y mo d h mi s] (ldt* (local-date* y mo d) (local-time* h mi s 0)))
           ([y mo d h mi s n] (ldt* (local-date* y mo d) (local-time* h mi s n))))
  "ofInstant" (fn [i z] (.toLocalDateTime (zdt-of-instant i z)))
  "ofEpochSecond" (fn [s n off] (ldt-of-epoch-nanos (+ (* (+ s (.getTotalSeconds off)) 1000000000) n)))
  "parse" (fn ([s] (parse-ldt (str s))) ([s f] (parse-by (str s) f :ldt)))
  "from" (fn [t] (if (instance? LocalDateTime t) t (.toLocalDateTime t)))
  "MIN" (ldt* (new* LocalDate -999999999 1 1) (new* LocalTime 0 0 0 0))
  "MAX" (ldt* (new* LocalDate 999999999 12 31) (new* LocalTime 23 59 59 999999999))})

(snabb.impl/host-statics!*
 ZonedDateTime
 {"now" (fn ([] (now-zdt)) ([z] (now-zdt z)))
  "of" (fn ([ldt z] (zdt-of-local ldt z))
           ([d t z] (zdt-of-local (ldt* d t) z))
           ([y mo d h mi s n z] (zdt-of-local (ldt* (local-date* y mo d) (local-time* h mi s n)) z)))
  "ofInstant" (fn ([i z] (zdt-of-instant i z))
                  ([ldt off z] (zdt-of-instant (.toInstant ldt off) z)))
  "ofLocal" (fn [ldt z _pref] (zdt-of-local ldt z))
  "parse" (fn ([s] (parse-zdt (str s))) ([s f] (parse-by (str s) f :zdt)))
  "from" (fn [t] t)})

;; ---------------------------------------------------------------- OffsetDateTime, after the statics it parses with

(defmacro ^:private odt-methods
  "Methods that hand the call to the ZonedDateTime, wrapping what it returns."
  [& specs]
  `(snabb.impl/host-methods!* OffsetDateTime
                               ~(into {} (for [[m & arities] specs]
                                           [(keyword (name m))
                                            `(fn ~@(for [n arities]
                                                     (let [as (repeatedly n gensym)]
                                                       `([this# ~@as] (odt-wrap (. (snabb.impl/field* this# 0) ~m ~@as))))))]))))

(defhost OffsetDateTime "java.time.OffsetDateTime" [z]
  {:ifaces [Comparable Temporal TemporalAccessor]
   :statics {"parse" (fn
                       ([s] (if-let [i (clojure.string/index-of (str s) "[")]
                              (throw (java.time.format.DateTimeParseException. (str "Text '" s "' could not be parsed, unparsed text found at index " i)))
                              (odt* (ZonedDateTime/parse s))))
                       ([s fmt] (odt* (ZonedDateTime/parse s fmt))))
             "now" (fn ([] (odt* (ZonedDateTime/now))) ([zone] (odt* (ZonedDateTime/now zone))))
             "of" (fn ([ldt off] (odt* (zdt-of-local ldt off)))
                    ([d t off] (odt* (zdt-of-local (LocalDateTime/of d t) off)))
                    ([y mo d h mi s n off] (odt* (zdt-of-local (LocalDateTime/of y mo d h mi s n) off))))
             "ofInstant" (fn [inst zone] (odt* (zdt-of-instant inst zone)))}}
  (toZonedDateTime [_] z)
  (atZoneSameInstant [_ zone] (.withZoneSameInstant z zone))
  (atZoneSimilarLocal [_ zone] (.withZoneSameLocal z zone))
  (withOffsetSameInstant [_ off] (odt* (.withZoneSameInstant z off)))
  (withOffsetSameLocal [_ off] (odt* (.withZoneSameLocal z off)))
  (compareTo [_ o] (.compareTo z (fld o 0)))
  (equals [_ o] (and (instance? OffsetDateTime o) (.equals z (fld o 0))))
  (hashCode [_] (.hashCode z))
  (toString [_] (str z)))

(odt-methods (get 1) (getLong 1) (isSupported 1) (query 1) (toLocalDateTime 0) (toLocalDate 0) (toLocalTime 0)
             (toInstant 0) (toEpochSecond 0) (getOffset 0) (getYear 0) (getMonthValue 0) (getMonth 0)
             (getDayOfMonth 0) (getDayOfYear 0) (getDayOfWeek 0) (getHour 0) (getMinute 0) (getSecond 0) (getNano 0)
             (plusDays 1) (plusWeeks 1) (plusMonths 1) (plusYears 1) (plusHours 1) (plusMinutes 1) (plusSeconds 1) (plusNanos 1)
             (minusDays 1) (minusWeeks 1) (minusMonths 1) (minusYears 1) (minusHours 1) (minusMinutes 1) (minusSeconds 1) (minusNanos 1)
             (plus 1 2) (minus 1 2) (withYear 1) (withMonth 1) (withDayOfMonth 1) (withHour 1) (withMinute 1) (withSecond 1) (withNano 1)
             (with 1) (truncatedTo 1) (isBefore 1) (isAfter 1) (isEqual 1) (until 2) (format 1))
