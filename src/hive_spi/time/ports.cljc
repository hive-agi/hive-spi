(ns hive-spi.time.ports
  "The wall-clock port.

   Declared with no host dependency, so a namespace that stamps an entry stays
   loadable on every runtime and the calendar arrives through an installed
   IClock.

   Contract: `clock-millis` is milliseconds since the Unix epoch;
   `clock-stamp` is the local wall clock as `yyyyMMddHHmmss`, exactly 14
   digits; `clock-iso` is an ISO-8601 rendering of the current instant, which
   carries a zone or offset when the host provides one and is otherwise local.

   Empty-policy: with no clock installed the port resolves the first host
   default it can load — `hive-spi.time.clock-jvm`, else
   `hive-spi.time.clock-portable` — and yields nil when neither is available.

   Reload-safety: `defprotocol` is not idempotent, so the declaration is
   guarded — re-evaluating this namespace will not orphan existing
   implementations."
  (:require [hive-spi.slot :as slot]
            [malli.core :as m]
            #?@(:clj [[hive-spi.log.ports :as log]
                      [hive-spi.resolve :as resolve]])
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defonce ^:private -iclock-defined? (atom false))

(when #?(:cljr true :default (compare-and-set! -iclock-defined? false true))
  (defprotocol IClock
    "The host's view of the current time."

    (clock-millis [this]
      "Milliseconds since the Unix epoch.")

    (clock-stamp [this]
      "The local wall clock as a 14-digit `yyyyMMddHHmmss` string.")

    (clock-iso [this]
      "The current instant as an ISO-8601 string.")))

;; The whole host-default ladder is JVM-family only. `requiring-resolve` is the
;; primitive that walks it, and ClojureScript resolves its namespaces at compile
;; time and has no runtime require — so neither the candidate list nor the walk
;; exists there, and the empty-policy yields nil.
#?(:clj
   (def ^:private host-default-candidates
     ['hive-spi.time.clock-jvm/default-clock
      'hive-spi.time.clock-portable/default-clock]))

(defonce ^:private host-default
  ;; An absent adapter is skipped quietly; a broken one (present but failing
  ;; to load or construct) is reported through the log port, so a defect
  ;; never masquerades as 'not on this runtime'.
  (delay
    #?(:clj (let [{:keys [value failures]} (resolve/first-available
                                            host-default-candidates)]
              (doseq [f failures]
                (log/warn "hive-spi.time.ports:" (resolve/describe-failure f)))
              value)
       :cljs nil)))

(defonce ^:private clock-slot
  (slot/single-slot {:validate #(satisfies? IClock %)
                     :on-empty #(deref host-default)}))

(defn set-clock!
  "Install CLOCK as the active clock. Returns CLOCK."
  [clock]
  (slot/install! clock-slot clock))

(defn get-clock
  "The active clock: the installed one, else the host default, else nil."
  []
  (slot/current clock-slot))

(defn clear-clock!
  "Remove the installed clock, so consumers fall back to the host default.
   Returns nil."
  []
  (slot/clear! clock-slot))

(defn clock-set?
  "True iff a clock is explicitly installed. The host default does not count."
  []
  (slot/present? clock-slot))

(defn- active
  []
  (or (get-clock)
      (throw (ex-info "No IClock installed" {:error :clock/no-clock}))))

(defn now-millis
  "Milliseconds since the Unix epoch, through the active clock."
  []
  (clock-millis (active)))

(defn entry-stamp
  "The local wall clock as `yyyyMMddHHmmss`, through the active clock."
  []
  (clock-stamp (active)))

(defn iso-timestamp
  "The current instant as an ISO-8601 string, through the active clock."
  []
  (clock-iso (active)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Stamp
  "The 14-digit `yyyyMMddHHmmss` wall-clock stamp."
  [:re #"^\d{14}$"])

(def IsoTimestamp
  "An ISO-8601 instant: date, `T`, time to the second, then any fraction,
   zone or offset the host provides."
  [:re #"^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}.*$"])

(defn- -pad [width n]
  (let [s (str n)] (str (apply str (repeat (- width (count s)) \0)) s)))

(defn- -utc-renderings
  "The UTC `yyyyMMddHHmmss` stamp and ISO-8601 rendering of non-negative
   epoch MILLIS, by integer arithmetic only (civil-from-days), so the
   generated clock is portable and its three readings agree."
  [millis]
  (let [days (quot millis 86400000)
        ms   (rem millis 86400000)
        z    (+ days 719468)
        era  (quot z 146097)
        doe  (- z (* era 146097))
        yoe  (quot (- doe (quot doe 1460) (- (quot doe 36524)) (quot doe 146096)) 365)
        doy  (- doe (+ (* 365 yoe) (quot yoe 4) (- (quot yoe 100))))
        mp   (quot (+ (* 5 doy) 2) 153)
        day  (inc (- doy (quot (+ (* 153 mp) 2) 5)))
        mon  (if (< mp 10) (+ mp 3) (- mp 9))
        year (+ yoe (* era 400) (if (<= mon 2) 1 0))
        hh   (quot ms 3600000)
        mm   (quot (rem ms 3600000) 60000)
        ss   (quot (rem ms 60000) 1000)
        sss  (rem ms 1000)]
    [(str (-pad 4 year) (-pad 2 mon) (-pad 2 day) (-pad 2 hh) (-pad 2 mm) (-pad 2 ss))
     (str (-pad 4 year) "-" (-pad 2 mon) "-" (-pad 2 day) "T"
          (-pad 2 hh) ":" (-pad 2 mm) ":" (-pad 2 ss) "." (-pad 3 sss) "Z")]))

(def Clock
  "An IClock implementation. Generates a frozen UTC clock at a generated
   instant, its stamp and ISO rendering derived from its millis."
  [:fn {:error/message "must satisfy IClock"
        :gen/schema    [:int {:min 0 :max 4102444800000}]
        :gen/fmap      (fn [millis]
                         (let [[stamp iso] (-utc-renderings millis)]
                           (reify IClock
                             (clock-millis [_] millis)
                             (clock-stamp [_] stamp)
                             (clock-iso [_] iso))))}
   #(satisfies? IClock %)])

(m/=> set-clock! [:=> [:cat Clock] Clock])
(tc/ann-op set-clock!)
(m/=> get-clock [:=> [:cat] [:maybe Clock]])
(tc/ann-op get-clock)
(m/=> clear-clock! [:=> [:cat] :nil])
(tc/ann-op clear-clock!)
(m/=> clock-set? [:=> [:cat] :boolean])
(tc/ann-op clock-set?)
(m/=> now-millis [:=> [:cat] :int])
(tc/ann-op now-millis)
(m/=> entry-stamp [:=> [:cat] Stamp])
(tc/ann-op entry-stamp)
(m/=> iso-timestamp [:=> [:cat] IsoTimestamp])
(tc/ann-op iso-timestamp)
