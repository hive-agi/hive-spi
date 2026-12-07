(ns hive-spi.json-probe
  "Probe (dev only): prints what clojure.data.json 2.5.2 writes for the rows
   of the PR 63 review, so the golden literals in hive-spi.json-test are
   taken from data.json, not from memory. Run:
   clojure -M:dev -m hive-spi.json-probe"
  (:require [clojure.data.json :as dj]))

(defrecord Rec [a b])

(def rows
  [[:date-millis (java.util.Date. 1234)]
   [:timestamp (java.sql.Timestamp. 1234)]
   [:timestamp-nanos (doto (java.sql.Timestamp. 1234) (.setNanos 234567891))]
   [:sql-date (java.sql.Date. 0)]
   [:date-key {(java.util.Date. 0) 1}]
   [:float-0.1 (float 0.1)]
   [:float-big (float 3.4e38)]
   [:float-1 (float 1)]
   [:float-nan Float/NaN]
   [:float-inf Float/POSITIVE_INFINITY]
   [:array-list (java.util.ArrayList. [1 :a/b "c/d"])]
   [:linked-list (java.util.LinkedList. [1 2])]
   [:hash-map (java.util.HashMap. {"k/x" :v/w})]
   [:object-array (object-array [1 "a"])]
   [:int-array (int-array [1 2])]
   [:long-array (long-array [1 2])]
   [:double-array (double-array [1.5])]
   [:float-array (float-array [(float 0.1)])]
   [:boolean-array (boolean-array [true])]
   [:byte-array (byte-array [1 2 3])]
   [:char-array (char-array "ab")]
   [:record-extra (assoc (->Rec 1 2) :c 3)]
   [:record (->Rec 1 2)]
   [:string-builder (StringBuilder. "a/b")]
   [:atomic-int (java.util.concurrent.atomic.AtomicInteger. 5)]
   [:atomic-long (java.util.concurrent.atomic.AtomicLong. 6)]
   [:char-key {\a 1}]
   [:double-key {1.5 1}]
   [:uuid-key {(java.util.UUID/fromString "8a1c3f0e-1111-2222-3333-944455556666") 1}]
   [:instant-nanos (java.time.Instant/parse "2026-12-07T12:00:00.123456789Z")]
   [:nil-key {nil 1}]
   [:ex-info (ex-info "boom" {:a 1})]
   [:throwable (Throwable. "x")]
   [:atom (atom 1)]
   [:delay (delay 1)]
   [:var #'clojure.core/str]
   [:class String]
   [:local-date (java.time.LocalDate/of 2026 12 7)]
   [:local-date-time (java.time.LocalDateTime/of 2026 12 7 12 0)]
   [:zoned-date-time (java.time.ZonedDateTime/of 2026 12 7 12 0 0 0 java.time.ZoneOffset/UTC)]
   [:offset-date-time (java.time.OffsetDateTime/of 2026 12 7 12 0 0 0 java.time.ZoneOffset/UTC)]
   [:duration (java.time.Duration/ofSeconds 90)]
   [:uri (java.net.URI. "http://x/y")]
   [:url (java.net.URL. "http://x/y")]
   [:file (java.io.File. "/tmp/x")]
   [:optional (java.util.Optional/of 1)]
   [:object (Object.)]
   [:atomic-boolean (java.util.concurrent.atomic.AtomicBoolean. true)]
   [:locale java.util.Locale/ROOT]
   [:fn (fn [] 1)]
   [:character \a]
   [:sql-time (java.sql.Time. 0)]
   ;; DRY-JSON-2-NITS (review 20261207144507-3c62b1db): empty Java arrays
   [:empty-object-array (object-array 0)]
   [:empty-int-array (int-array 0)]
   [:empty-array-in-vector [(int-array 0)]]
   [:empty-array-in-map {:a (long-array 0)}]
   [:empty-array-in-array (object-array [(object-array 0) 1])]
   [:empty-array-list (java.util.ArrayList.)]])

(defn nest
  "N vectors nested around 1."
  [n]
  (reduce (fn [x _] [x]) 1 (range n)))

(defn brackets
  "The text the depth rows of hive-spi.json-test expect for (nest N)."
  [n]
  (str (apply str (repeat n "[")) "1" (apply str (repeat n "]"))))

(defn depth-rows
  "For each depth N: does data.json 2.5.2 write (nest N) as (brackets N)?
   Run in a thread with a 512 MB stack, so data.json does not overflow."
  [ns]
  (let [p (promise)
        f (fn [] (deliver p (vec (for [n ns]
                                   [n (= (brackets n) (dj/write-str (nest n)))]))))
        t (Thread. nil ^Runnable f "depth-probe" (* 512 1024 1024))]
    (.start t)
    (.join t)
    @p))

(defn -main [& _]
  (println "TZ" (str (java.util.TimeZone/getDefault)))
  (doseq [[label x] rows
          slash [true false]]
    (println label slash
             (try (pr-str (dj/write-str x :escape-slash slash))
                  (catch Throwable e (str "THROWS " (.getName (class e)) " " (pr-str (ex-message e)))))))
  (println "depth (nest N) written as (brackets N)" (depth-rows [999 1000 1001 2000 2001 5000 16384 16385]))
  (shutdown-agents))
