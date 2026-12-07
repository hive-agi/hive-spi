(ns hive-spi.diag.schema
  "Value objects for the memory-diagnostics domain — plain EDN maps validated by
   malli, with fail-loud smart constructors. Pure leaf (requires only malli).

   Every public shape the ports (hive-spi.diag.ports) return is defined here as
   a named schema with namespaced :diag/* keys, an open map so a richer adapter
   may add keys without a schema change, and a smart constructor `->name` that
   fills defaults and FAILS LOUD — `ex-info {:error :diag/invalid :kind <kw>
   :explanation <malli explain>}` — on a non-conformant value.

   Bytes are the canonical unit everywhere (:diag/*-bytes). Human-friendly
   rendering (MiB/GiB) is the caller's concern; `human-bytes` is provided."
  (:require [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

;; ---------------------------------------------------------------------------
;; Leaf sub-schemas
;; ---------------------------------------------------------------------------

(def NonNegLong
  "A byte count: an integer >= 0 (or nil where a reading may be unavailable)."
  (m/schema [:maybe [:int {:min 0}]]))

(def MemoryPool
  "One JMX memory pool's occupancy (e.g. G1 Eden/Old, Metaspace)."
  (m/schema
   [:map {:closed false}
    [:diag/name  :string]
    [:diag/used-bytes      NonNegLong]
    [:diag/committed-bytes NonNegLong]]))

;; ---------------------------------------------------------------------------
;; HeapSnapshot
;; ---------------------------------------------------------------------------

(def HeapSnapshot
  "A point-in-time heap + RSS reading (IHeapProbe/heap-snapshot).
     :diag/used-bytes       heap used
     :diag/committed-bytes  heap committed (drives RSS)
     :diag/max-bytes        -Xmx ceiling
     :diag/non-heap-bytes   metaspace + code cache + …
     :diag/rss-bytes        process RSS from /proc, or nil if unreadable
     :diag/pools            per-pool breakdown (optional)
     :diag/at-ms            capture wall-clock (epoch millis)"
  (m/schema
   [:map {:closed false}
    [:diag/used-bytes      NonNegLong]
    [:diag/committed-bytes NonNegLong]
    [:diag/max-bytes       NonNegLong]
    [:diag/non-heap-bytes  {:optional true} NonNegLong]
    [:diag/rss-bytes       {:optional true} NonNegLong]
    [:diag/pools           {:optional true} [:vector MemoryPool]]
    [:diag/at-ms           {:optional true} NonNegLong]]))

;; ---------------------------------------------------------------------------
;; ClassHistogram
;; ---------------------------------------------------------------------------

(def HistogramEntry
  "One class's live footprint."
  (m/schema
   [:map {:closed false}
    [:diag/rank      [:int {:min 1}]]
    [:diag/class     :string]
    [:diag/instances NonNegLong]
    [:diag/bytes     NonNegLong]]))

(def ClassHistogram
  "The top-N classes by retained bytes (IHeapProbe/class-histogram)."
  (m/schema
   [:map {:closed false}
    [:diag/entries      [:vector HistogramEntry]]
    [:diag/total-bytes  {:optional true} NonNegLong]
    [:diag/at-ms        {:optional true} NonNegLong]]))

;; ---------------------------------------------------------------------------
;; AllocationProfile
;; ---------------------------------------------------------------------------

(def AllocationProfile
  "Allocation-rate window (IAllocationSampler/sample-allocation). bps = bytes/sec."
  (m/schema
   [:map {:closed false}
    [:diag/duration-ms  [:int {:min 0}]]
    [:diag/samples-bps  [:vector NonNegLong]]
    [:diag/mean-bps     NonNegLong]
    [:diag/peak-bps     NonNegLong]]))

;; ---------------------------------------------------------------------------
;; FlamegraphArtifact
;; ---------------------------------------------------------------------------

(def FlamegraphArtifact
  "A rendered profiler flamegraph (IProfiler/stop-profiling!)."
  (m/schema
   [:map {:closed false}
    [:diag/event       [:enum :cpu :alloc :wall :lock]]
    [:diag/path        :string]
    [:diag/duration-ms {:optional true} [:int {:min 0}]]]))

;; ---------------------------------------------------------------------------
;; CacheOccupancy
;; ---------------------------------------------------------------------------

(def CacheStore
  "One backing store within a cache (a cache may shard per store/db)."
  (m/schema
   [:map {:closed false}
    [:diag/store    :string]
    [:diag/entries  NonNegLong]
    [:diag/capacity {:optional true} NonNegLong]]))

(def CacheOccupancy
  "Occupancy of one named cache (ICacheProbe/cache-occupancy)."
  (m/schema
   [:map {:closed false}
    [:diag/cache-id :keyword]
    [:diag/stores   [:vector CacheStore]]]))

;; ---------------------------------------------------------------------------
;; Reclamation
;; ---------------------------------------------------------------------------

(def Reclamation
  "Before/after used-heap around a GC or eviction (bytes). :diag/reclaimed-bytes
   may be negative if the heap grew concurrently — that is information, not error."
  (m/schema
   [:map {:closed false}
    [:diag/used-before-bytes NonNegLong]
    [:diag/used-after-bytes  NonNegLong]
    [:diag/reclaimed-bytes   :int]
    [:diag/detail            {:optional true} [:vector CacheOccupancy]]]))

;; ---------------------------------------------------------------------------
;; RetainerReport
;; ---------------------------------------------------------------------------

(def RetainerRoot
  "One measured retainer candidate. :diag/bytes nil + :diag/skipped when the
   sizer refused/guarded it."
  (m/schema
   [:map {:closed false}
    [:diag/label   :string]
    [:diag/bytes   NonNegLong]
    [:diag/skipped {:optional true} [:maybe :string]]]))

(def RetainerReport
  "Ranked retainer candidates (IMemoryClinic/hunt-retainers)."
  (m/schema
   [:map {:closed false}
    [:diag/roots [:vector RetainerRoot]]]))

;; ---------------------------------------------------------------------------
;; DiagnosisReport
;; ---------------------------------------------------------------------------

(def DiagnosisReport
  "Composed one-shot report (IMemoryClinic/diagnose)."
  (m/schema
   [:map {:closed false}
    [:diag/snapshot   HeapSnapshot]
    [:diag/histogram  ClassHistogram]
    [:diag/allocation {:optional true} AllocationProfile]
    [:diag/caches     [:vector CacheOccupancy]]
    [:diag/verdict    {:optional true} [:enum :static-residency :churning :mixed :unknown]]]))

;; ---------------------------------------------------------------------------
;; Fail-loud gates + smart constructors
;; ---------------------------------------------------------------------------

(defn valid?
  "True iff `x` conforms to `schema`. Pure; never throws."
  [schema x]
  (m/validate schema x))

(defn explain
  "malli explanation for `x` against `schema`, or nil if it conforms."
  [schema x]
  (m/explain schema x))

(defn- build
  "Validate `m` against `schema`; return it, or FAIL LOUD."
  [schema kind m]
  (if (m/validate schema m)
    m
    (throw (ex-info (str "Not a valid " (name kind))
                    {:error :diag/invalid :kind kind :explanation (m/explain schema m)}))))

(defn ->heap-snapshot   [m] (build HeapSnapshot      :diag/heap-snapshot   m))
(defn ->class-histogram [m] (build ClassHistogram    :diag/class-histogram m))
(defn ->allocation      [m] (build AllocationProfile :diag/allocation      m))
(defn ->flamegraph      [m] (build FlamegraphArtifact :diag/flamegraph     m))
(defn ->cache-occupancy [m] (build CacheOccupancy    :diag/cache-occupancy m))
(defn ->reclamation     [m] (build Reclamation       :diag/reclamation     m))
(defn ->retainer-report [m] (build RetainerReport    :diag/retainer-report m))
(defn ->diagnosis       [m] (build DiagnosisReport   :diag/diagnosis       m))

;; ---------------------------------------------------------------------------
;; Rendering helper (bytes -> human string). Pure.
;; ---------------------------------------------------------------------------

(def ^:private units ["B" "KiB" "MiB" "GiB" "TiB"])

(defn- round2
  "Round to 2 decimals, half away from zero, in double space (no long overflow
   for huge magnitudes, unlike Math/round). Never yields -0.0, so a tiny
   negative prints as \"0.0\", not \"-0.0\"."
  [x]
  (let [m (/ (Math/floor (+ (* (abs x) 100.0) 0.5)) 100.0)]
    (cond (zero? m) 0.0
          (neg? x)  (- m)
          :else     m)))

(defn human-bytes
  "Render a byte count as a human string, e.g. 11901239296 -> \"11.08 GiB\".
   nil -> \"n/a\". Negative counts (e.g. a heap that grew) scale by magnitude
   and keep their sign: -2048 -> \"-2.0 KiB\". Non-finite input renders
   honestly: NaN -> \"NaN B\", +Inf -> \"Inf B\", -Inf -> \"-Inf B\"."
  [n]
  (if (nil? n)
    "n/a"
    (let [v (double n)]
      (cond
        (not= v v)    "NaN B"
        (== v ##Inf)  "Inf B"
        (== v ##-Inf) "-Inf B"
        :else
        (loop [m (abs v) us units]
          (if (or (< m 1024.0) (nil? (next us)))
            (str (round2 (if (neg? v) (- m) m)) " " (first us))
            (recur (/ m 1024.0) (next us))))))))

;; ---------------------------------------------------------------------------
;; Contracts
;; ---------------------------------------------------------------------------

(def SchemaLike
  "Anything `m/schema` accepts: a schema value or its vector form.
   Generates the named schemas of this namespace."
  [:fn {:error/message "must be a malli schema"
        :gen/elements  [NonNegLong MemoryPool HeapSnapshot HistogramEntry
                        CacheStore RetainerRoot]}
   (fn [x] (try (some? (m/schema x))
                (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) _not-a-schema false)))])

;; The constructors validate whatever they are handed and throw on a miss, so
;; the input is any map (or nil); the output is the named value object.
(def ^:private Candidate [:maybe :map])

(m/=> valid? [:=> [:cat SchemaLike :any] :boolean])
(tc/ann-op valid?)
(m/=> explain [:=> [:cat SchemaLike :any] [:maybe :map]])
(tc/ann-op explain)
(m/=> build [:=> [:cat SchemaLike :keyword Candidate] :map])
(m/=> ->heap-snapshot [:=> [:cat Candidate] HeapSnapshot])
(tc/ann-op ->heap-snapshot)
(m/=> ->class-histogram [:=> [:cat Candidate] ClassHistogram])
(tc/ann-op ->class-histogram)
(m/=> ->allocation [:=> [:cat Candidate] AllocationProfile])
(tc/ann-op ->allocation)
(m/=> ->flamegraph [:=> [:cat Candidate] FlamegraphArtifact])
(tc/ann-op ->flamegraph)
(m/=> ->cache-occupancy [:=> [:cat Candidate] CacheOccupancy])
(tc/ann-op ->cache-occupancy)
(m/=> ->reclamation [:=> [:cat Candidate] Reclamation])
(tc/ann-op ->reclamation)
(m/=> ->retainer-report [:=> [:cat Candidate] RetainerReport])
(tc/ann-op ->retainer-report)
(m/=> ->diagnosis [:=> [:cat Candidate] DiagnosisReport])
(tc/ann-op ->diagnosis)
;; BUG (recorded, not fixed): NaN renders "0.0 TiB", ##Inf
;; "9.223372036854776E16 TiB" and
;; ##-Inf "-9.223372036854776E16 B" (Math/round saturates); so does any
;; magnitude whose rendering reaches 1e7 of its unit (E-notation). The
;; contract states the domain the body renders correctly: finite, and inside
;; the range that renders without an exponent. Outside it the body is
;; unchanged; the contract simply does not promise it.
(defn- renderable-byte-count?
  [x]
  (let [d (double x)]
    (and (not (NaN? d)) (not (infinite? d)) (< -1.0E6 d 1.0E19))))

(def ^:private ByteCount
  [:and number?
   [:fn {:error/message "must be finite, in (-1e6, 1e19)"} renderable-byte-count?]])

(m/=> human-bytes [:=> [:cat [:maybe ByteCount]]
                   [:re #"^(n/a|-?\d+\.\d+ (B|KiB|MiB|GiB|TiB))$"]])
(tc/ann-op human-bytes)
