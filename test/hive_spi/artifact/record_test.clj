;; MIT License - Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-spi.artifact.record-test
  "ArtifactRecord: the closed schema, the manifest-line mapper, the tag
   projection. Example cases, a generative round trip driven by the schema's
   own generator, and a golden case built from a line the funeraria harness
   really wrote (sisf-playground smoke run, 2026-11-15). No with-redefs."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-spi.artifact.record :as rec]
            [malli.core :as m]
            [malli.generator :as mg]
            [malli.instrument :as mi]))

;; --- fixtures ---------------------------------------------------------------

(def ^:private sha "aa0262445d67f033d9e5e619caed3d2a88a9dceb2fe8f72774dd1d4f515d7cdb")

(def ^:private observed-line
  "The line the harness appended, verbatim from the task brief."
  {:path "/x/666747a3-62c3-4b46-8efa-dfdd5dc963c9.png"
   :artifact/id "666747a3-62c3-4b46-8efa-dfdd5dc963c9"
   :context/id "ctx-smoke-1"
   :account/id "anon"
   :run/id "smoke-20261115"
   :mode "600"
   :kind :screenshot
   :at "2026-11-15T22:02:41.960329403Z"
   :bytes 222263
   :sha256 sha
   :seq 8})

(def ^:private minimal
  {:artifact/path   "/work/lane/a.log"
   :artifact/kind   :log
   :artifact/sha256 sha
   :artifact/bytes  0
   :artifact/at     "2026-11-30T11:00:00Z"
   :lane/id         "hive-artifacts"})

(defn- unqualify
  "The inverse of the harness mapping: a record as the harness would have
   written it (the seven unqualified keys), other keys kept qualified."
  [record]
  (reduce-kv (fn [acc k v]
               (assoc acc (case k
                            :artifact/path :path
                            :artifact/kind :kind
                            :artifact/sha256 :sha256
                            :artifact/bytes :bytes
                            :artifact/at :at
                            :artifact/seq :seq
                            :artifact/mode :mode
                            k)
                      v))
             {}
             record))

;; --- schema -----------------------------------------------------------------

(deftest kind-is-a-closed-sum
  (is (= [:screenshot :transcript :log :table :patch :data :report-binary :other] rec/kinds))
  (doseq [k rec/kinds]
    (is (m/validate rec/ArtifactKind k)))
  (doseq [bad [:video :Log "log" nil 1]]
    (is (not (m/validate rec/ArtifactKind bad)) (pr-str bad))))

(deftest unknown-kind-is-refused-not-reaped
  (testing "an unknown kind is an error value naming the record, never a throw"
    (doseq [k [:video "video" "Screenshot2" 7]]
      (let [res (rec/from-manifest-line (assoc (unqualify minimal) :kind k) "l")]
        (is (= :artifact/invalid-record (:error res)) (pr-str k)))))
  (testing "text kinds are lower-cased"
    (doseq [[k want] [["Screenshot" :screenshot] ["LOG" :log] [":Table" :table]
                      ["other" :other]]]
      (is (= want (-> (rec/from-manifest-line (assoc (unqualify minimal) :kind k) "l")
                      :ok :artifact/kind))
          (pr-str k)))))

(deftest whole-string-matching-refuses-a-trailing-newline
  (doseq [[schema good] [[rec/Sha256Hex sha]
                         [rec/AbsolutePath "/x/a.png"]
                         [rec/IsoInstant "2026-11-15T22:02:41Z"]
                         [rec/LaneId "lane-1"]
                         [rec/CardId "card.1"]
                         [rec/FileMode "600"]]]
    (is (m/validate schema good) (pr-str good))
    (doseq [tail ["\n" "\r\n" "\r" "\u0000"]]
      (is (not (m/validate schema (str good tail)))
          (pr-str [good tail])))))

(deftest absolute-path-is-lexically-normalised
  (doseq [ok ["/a" "/a/b.log" "/home/k/.hive/artifacts/l/x.png" "/a/..b/c." "/a/.hidden"]]
    (is (m/validate rec/AbsolutePath ok) ok))
  (doseq [bad ["" "a" "relative/a" "/" "//" "/a//b" "/a/" "/a/./b" "/./a" "/a/."
               "/a/../b" "/.." "/a/.." "/../../etc/passwd"
               "/home/k/.hive/artifacts/l/../../../../.ssh/id_rsa"
               "/x/a\u0000b" "/x/a\nb" "/x/a\rb" (str "/" (apply str (repeat 4100 "a")))
               nil 1 :k]]
    (is (not (m/validate rec/AbsolutePath bad)) (pr-str bad))))

(deftest nonblank-refuses-invisible-text-on-every-host
  (doseq [bad ["" " " "\t\n" "\u00a0" "\u200b" "\ufeff" " \u00a0\u200b " nil 1]]
    (is (not (m/validate rec/NonBlank bad)) (pr-str bad)))
  (is (m/validate rec/NonBlank " a ")))

(deftest ids-are-tag-safe-and-refused-not-slugged
  (doseq [ok ["a" "A1" "hive-artifacts" "sisf-playground-20261115" "a.b_c-d"
              (apply str (repeat 128 "a"))]]
    (is (m/validate rec/LaneId ok) ok)
    (is (m/validate rec/CardId ok) ok))
  (doseq [bad ["" "-a" ".a" "_a" "my lane" " a" "a " "a,scope:project:evil"
               "a:b" "a\nb" "c1 scope:project:evil\nx" "\u00a0" "é" "a/b"
               (apply str (repeat 129 "a")) nil 1]]
    (is (not (m/validate rec/LaneId bad)) (pr-str bad))
    (is (not (m/validate rec/CardId bad)) (pr-str bad)))
  (testing "the mapper returns an error value rather than a slug"
    (doseq [bad ["" "-a" "my lane" "a,scope:project:evil" "a:b" "a\nb" "a\n"
                 "c1 scope:project:evil\nx" "\u00a0" 1]]
      (is (= :artifact/invalid-record
             (:error (rec/from-manifest-line minimal bad))) (pr-str bad))
      (is (= :artifact/invalid-record
             (:error (rec/from-manifest-line (assoc minimal :card/id bad) nil)))
          (pr-str bad)))))

(deftest sha256-is-64-lowercase-hex
  (is (m/validate rec/Sha256Hex sha))
  (doseq [bad [(subs sha 1) (str sha "0") (str/upper-case sha)
               (str (subs sha 0 63) "g") "" nil 42]]
    (is (not (m/validate rec/Sha256Hex bad)) (pr-str bad))))

(deftest record-requires-the-six-keys
  (is (rec/valid? minimal))
  (doseq [k (keys minimal)]
    (is (not (rec/valid? (dissoc minimal k))) (str "missing " k))))

(deftest record-is-closed
  (is (not (rec/valid? (assoc minimal :artifact/extra 1))))
  (is (not (rec/valid? (assoc minimal :path "/x")))))

(deftest record-field-constraints
  (testing "optional keys are accepted when well formed"
    (is (rec/valid? (assoc minimal
                           :artifact/id "id-1" :run/id "RUN-1" :card/id "2026-abc"
                           :artifact/mode "600" :artifact/seq 0
                           :artifact/retention :permanent
                           :artifact/sensitive? false
                           :context/id "ctx" :account/id "anon"))))
  (testing "each constraint refuses"
    (doseq [[k v] [[:artifact/path "relative/a.log"]
                   [:artifact/bytes -1]
                   [:artifact/bytes 1.5]
                   [:artifact/at "2026-11-30"]
                   [:artifact/at "2026-11-30T11:00:00+03:00"]
                   [:artifact/at "2026-13-30T11:00:00Z"]
                   [:lane/id ""]
                   [:lane/id "   "]
                   [:artifact/retention :forever]
                   [:artifact/sensitive? "yes"]
                   [:artifact/seq -1]
                   [:artifact/mode "rw"]
                   [:run/id ""]]]
      (is (not (rec/valid? (assoc minimal k v))) (pr-str [k v]))))
  (testing "instants may carry 1 to 9 fractional digits"
    (doseq [at ["2026-11-30T11:00:00Z" "2026-11-30T11:00:00.1Z"
                "2026-11-15T22:02:41.960329403Z"]]
      (is (rec/valid? (assoc minimal :artifact/at at)) at))))

(deftest predicates-are-total
  (doseq [x [nil 1 "s" :k [] {} #{} (Object.)]]
    (is (false? (rec/valid? x)))
    (is (some? (rec/explain x)) (pr-str x)))
  (is (nil? (rec/explain minimal))))

;; --- from-manifest-line -----------------------------------------------------

(deftest maps-the-harness-keys
  (let [res (rec/from-manifest-line {:path "/a/b.png" :kind :screenshot :sha256 sha
                                     :bytes 3 :at "2026-11-30T11:00:00Z"
                                     :seq 2 :mode "600"}
                                    "lane-1")]
    (is (r/ok? res))
    (is (= {:artifact/path "/a/b.png" :artifact/kind :screenshot
            :artifact/sha256 sha :artifact/bytes 3
            :artifact/at "2026-11-30T11:00:00Z"
            :artifact/seq 2 :artifact/mode "600"
            :lane/id "lane-1"}
           (:ok res)))))

(deftest accepts-already-qualified-keys
  (let [res (rec/from-manifest-line minimal nil)]
    (is (= {:ok minimal} res))))

(deftest lane-argument-wins-over-the-line
  (is (= "from-arg" (-> (rec/from-manifest-line (assoc minimal :lane/id "from-line") "from-arg")
                        :ok :lane/id)))
  (is (= "from-line" (-> (rec/from-manifest-line (assoc minimal :lane/id "from-line") nil)
                         :ok :lane/id))))

(deftest qualified-key-wins-over-unqualified
  (is (= :log (-> (rec/from-manifest-line (assoc minimal :kind :table) "l")
                  :ok :artifact/kind))))

(deftest kind-text-is-normalized
  (doseq [k ["log" ":log" :log]]
    (is (= :log (-> (rec/from-manifest-line (assoc (unqualify minimal) :kind k) "l")
                    :ok :artifact/kind))
        (pr-str k)))
  (is (r/err? (rec/from-manifest-line (assoc (unqualify minimal) :kind "video") "l"))))

(deftest unknown-keys-are-dropped
  (let [res (rec/from-manifest-line (assoc minimal :stray 1 :other/thing 2) "l")]
    (is (r/ok? res))
    (is (not (contains? (:ok res) :stray)))
    (is (not (contains? (:ok res) :other/thing)))))

(deftest bad-input-is-an-error-value-never-a-throw
  (testing "not a map"
    (doseq [x [nil 1 "line" :k [1 2] #{} '(1)]]
      (let [res (rec/from-manifest-line x "l")]
        (is (= :artifact/invalid-line (:error res)) (pr-str x)))))
  (testing "a map the schema refuses names the candidate and the reason"
    (doseq [[label line lane]
            [["no lane" (unqualify (dissoc minimal :lane/id)) nil]
             ["blank lane" (unqualify minimal) "  "]
             ["short sha" (assoc (unqualify minimal) :sha256 "abc") "l"]
             ["relative path" (assoc (unqualify minimal) :path "a.log") "l"]
             ["negative bytes" (assoc (unqualify minimal) :bytes -5) "l"]
             ["empty map" {} "l"]
             ["wrong types" {:path 1 :kind 2 :sha256 3 :bytes "4" :at 5} "l"]]]
      (let [res (rec/from-manifest-line line lane)]
        (is (= :artifact/invalid-record (:error res)) label)
        (is (some? (:explanation res)) label)
        (is (map? (:candidate res)) label)))))

(deftest golden-observed-harness-line
  (let [res (rec/from-manifest-line observed-line "sisf-playground-20261115")
        expected {:artifact/path "/x/666747a3-62c3-4b46-8efa-dfdd5dc963c9.png"
                  :artifact/id "666747a3-62c3-4b46-8efa-dfdd5dc963c9"
                  :context/id "ctx-smoke-1"
                  :account/id "anon"
                  :run/id "smoke-20261115"
                  :artifact/mode "600"
                  :artifact/kind :screenshot
                  :artifact/at "2026-11-15T22:02:41.960329403Z"
                  :artifact/bytes 222263
                  :artifact/sha256 sha
                  :artifact/seq 8
                  :lane/id "sisf-playground-20261115"}]
    (is (= {:ok expected} res))
    (is (rec/valid? (:ok res)))
    (is (= ["lane:sisf-playground-20261115" "kind:screenshot" "sha:aa0262445d67"]
           (rec/record->tags (:ok res))))
    (testing "the record is a fixed point of the mapper"
      (is (= {:ok expected} (rec/from-manifest-line expected nil))))))

;; --- tags -------------------------------------------------------------------

(deftest sha12-is-the-first-twelve-characters
  (is (= "aa0262445d67" (rec/sha12 sha))))

(deftest tags-are-stable-and-conditional
  (is (= ["lane:hive-artifacts" "kind:log" "sha:aa0262445d67"]
         (rec/record->tags minimal)))
  (is (= ["lane:hive-artifacts" "kind:log" "sha:aa0262445d67" "card:2026-abc"]
         (rec/record->tags (assoc minimal :card/id "2026-abc"))))
  (is (= ["lane:hive-artifacts" "kind:log" "sha:aa0262445d67" "sensitive"]
         (rec/record->tags (assoc minimal :artifact/sensitive? true))))
  (is (= ["lane:hive-artifacts" "kind:log" "sha:aa0262445d67"]
         (rec/record->tags (assoc minimal :artifact/sensitive? false))))
  (is (= ["lane:hive-artifacts" "kind:log" "sha:aa0262445d67" "card:c1" "sensitive"]
         (rec/record->tags (assoc minimal :card/id "c1" :artifact/sensitive? true))))
  (testing "ids are copied verbatim: a lane with spaces is refused upstream"
    (is (= "lane:my-lane.1_x"
           (first (rec/record->tags (assoc minimal :lane/id "my-lane.1_x")))))
    (is (= :artifact/invalid-record
           (:error (rec/from-manifest-line minimal " my  lane 1 "))))))

(deftest mapper-handles-sorted-maps-and-foreign-keys
  (testing "a sorted map with string keys does not throw"
    (doseq [line [(sorted-map "path" "/a") (sorted-map 1 2) (sorted-map)
                  (sorted-map "a" 1 "b" 2)
                  (into (sorted-map-by (fn [a b] (compare (str a) (str b)))) {:path "/a" "x" 1})]]
      (is (= :artifact/invalid-record (:error (rec/from-manifest-line line "l")))
          (pr-str line))))
  (testing "a sorted map of keyword keys maps like a hash map"
    (is (= {:ok minimal}
           (rec/from-manifest-line (into (sorted-map) minimal) nil)))
    (is (= (rec/from-manifest-line (unqualify minimal) "hive-artifacts")
           (rec/from-manifest-line (into (sorted-map) (unqualify minimal)) "hive-artifacts"))))
  (testing "string keys are ignored, not an error by themselves"
    (is (= {:ok minimal}
           (rec/from-manifest-line (assoc minimal "path" "/other" 7 8) nil))))
  (testing "records and other map types are maps"
    (is (r/err? (rec/from-manifest-line (java.util.HashMap.) "l")))))

(deftest nil-optional-keys-are-dropped-nil-required-keys-fail
  (let [with-nils (assoc minimal :artifact/mode nil :artifact/id nil :context/id nil
                         :run/id nil :card/id nil :artifact/seq nil
                         :artifact/retention nil :artifact/sensitive? nil
                         :account/id nil)]
    (is (= {:ok minimal} (rec/from-manifest-line with-nils nil)))
    (is (= {:ok minimal} (rec/from-manifest-line (assoc (unqualify minimal) :mode nil :seq nil) nil))))
  (doseq [k (keys minimal)]
    (let [res (rec/from-manifest-line (assoc minimal k nil) nil)]
      (is (= :artifact/invalid-record (:error res)) (str k)))))

(deftest at-accepts-host-instants-as-utc-text
  (let [d (java.util.Date. 1763244161960)
        want "2025-11-15T22:02:41.960Z"]
    (is (= want (-> (rec/from-manifest-line (assoc minimal :artifact/at d) nil) :ok :artifact/at)))
    (is (= want (-> (rec/from-manifest-line (assoc (unqualify minimal) :at d) "l") :ok :artifact/at)))
    (is (= (java.time.Instant/ofEpochMilli 1763244161960)
           (java.time.Instant/parse want))))
  (testing "a read #inst round-trips"
    (let [d (clojure.edn/read-string "#inst \"2026-11-15T22:02:41Z\"")]
      (is (= "2026-11-15T22:02:41Z"
             (-> (rec/from-manifest-line (assoc minimal :artifact/at d) nil) :ok :artifact/at)))))
  (testing "offset and zoned text stay refused"
    (doseq [at ["2026-11-30T11:00:00-03:00" "2026-11-30T11:00:00-03:00[America/Bahia]"
                "Sun Nov 15 22:02:41 UTC 2026" "2026-11-15T22:02:41Z\n"]]
      (is (r/err? (rec/from-manifest-line (assoc minimal :artifact/at at) nil)) at))))

(deftest mode-is-text-or-an-octal-number
  (is (= "600" (-> (rec/from-manifest-line (assoc (unqualify minimal) :mode 0600) "l")
                   :ok :artifact/mode)))
  (is (= "644" (-> (rec/from-manifest-line (assoc (unqualify minimal) :mode 0644) "l")
                   :ok :artifact/mode)))
  (is (= "600" (-> (rec/from-manifest-line (assoc (unqualify minimal) :mode "600") "l")
                   :ok :artifact/mode)))
  (doseq [bad [-1 :600 [6 0 0] 1.5 "rw" "60000" 99999 "600\n"]]
    (is (r/err? (rec/from-manifest-line (assoc (unqualify minimal) :mode bad) "l"))
        (pr-str bad))))

(deftest error-value-is-bounded
  (let [big  (apply str (repeat 1000000 "a"))
        res  (rec/from-manifest-line (assoc minimal :artifact/path (str "relative" big)
                                            :artifact/id big :run/id [big big]) nil)]
    (is (= :artifact/invalid-record (:error res)))
    (is (< (count (pr-str res)) 5000))
    (is (map? (:candidate res)))
    (is (= #{:artifact/path :artifact/kind :artifact/sha256 :artifact/bytes
             :artifact/at :lane/id :artifact/id :run/id}
           (set (keys (:candidate res)))))))

;; --- trifectas and properties -----------------------------------------------

(defspec sha12-contract 50
  (prop/for-all [s (mg/generator rec/Sha256Hex)]
    (let [out (rec/sha12 s)]
      (and (m/validate [:re #"^[0-9a-f]{12}$"] out)
           (str/starts-with? s out)))))

(defspec record->tags-contract 50
  (prop/for-all [record (mg/generator rec/ArtifactRecord)]
    (let [out (rec/record->tags record)]
      (and (vector? out)
           (every? string? out)
           (str/starts-with? (nth out 0) "lane:")
           (= (str "kind:" (name (:artifact/kind record))) (nth out 1))
           (= (str "sha:" (rec/sha12 (:artifact/sha256 record))) (nth out 2))
           (= (boolean (:card/id record))
              (boolean (some #(str/starts-with? % "card:") out)))
           (= (true? (:artifact/sensitive? record))
              (boolean (some #{"sensitive"} out)))))))

(hst/deftrifecta-from-schema valid?-contract
  hive-spi.artifact.record/valid?
  {:in        [:or rec/ArtifactRecord :any]
   :out       :boolean
   :rel       (fn [x out] (= out (m/validate rec/ArtifactRecord x)))
   :num-tests 50})

(hst/deftrifecta-from-schema explain-contract
  hive-spi.artifact.record/explain
  {:in        [:or rec/ArtifactRecord :any]
   :out       [:maybe :map]
   :rel       (fn [x out] (= (nil? out) (rec/valid? x)))
   :num-tests 50})

(def ^:private tag-re #"[a-z]+:[A-Za-z0-9._-]+")

(defspec every-tag-is-injection-safe 200
  (prop/for-all [record (mg/generator rec/ArtifactRecord)
                 card   (gen/one-of [(gen/return nil) (mg/generator rec/CardId)])
                 sens   gen/boolean]
    (let [record (cond-> (assoc record :artifact/sensitive? sens)
                   card (assoc :card/id card)
                   (not card) (dissoc :card/id))]
      (every? #(or (= "sensitive" %) (some? (re-matches tag-re %)))
              (rec/record->tags record)))))

(defspec hostile-ids-never-become-tags 200
  (prop/for-all [lane (gen/one-of [gen/string gen/string-ascii
                                   (gen/elements ["a,scope:project:evil" "a b" "a\nb"
                                                  "\u00a0" "a:b" "a\n"])])
                 card gen/string-ascii]
    (let [res (rec/from-manifest-line (assoc minimal :card/id card) lane)]
      (if (r/ok? res)
        (every? #(or (= "sensitive" %) (some? (re-matches tag-re %)))
                (rec/record->tags (:ok res)))
        (= :artifact/invalid-record (:error res))))))

(defspec every-schema-string-is-whole-string 100
  (prop/for-all [tail (gen/elements ["\n" "\r\n" "\r" "\u0000" " "])
                 lead (gen/elements ["\n" " "])]
    (and (not (m/validate rec/Sha256Hex (str sha tail)))
         (not (m/validate rec/Sha256Hex (str lead sha)))
         ;; a space is a legal path character; the control characters are not
         (or (= tail " ") (not (m/validate rec/AbsolutePath (str "/x/a" tail))))
         (not (m/validate rec/IsoInstant (str "2026-11-15T22:02:41Z" tail)))
         (not (m/validate rec/FileMode (str "600" tail)))
         (not (m/validate rec/LaneId (str "lane-1" tail)))
         (not (m/validate rec/CardId (str lead "c1")))
         ;; NonBlank is about visible content, not anchoring: text with some
         ;; stays valid whatever surrounds it, blank text never is
         (m/validate rec/NonBlank (str lead "a" tail))
         (not (m/validate rec/NonBlank (str lead (if (= tail "\u0000") "" tail)))))))

(defspec generated-records-conform 100
  (prop/for-all [record (mg/generator rec/ArtifactRecord)]
    (and (rec/valid? record)
         (nil? (rec/explain record)))))

(defspec round-trip-through-the-harness-spelling 100
  (prop/for-all [record (mg/generator rec/ArtifactRecord)]
    (let [lane (:lane/id record)]
      (and (= {:ok record} (rec/from-manifest-line record nil))
           (= {:ok record} (rec/from-manifest-line (unqualify record) lane))
           (= {:ok record} (rec/from-manifest-line (unqualify (dissoc record :lane/id)) lane))))))

(def ^:private line-gen
  "Anything a reader could hand the mapper: any value, a sorted map with
   string or mixed keys, a map with string keys, a hash map with junk values."
  (gen/one-of
   [gen/any-printable-equatable
    (gen/fmap #(into (sorted-map) %) (gen/map gen/string-alphanumeric gen/any-printable-equatable))
    (gen/fmap #(into (sorted-map-by (fn [a b] (compare (str a) (str b)))) %)
              (gen/map (gen/one-of [gen/keyword gen/string-alphanumeric gen/small-integer])
                       gen/any-printable-equatable))
    (gen/map gen/string-alphanumeric gen/any-printable-equatable)
    (gen/fmap #(into (sorted-map) %) (gen/map gen/small-integer gen/small-integer))
    (gen/fmap (fn [[m k v]] (assoc m k v))
              (gen/tuple (gen/return (unqualify minimal))
                         (gen/elements (keys (unqualify minimal)))
                         gen/any-printable-equatable))]))

(defspec mapper-is-total-over-any-value 300
  (prop/for-all [x line-gen
                 lane (gen/one-of [(gen/return nil) gen/string gen/any-printable-equatable])]
    (let [res (try (rec/from-manifest-line x lane)
                   (catch Throwable _ ::threw))]
      (and (not= ::threw res)
           (or (r/ok? res) (r/err? res))
           (if (r/ok? res) (rec/valid? (:ok res)) true)))))

(defspec mapper-is-total-over-mangled-records 100
  (prop/for-all [record (mg/generator rec/ArtifactRecord)
                 k      (gen/elements (keys minimal))
                 junk   gen/any-printable-equatable]
    (let [res (rec/from-manifest-line (assoc record k junk) nil)]
      (if (r/ok? res)
        (rec/valid? (:ok res))
        (= :artifact/invalid-record (:error res))))))

;; --- instrumented -----------------------------------------------------------

(deftest functions-honour-their-contracts-under-instrumentation
  (let [f {:filters [(mi/-filter-ns 'hive-spi.artifact.record)]}]
    (mi/instrument! f)
    (try
      (is (r/ok? (rec/from-manifest-line observed-line "lane")))
      (is (r/err? (rec/from-manifest-line nil "lane")))
      (is (r/err? (rec/from-manifest-line {:path 1} nil)))
      (is (= "aa0262445d67" (rec/sha12 sha)))
      (is (= 3 (count (rec/record->tags minimal))))
      (is (false? (rec/valid? nil)))
      (finally (mi/unstrument! f)))))
