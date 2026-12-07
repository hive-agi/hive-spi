(ns hive-spi.json-bench
  "Bench (dev only): encode against clojure.data.json 2.5.2 on a realistic
   tool result of about 31 kB (the size review 20261207144507-3c62b1db timed
   under babashka). Checks the bytes are equal first, then prints medians.
   babashka: bb -cp \"$(clojure -Spath -M:dev)\" -m hive-spi.json-bench [iterations]
   JVM:      clojure -M:dev -m hive-spi.json-bench [iterations]"
  (:require [clojure.data.json :as dj]
            [hive-spi.json :as json]))

(defn tool-result
  "A deterministic tool-result-like value: 40 rows of mixed scalars, nested
   maps, keyword values, slashes, non-ASCII text and a few long strings."
  []
  {:jsonrpc "2.0"
   :id 42
   :result
   {:content
    [{:type "text"
      :text (apply str (for [i (range 100)]
                         (str "line " i ": /home/klein/PP/hive/src/x_" i ".clj \u00e9\u00e7\u00e3o \"q\"\n")))}]
    :rows
    (vec (for [i (range 78)]
           {:id (str "20261207-" i)
            :ns/kind (if (even? i) :kanban/todo :kanban/done)
            :title (str "Card n\u00ba " i " \u2014 caf\u00e9/na\u00efve <tag> & \"quoted\"")
            :score (/ i 7.0)
            :count (* i 1000003)
            :big (bigint (* i 1000000007))
            :ok (odd? i)
            :none nil
            :tags (mapv #(str "tag/" %) (range (mod i 5)))
            :nested {:path ["a" "b/c" i] :when "2026-12-07T15:15:00Z" :uuid-ish (str "8a1c3f0e-" i)}}))
    :isError false}})

(defn median-us
  "Median wall time of (F) in microseconds over N runs."
  [f n]
  (let [ts (sort (for [_ (range n)]
                   (let [t0 (System/nanoTime)] (f) (- (System/nanoTime) t0))))]
    (/ (nth ts (quot n 2)) 1000.0)))

(defn -main [& [n]]
  (let [n (if n (parse-long n) 300)
        v (tool-result)
        expected (dj/write-str v)
        actual (json/encode v)]
    (println "host" (if (System/getProperty "babashka.version")
                      (str "babashka " (System/getProperty "babashka.version"))
                      (str "JVM " (System/getProperty "java.version"))))
    (println "bytes" (count expected) "equal-to-data.json" (= expected actual)
             "equal-raw-slash" (= (dj/write-str v :escape-slash false)
                                  (json/encode v {:escape-slash? false})))
    (dotimes [_ (quot n 3)] (dj/write-str v) (json/encode v))
    (doseq [pass [1 2]]
      (println "pass" pass "n" n
               "data.json-us" (median-us #(dj/write-str v) n)
               "encode-us" (median-us #(json/encode v) n)))))
