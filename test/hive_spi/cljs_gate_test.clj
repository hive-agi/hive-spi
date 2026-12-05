(ns hive-spi.cljs-gate-test
  "The cold ClojureScript gate compiles dev/hive_spi/cljs_gate.cljc, which
   requires every .cljc under src/. A .cljc nobody requires is analysed by no
   gate run and warns unseen, so the list must not drift from the tree."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

;; SPDX-License-Identifier: MIT

(defn- gate-requires
  "The namespaces dev/hive_spi/cljs_gate.cljc requires."
  []
  (->> (slurp (io/file "dev" "hive_spi" "cljs_gate.cljc"))
       (re-seq #"\[(hive-spi\.[^\]]+)\]")
       (mapv (comp symbol second))))

(defn- src-cljc
  "Every .cljc namespace under src/, as symbols."
  []
  (->> (file-seq (io/file "src"))
       (filter #(and (.isFile ^java.io.File %)
                     (str/ends-with? (str %) ".cljc")))
       (map (fn [^java.io.File f]
              (-> (str f)
                  (str/replace #"^src/" "")
                  (str/replace #"\.cljc$" "")
                  (str/replace "/" ".")
                  (str/replace "_" "-")
                  symbol)))
       sort
       vec))

(deftest gate-requires-every-src-cljc
  (let [required (set (gate-requires))
        on-disk  (src-cljc)]
    (testing "no .cljc under src/ is missing from the gate"
      (is (= [] (vec (remove required on-disk)))))
    (testing "the gate names nothing absent from src/"
      (is (= [] (vec (remove (set on-disk) required)))))
    (testing "the gate does not compile the same namespace twice"
      (is (= (count required) (count (gate-requires)))))))

(deftest gate-namespace-is-analysable
  (testing "the gate namespace requires at least the tree it guards"
    (is (<= (count (src-cljc)) (count (gate-requires))))))
