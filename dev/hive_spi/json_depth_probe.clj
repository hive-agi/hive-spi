(ns hive-spi.json-depth-probe
  "Probe (dev only): the nesting depth at which each encoder stops writing on
   this host, with the default thread stack (no -Xss). The value is N nested
   vectors around 1, so N is the nesting depth Jackson counts.
   JVM:       clojure -M:dev -m hive-spi.json-depth-probe [unlimited]
   babashka:  bb -cp dev -m hive-spi.json-depth-probe [unlimited]
   `unlimited` lifts hive-spi.json's own limit (when it has one) so the walk
   itself is measured: where it would overflow the stack without the limit."
  (:require [clojure.data.json :as dj]
            [hive-spi.json :as json]))

(defn nest
  "N vectors nested around 1: [[...[1]...]]."
  [n]
  (reduce (fn [x _] [x]) 1 (range n)))

(defn outcome
  "How (F (nest N)) ends: :ok, :overflow, :refused (the documented ex-info)
   or the simple name of whatever else it threw."
  [f n]
  (let [x (nest n)]
    (try (f x) :ok
         (catch StackOverflowError _ :overflow)
         (catch clojure.lang.ExceptionInfo e
           (if (= :json/unencodable (:json/error (ex-data e))) :refused :ex-info))
         (catch Throwable e (keyword (.getSimpleName (class e)))))))

(defn first-failure
  "The smallest depth at which F does not answer :ok (doubling from 500,
   then bisecting), with how it fails there; nil when 2^21 still writes."
  [f]
  (loop [ok 0 n 500]
    (cond
      (> n 2097152) nil
      (= :ok (outcome f n)) (recur n (* 2 n))
      :else (loop [lo ok hi n]
              (if (<= (- hi lo) 1)
                {:depth hi :how (outcome f hi)}
                (let [mid (quot (+ lo hi) 2)]
                  (if (= :ok (outcome f mid)) (recur mid hi) (recur lo mid))))))))

(defn in-thread
  "(F) run in a fresh Thread with the default stack size."
  [f]
  (let [p (promise)
        t (Thread. ^Runnable (fn [] (deliver p (f))))]
    (.start t)
    (.join t)
    @p))

(defn -main [& args]
  (when (some #{"unlimited"} args)
    (when-let [v (get (ns-interns 'hive-spi.json) 'max-depth)]
      (alter-var-root v (constantly Long/MAX_VALUE))))
  (println "host" (if (System/getProperty "babashka.version")
                    (str "babashka " (System/getProperty "babashka.version"))
                    (str "JVM " (System/getProperty "java.version")))
           "args" (vec args))
  (doseq [[label f] [["data.json 2.5.2" dj/write-str]
                     ["hive-spi.json/encode" json/encode]]
          [where run] [["main thread" (fn [g] (g))]
                       ["new thread" in-thread]]
          sample (range 3)]
    (println label "|" where "| sample" sample "|" (run #(first-failure f))))
  (shutdown-agents))
