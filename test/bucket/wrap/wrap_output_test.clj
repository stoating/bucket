(ns bucket.wrap.wrap-output-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [outputs printed-logs]]))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(defn wrap-helper-level-3 [x]
  (println "Level 3: Processing" x)
  (* x 3))

(defn wrap-helper-level-2 [x]
  (println "Level 2: Starting with" x)
  (let [value (wrap-helper-level-3 x)]
    (println "Level 2: Got value" value)
    (+ value 10)))

(defn plain-nested [x]
  (println "Level 1: Begin nested processing")
  (let [intermediate (wrap-helper-level-2 x)]
    (println "Level 1: Intermediate value is" intermediate)
    (let [final (* intermediate 2)]
      (println "Level 1: Final value is" final)
      final)))

(deftest wrap-captures-stdout
  (testing "printed output is captured into logs at the trace depth"
    (let [resp (wrap/wrap plain-nested (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [[0 "--> bucket.wrap.wrap-output-test/plain-nested"]
              [1 "args: [5]"]
              [1 "Level 1: Begin nested processing"]
              [1 "Level 2: Starting with 5"]
              [1 "Level 3: Processing 5"]
              [1 "Level 2: Got value 15"]
              [1 "Level 1: Intermediate value is 25"]
              [1 "Level 1: Final value is 50"]
              [1 "returning: 50"]
              [0 "<-- bucket.wrap.wrap-output-test/plain-nested"]]
             (values+depths resp))))))

(deftest wrap-printed-output
  (testing "println, pr, print and printf, one entry per line"
    (let [printing (fn []
                     (println "Line 1")
                     (pr {:status "processing"})
                     (print "\nfirst part ")
                     (print "second part")
                     ;; %s, not %.1f: %f follows the JVM's locale (98,5 in German)
                     (printf "\n%d items, %s%% done\n" 42 98.5)
                     :done)]
      (is (= ["Line 1" "{:status \"processing\"}" "first part second part" "42 items, 98.5% done"]
             (outputs ((wrap/wrap printing)))))))
  (testing "blank lines are dropped"
    (is (= ["a" "b"]
           (outputs ((wrap/wrap (fn [] (println "a") (println "") (println "  ") (println "b"))))))))
  (testing "printed output is kept as f wrote it, secrets redacted, an :output entry of the call"
    (is (= [[:output "bucket.wrap.wrap-output-test/fn" "password=<redacted>"]]
           (->> (:logs ((wrap/wrap {:fn-name "bucket.wrap.wrap-output-test/fn"} (fn [] (println "password=secret123")))))
                (filter (fn [entry] (= :output (:kind entry))))
                (map (juxt :kind :fn :value))))))
  (testing "output is in the call's body, before f's own logs"
    (let [own-log (fn [] (println "printed") (bucket/grab :ok :logs (log/log [] "own" :level :warning)))
          resp ((wrap/wrap own-log))]
      (is (= [[1 :info "printed"] [1 :warning "own"]]
             (->> (:logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :level :value)))))))
  (testing "after an argument's logs, one level deeper"
    (let [resp (wrap/wrap (fn [_] (println "printed")) (bucket/grab 1 :logs [{:depth 4 :time 0 :level :info :value "pre"}]))]
      (is (= [[4 "pre"] [5 "printed"]]
             (->> (printed-logs resp)
                  (filter (fn [entry] (contains? #{:output nil} (:kind entry))))
                  (map (juxt :depth :value)))))))
  (testing ":capture-stdout? false leaves the output on the console"
    (is (= "out\n" (with-out-str ((wrap/wrap {:capture-stdout? false} (fn [] (println "out"))))))))
  (testing "output printed from future and pmap is captured, because they convey bindings"
    (let [from-other-threads (fn []
                               (doall (pmap (fn [x] (println "pmap" x)) [1]))
                               @(future (println "future")))]
      (is (= ["pmap 1" "future"]
             (outputs ((wrap/wrap from-other-threads)))))))
  (testing "*err* is not captured: it stays where it was"
    (let [err (java.io.StringWriter.)
          to-stderr (fn [] (binding [*out* *err*] (println "careful!")))
          resp (binding [*err* err] ((wrap/wrap to-stderr)))]
      (is (empty? (outputs resp)))
      (is (= "careful!\n" (str err))))))
