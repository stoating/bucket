(ns bucket.wrap.trace-test
  (:require [bucket :as bucket]
            [util.format :as format]
            [bucket.wrap.trace :as trace]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(defn total [xs] (reduce + xs))
(defn report [xs] (str "total=" (total xs)))
(defn fact [n] (if (<= n 1) 1 (* n (fact (dec n)))))
(defn risky [x] (if (neg? x) (throw (ex-info "negative" {:x x})) x))
(defn safe [x] (try (risky x) (catch Exception _ 0)))
(defn chatty [x] (println "working on" x) x)
(defn parallel [xss] (doall (pmap total xss)))
(defn login [cfg] (:user cfg))
(defmacro a-macro [x] x)

(use-fixtures :each (fn [t] (try (t) (finally (trace/unstrument!)))))

(defn- lines [b] (mapv (juxt :indent :value) (:logs b)))

(deftest instrumented-functions-keep-their-contract
  (bucket/instrument! #'total #'report)
  (testing "outside traced, nothing changes"
    (is (= "total=6" (report [1 2 3])))
    (is (= 6 (total [1 2 3]))))
  (testing "inside traced, the calls are recorded and the value is the body's"
    (let [b (bucket/traced (fn [] (report [1 2 3])))]
      (is (bucket/bucket? b))
      (is (= "total=6" (:value b)))
      (is (= [[0 "--> bucket.wrap.trace-test/report"]
              [4 "args: [[1 2 3]]"]
              [4 "--> bucket.wrap.trace-test/total"]
              [8 "args: [[1 2 3]]"]
              [8 "returning: 6"]
              [4 "<-- bucket.wrap.trace-test/total (bucket.wrap.trace-test/report)"]
              [4 "returning: \"total=6\""]
              [0 "<-- bucket.wrap.trace-test/report"]]
             (lines b))))))

(deftest recursion-through-the-var-is-traced
  (bucket/instrument! #'fact)
  (let [b (bucket/traced (fn [] (fact 3)))]
    (is (= 6 (:value b)))
    (is (= [0 4 8] (distinct (map first (filter (fn [x] (str/starts-with? (second x) "-->")) (lines b))))))))

(deftest exceptions
  (bucket/instrument! #'risky #'safe)
  (testing "an exception caught by the code itself behaves as before, and the trace shows it"
    (let [b (bucket/traced (fn [] (safe -1)))]
      (is (= 0 (:value b)))
      (is (not (bucket/failed? b)))
      (is (some #{[8 "threw ExceptionInfo: negative"]} (lines b)))
      (is (some #{[4 "<-- bucket.wrap.trace-test/risky (bucket.wrap.trace-test/safe, threw)"]} (lines b))
          "the <-- line is at the call's indent; what was thrown is in its body")
      (is (some #{[4 "returning: 0"]} (lines b)))))
  (testing "an exception that escapes the body becomes the bucket's error, recorded once"
    (let [b (bucket/traced (fn [] (risky -1)))]
      (is (bucket/failed? b))
      (is (= "negative" (:message (first (:errors b)))))
      (is (= 1 (count (filter (fn [x] (str/starts-with? (second x) "threw")) (lines b)))))))
  (testing "outside traced the exception is thrown as usual"
    (is (thrown? clojure.lang.ExceptionInfo (risky -1)))))

(deftest output-and-threads
  (bucket/instrument! #'chatty #'total #'parallel)
  (testing "printed output is captured at the caller's indent"
    (let [b (bucket/traced (fn [] (chatty 1) (println "done")))]
      (is (some #{[4 "working on 1"]} (lines b)))
      (is (some #{[0 "done"]} (lines b)))))
  (testing "calls made through pmap and future are recorded"
    (let [b (bucket/traced (fn [] (parallel [[1 2] [3]]) @(future (total [4]))))]
      (is (= 3 (count (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))
  (testing "a raw thread isn't traced, but still works"
    (let [p (promise)
          b (bucket/traced (fn [] (doto (Thread. (fn [] (deliver p (total [5])))) .start .join) @p))]
      (is (= 5 (:value b)))
      (is (empty? (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))

(deftest options
  (bucket/instrument! #'total #'login)
  (testing "limits, secrets and stdout capture can be configured"
    (let [b (bucket/traced {:args-limits {:max-items 2} :log-return? false :name "job"}
                           (fn [] (total (vec (range 10)))))]
      (is (= "job" (:name b)))
      (is (some #{[4 "args: [[0 1 ...+8]]"]} (lines b)))
      (is (not-any? (fn [x] (str/starts-with? (second x) "returning")) (lines b))))
    (let [b (bucket/traced {:secret-keys #{:pw} :check-secrets false} (fn [] (login {:user "ann" :pw "x"})))]
      (is (some #{[4 "args: [{:user \"ann\", :pw <redacted>}]"]} (lines b)))))
  (testing "unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :log-limits"
                          (bucket/traced {:log-limit {}} (fn [] 1)))))
  (testing "passing code instead of a function throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"traced: expected a function of no arguments"
                          (bucket/traced (+ 1 2))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-instrumented: expected a function"
                          (bucket/with-instrumented [#'total] (+ 1 2))))))

(deftest instrumenting
  (testing "namespaces, idempotence and undo"
    (let [added (bucket/instrument! 'bucket.wrap.trace-test)]
      (is (some #{#'total} added))
      (is (not (some #{#'a-macro} added)) "macros are skipped")
      (is (= [] (bucket/instrument! #'total)) "already instrumented")
      (is (contains? (trace/instrumented-vars) #'fact))
      (bucket/unstrument!)
      (is (empty? (trace/instrumented-vars)))
      (is (= 6 (total [1 2 3])))))
  (testing "with-instrumented restores only what it added"
    (bucket/instrument! #'report)
    (let [b (bucket/with-instrumented [#'total #'report]
              (fn [] (bucket/traced (fn [] (report [1])))))]
      (is (= 8 (count (:logs b)))))
    (is (= #{#'report} (trace/instrumented-vars))))
  (testing "things that can't be instrumented"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be instrumented"
                          (bucket/instrument! #'a-macro)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't instrument bucket"
                          (bucket/instrument! 'bucket)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be instrumented"
                          (bucket/instrument! #'clojure.core/map)))))

(deftest written-text
  (let [written-text @#'trace/written-text]
    (is (= "a" (written-text (int \a))) "a char code")
    (is (= "abc" (written-text "abc")))
    (is (= "abc" (written-text (char-array "abc"))))
    (is (= "bc" (written-text "abcd" 1 2)) "a slice of a string")
    (is (= "bc" (written-text (char-array "abcd") 1 2)) "a slice of a char array")))

(deftest first-sighting!
  (let [first-sighting! @#'trace/first-sighting!
        trace {:seen (atom #{})}
        t (Exception. "x")]
    (is (true? (first-sighting! trace t)))
    (is (false? (first-sighting! trace t)) "the same throwable is reported once")))

(deftest instrumented-functions-keep-their-name
  (bucket/instrument! #'total)
  (is (= "bucket.wrap.trace-test/total" (format/fn-name total))
      "wrap and the <-- lines name an instrumented function after its var"))
