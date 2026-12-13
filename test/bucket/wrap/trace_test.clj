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

(use-fixtures :each (fn [t] (try (t) (finally (trace/unfunnel!)))))

(defn- lines [b] (mapv (juxt :depth :value) (:logs b)))

(deftest funneled-functions-keep-their-contract
  (bucket/funnel! #'total #'report)
  (testing "outside fill, nothing changes"
    (is (= "total=6" (report [1 2 3])))
    (is (= 6 (total [1 2 3]))))
  (testing "inside fill, the calls are recorded and the value is the function's"
    (let [b (bucket/fill (fn [] (report [1 2 3])))]
      (is (bucket/bucket? b))
      (is (= "total=6" (:value b)))
      (is (= [[0 "--> bucket.wrap.trace-test/report"]
              [1 "args: [[1 2 3]]"]
              [1 "--> bucket.wrap.trace-test/total"]
              [2 "args: [[1 2 3]]"]
              [2 "returning: 6"]
              [1 "<-- bucket.wrap.trace-test/total (bucket.wrap.trace-test/report)"]
              [1 "returning: \"total=6\""]
              [0 "<-- bucket.wrap.trace-test/report"]]
             (lines b))))))

(deftest recursion-through-the-var-is-traced
  (bucket/funnel! #'fact)
  (let [b (bucket/fill (fn [] (fact 3)))]
    (is (= 6 (:value b)))
    (is (= [0 1 2] (distinct (map first (filter (fn [x] (str/starts-with? (second x) "-->")) (lines b))))))))

(deftest exceptions
  (bucket/funnel! #'risky #'safe)
  (testing "an exception caught by the code itself behaves as before, and the trace shows it"
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= 0 (:value b)))
      (is (not (bucket/failed? b)))
      (is (some #{[2 "threw ExceptionInfo: negative"]} (lines b)))
      (is (some #{[1 "<-- bucket.wrap.trace-test/risky (bucket.wrap.trace-test/safe, threw)"]} (lines b))
          "the <-- line is at the call's depth; what was thrown is in its body")
      (is (some #{[1 "returning: 0"]} (lines b)))))
  (testing "an exception that escapes the body becomes the bucket's error, recorded once"
    (let [b (bucket/fill (fn [] (risky -1)))]
      (is (bucket/failed? b))
      (is (= "negative" (:message (first (:errors b)))))
      (is (= 1 (count (filter (fn [x] (str/starts-with? (second x) "threw")) (lines b)))))))
  (testing "outside fill the exception is thrown as usual"
    (is (thrown? clojure.lang.ExceptionInfo (risky -1)))))

(deftest output-and-threads
  (bucket/funnel! #'chatty #'total #'parallel)
  (testing "printed output is captured at the caller's depth"
    (let [b (bucket/fill (fn [] (chatty 1) (println "done")))]
      (is (some #{[1 "working on 1"]} (lines b)))
      (is (some #{[0 "done"]} (lines b)))))
  (testing "calls made through pmap and future are recorded"
    (let [b (bucket/fill (fn [] (parallel [[1 2] [3]]) @(future (total [4]))))]
      (is (= 3 (count (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))
  (testing "a raw thread isn't traced, but still works"
    (let [p (promise)
          b (bucket/fill (fn [] (doto (Thread. (fn [] (deliver p (total [5])))) .start .join) @p))]
      (is (= 5 (:value b)))
      (is (empty? (filter #{"--> bucket.wrap.trace-test/total"} (map second (lines b))))))))

(deftest options
  (bucket/funnel! #'total #'login)
  (testing "limits, secrets and stdout capture can be configured"
    (let [b (bucket/fill {:args-limits {:max-items 2} :log-return? false :name "job"}
                           (fn [] (total (vec (range 10)))))]
      (is (= "job" (:name b)))
      (is (some #{[1 "args: [[0 1 ...+8]]"]} (lines b)))
      (is (not-any? (fn [x] (str/starts-with? (second x) "returning")) (lines b))))
    (let [b (bucket/fill {:secret-keys #{:pw} :check-secrets? false} (fn [] (login {:user "ann" :pw "x"})))]
      (is (some #{[1 "args: [{:user \"ann\", :pw <redacted>}]"]} (lines b)))))
  (testing "unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :log-limits"
                          (bucket/fill {:log-limit {}} (fn [] 1)))))
  (testing "passing a call's result instead of the function throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call, e.g. \(fill f x\)"
                          (bucket/fill (+ 1 2))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got clojure.lang.PersistentArrayMap \(a map comes first only as options\)"
                          (bucket/fill {:name "x"} {:total 6})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call.*got java.lang.String"
                          (bucket/fill (report [1 2 3]))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-funnels: expected a function"
                          (bucket/with-funnels [#'total] (+ 1 2))))))

(deftest funneling
  (testing "namespaces, idempotence and undo"
    (let [added (bucket/funnel! 'bucket.wrap.trace-test)]
      (is (some #{#'total} added))
      (is (not (some #{#'a-macro} added)) "macros are skipped")
      (is (= [] (bucket/funnel! #'total)) "already funneled")
      (is (contains? (trace/funneled-vars) #'fact))
      (bucket/unfunnel!)
      (is (empty? (trace/funneled-vars)))
      (is (= 6 (total [1 2 3])))))
  (testing "with-funnels restores only what it added"
    (bucket/funnel! #'report)
    (let [b (bucket/with-funnels [#'total #'report]
              (fn [] (bucket/fill (fn [] (report [1])))))]
      (is (= 8 (count (:logs b)))))
    (is (= #{#'report} (trace/funneled-vars))))
  (testing "things that can't be funneled"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be funneled"
                          (bucket/funnel! #'a-macro)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't funnel bucket"
                          (bucket/funnel! 'bucket)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be funneled"
                          (bucket/funnel! #'clojure.core/map)))))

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

(deftest funneled-functions-keep-their-name
  (bucket/funnel! #'total)
  (is (= "bucket.wrap.trace-test/total" (format/fn-name total))
      "wrap and the <-- lines name a funneled function after its var"))

(deftest fill-calls-a-function-with-its-arguments
  (bucket/funnel! #'total #'report)
  (testing "f and args, like apply"
    (let [b (bucket/fill report [1 2 3])]
      (is (= "total=6" (:value b)))
      (is (= [0 "--> bucket.wrap.trace-test/report"] (first (lines b))))))
  (testing "options first, then f and args"
    (let [b (bucket/fill {:name "job" :log-return? false} total [1 2])]
      (is (= ["job" 3] [(:name b) (:value b)]))))
  (testing "nil options are no options"
    (is (= 3 (:value (bucket/fill nil total [1 2])))))
  (testing ":meta is the new bucket's meta"
    (is (= {:source :legacy} (:meta (bucket/fill {:meta {:source :legacy}} total [1 2])))))
  (testing "a var can be filled"
    (is (= 3 (:value (bucket/fill #'total [1 2])))))
  (testing "a thunk is the zero-argument case"
    (is (= "total=6" (:value (bucket/fill (fn [] (report [1 2 3])))))))
  (testing "(partial fill f) is a step"
    (let [step (partial bucket/fill total)]
      (is (= 3 (:value (bucket/pass (bucket/grab [1 2]) step))))
      (is (= [3 7] (:value (bucket/gather-with step [[1 2] [3 4]]))))
      (is (= 4 (:value ((bucket/brigade step (fn [n] (bucket/grab (inc n)))) [1 2]))))))
  (testing "an exception from f becomes the bucket's error"
    (is (bucket/failed? (bucket/fill risky -1)))))

(deftest check-meta-map!
  (let [check-meta-map! @#'trace/check-meta-map!]
    (is (nil? (check-meta-map! {})))
    (is (nil? (check-meta-map! {:meta {:a 1}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :meta must be a map"
                          (check-meta-map! {:meta :merge})))))

(deftest callable?
  (is (true? (@#'trace/callable? inc)))
  (is (true? (@#'trace/callable? #'total)))
  (is (false? (@#'trace/callable? {:a 1})))
  (is (false? (@#'trace/callable? :k)))
  (is (false? (@#'trace/callable? nil))))

(deftest options-first?
  (is (true? (@#'trace/options-first? {:name "x"})))
  (is (true? (@#'trace/options-first? nil)))
  (is (false? (@#'trace/options-first? inc))))

(deftest split-fill-args
  (is (= [{} inc [1 2]] (@#'trace/split-fill-args [inc 1 2])))
  (is (= [{:name "x"} inc [1]] (@#'trace/split-fill-args [{:name "x"} inc 1])))
  (is (= [{} inc []] (@#'trace/split-fill-args [nil inc])))
  (is (= [{} inc []] (@#'trace/split-fill-args [inc]))))

(deftest interned-vars-of
  (let [interned-vars-of @#'trace/interned-vars-of
        vars (set (interned-vars-of 'bucket.wrap.trace-test))]
    (is (contains? vars #'bucket.wrap.trace-test/total))
    (is (= vars (set (interned-vars-of (the-ns 'bucket.wrap.trace-test))))
        "a symbol and a namespace object name the same namespace")))

(deftest restorable-vars
  (let [restorable-vars @#'trace/restorable-vars]
    (is (= [#'bucket.wrap.trace-test/total] (restorable-vars #'bucket.wrap.trace-test/total)))
    (is (contains? (set (restorable-vars 'bucket.wrap.trace-test)) #'bucket.wrap.trace-test/report))))

(deftest calls-are-marked
  (bucket/funnel! #'risky #'safe)
  (testing "the --> and <-- entries of funneled calls carry a :call marker; a throw says what"
    (let [b (bucket/fill (fn [] (safe -1)))]
      (is (= [{:event :enter :fn "bucket.wrap.trace-test/safe"}
              {:event :enter :fn "bucket.wrap.trace-test/risky"}
              {:event :exit :fn "bucket.wrap.trace-test/risky" :error "ExceptionInfo: negative"}
              {:event :exit :fn "bucket.wrap.trace-test/safe"}]
             (keep :call (:logs b)))))))

(deftest throw-text
  (is (= "ExceptionInfo: negative" (@#'trace/throw-text (ex-info "negative" {}))))
  (is (= "IllegalStateException" (@#'trace/throw-text (IllegalStateException.)))))

(deftest record-call!
  (let [trace {:logs (atom [])}]
    (@#'trace/record-call! trace 4 "--> f" {:event :enter :fn "f"})
    (is (= [[4 :info "--> f" {:event :enter :fn "f"}]]
           (map (juxt :depth :level :value :call) @(:logs trace))))))

(deftest render-args
  (is (= "args: [1 {:pw <redacted>}]"
         (@#'trace/render-args [1 {:pw "p"}] {:secret-keys [:pw]})))
  (is (= "args: [(0 1 ...+8)]"
         (@#'trace/render-args [(range 10)] {:args-limits {:max-items 2}}))))

(deftest render-return
  (is (= "returning: {:pw <redacted>}"
         (@#'trace/render-return {:pw "p"} {:secret-keys [:pw]})))
  (is (re-find #"\n {12}\S"
               (@#'trace/render-return (zipmap (range 12) (repeat "a value of some length")) {}))))
