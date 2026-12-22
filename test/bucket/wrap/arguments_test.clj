(ns bucket.wrap.arguments-test
  "Tests of bucket.wrap.arguments, reading and checking the arguments of
   bucket.wrap's functions, one deftest per var: the standard calls first,
   then the edge cases."
  (:require [bucket :as bucket]
            [bucket.wrap.arguments :as arguments]
            [clojure.test :refer [deftest is testing]]))

(defn add [x y] (+ x y))

(deftest step-keys
  (testing "standard: step's options"
    (is (= #{:capture-stdout? :throw-if :record-fn :fn-name :unwrap-secrets?} arguments/step-keys))))

(deftest trace-keys
  (testing "standard: trace's options"
    (is (= #{:record-fn :fn-name :throw-if} arguments/trace-keys))))

(deftest wrap-keys
  (testing "standard: step's options, and how arguments are taken"
    (is (= (into arguments/step-keys #{:meta-fn :grab-if}) @#'arguments/wrap-keys))))

(deftest check-wrap-opts!
  (testing "standard: valid options are returned"
    (is (= {:fn-name "f" :grab-if any?} (arguments/check-wrap-opts! {:fn-name "f" :grab-if any?})))
    (is (nil? (arguments/check-wrap-opts! nil))))
  (testing "edge: unknown options suggest the right one"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: unknown option :fn-nam.*did you mean :fn-name"
                          (arguments/check-wrap-opts! {:fn-nam "f"}))))
  (testing "edge: values are checked"
    (is (thrown? clojure.lang.ExceptionInfo (arguments/check-wrap-opts! {:capture-stdout? "no"})))
    (is (thrown? clojure.lang.ExceptionInfo (arguments/check-wrap-opts! {:grab-if 3})))))

(deftest options-map?
  (let [options-map? @#'arguments/options-map?]
    (testing "standard: a map that isn't a bucket"
      (is (true? (options-map? {:fn-name "f"}))))
    (testing "edge: a bucket, a function, nil"
      (is (false? (options-map? (bucket/grab 1))))
      (is (false? (options-map? inc)))
      (is (false? (options-map? nil))))))

(deftest split-options
  (testing "standard: options given, or {} added"
    (is (= [{:a 1} inc 2] (arguments/split-options [{:a 1} inc 2])))
    (is (= [{} inc 2] (arguments/split-options [inc 2]))))
  (testing "edge: a leading bucket is not an options map"
    (let [b (bucket/grab 1)]
      (is (= [{} inc b] (arguments/split-options [inc b])))
      (is (= {} (first (arguments/split-options [b]))))))
  (testing "edge: no arguments"
    (is (= [{}] (arguments/split-options [])))))

(deftest check-wrappable!
  (testing "standard: a function passes"
    (is (nil? (arguments/check-wrappable! {} inc))))
  (testing "edge: anything else throws, naming what was given"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function, got java.lang.Long"
                          (arguments/check-wrappable! {} 3)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function after the options map"
                          (arguments/check-wrappable! {:fn-name "f"} 3)))))

(deftest check-ns-target!
  (testing "standard: a symbol passes"
    (is (nil? (arguments/check-ns-target! 'clojure.string))))
  (testing "edge: a keyword or a string throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap-ns: expected a namespace name \(a symbol\), got clojure.lang.Keyword"
                          (arguments/check-ns-target! :clojure.string)))
    (is (thrown? clojure.lang.ExceptionInfo (arguments/check-ns-target! "clojure.string")))))

(deftest var-fn-name
  (testing "standard: namespace/name"
    (is (= "bucket.wrap.arguments-test/add" (arguments/var-fn-name #'add)))))

(deftest fill-keys
  (testing "standard: fill's options"
    (is (= #{:capture-stdout? :name :meta :record-fn :stream-fn :throw-if} @#'arguments/fill-keys))))

(deftest options-first?
  (let [options-first? @#'arguments/options-first?]
    (testing "standard: a map comes first only as options"
      (is (true? (options-first? {:name "x"}))))
    (testing "edge: nil counts as no options; a function is f"
      (is (true? (options-first? nil)))
      (is (false? (options-first? inc))))))

(deftest split-fill-args
  (testing "standard: [opts f args]"
    (is (= [{} inc [1 2]] (arguments/split-fill-args [inc 1 2])))
    (is (= [{:name "x"} inc [1]] (arguments/split-fill-args [{:name "x"} inc 1]))))
  (testing "edge: nil options, and no arguments"
    (is (= [{} inc []] (arguments/split-fill-args [nil inc])))
    (is (= [{} inc []] (arguments/split-fill-args [inc])))))

(deftest callable?
  (let [callable? @#'arguments/callable?]
    (testing "standard: a function, or a var holding one"
      (is (true? (callable? inc)))
      (is (true? (callable? #'clojure.core/inc))))
    (testing "edge: a map or keyword, though they are IFns; nil"
      (is (false? (callable? {:a 1})))
      (is (false? (callable? :k)))
      (is (false? (callable? nil))))))

(deftest check-callable!
  (testing "standard: a function or var passes"
    (is (nil? (arguments/check-callable! inc))))
  (testing "edge: the result of a call instead of the function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: expected a function to call, e.g. \(fill f x\).*got java.lang.Long"
                          (arguments/check-callable! 3))))
  (testing "edge: a map says it comes first only as options"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"\(a map comes first only as options\)"
                          (arguments/check-callable! {:total 6})))))

(deftest check-meta-map!
  (let [check-meta-map! @#'arguments/check-meta-map!]
    (testing "standard: a map passes"
      (is (nil? (check-meta-map! "fill" {:a 1}))))
    (testing "edge: a strategy keyword throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :meta must be a map, the meta of the new bucket, got clojure.lang.Keyword"
                            (check-meta-map! "fill" :merge))))))

(deftest check-stream-fn!
  (let [check-stream-fn! @#'arguments/check-stream-fn!]
    (testing "standard: a function passes"
      (is (nil? (check-stream-fn! "fill" println))))
    (testing "edge: anything else throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :stream-fn must be a function of each log entry, e.g. \(fn \[entry\] ...\), got clojure.lang.Keyword"
                            (check-stream-fn! "fill" :print))))))

(deftest check-fill-opts!
  (testing "standard: valid options are returned"
    (is (= {:name "job" :meta {:a 1}} (arguments/check-fill-opts! {:name "job" :meta {:a 1}}))))
  (testing "edge: unknown options and a :meta that isn't a map throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :capture-stdout\?"
                          (arguments/check-fill-opts! {:capture-stdot? false})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :meta must be a map"
                          (arguments/check-fill-opts! {:meta :merge})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fill: :stream-fn must be a function"
                          (arguments/check-fill-opts! {:stream-fn "print"})))))

(deftest check-thunk!
  (testing "standard: a function passes"
    (is (nil? (arguments/check-thunk! "with-tracing" (fn [] 1)))))
  (testing "edge: a value throws, naming the operation"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"with-tracing: expected a function of no arguments, e.g. \(with-tracing \(fn \[\] \.\.\.\)\), got java.lang.Long"
                          (arguments/check-thunk! "with-tracing" 3)))))
