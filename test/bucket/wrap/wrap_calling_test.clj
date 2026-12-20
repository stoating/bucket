(ns bucket.wrap.wrap-calling-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed printed-logs]]))

(defn add [x y] (+ x y))

(defn add-one [x] (+ x 1))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(deftest wrap-calls-with-multiple-buckets
  (testing "(wrap f b1 b2) applies f to the unwrapped values"
    (let [resp (wrap/wrap add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= [] (:errors resp)))
      (is (= [[0 "--> bucket.wrap.wrap-calling-test/add"]
              [1 "args: [1 2]"]
              [1 "returning: 3"]
              [0 "<-- bucket.wrap.wrap-calling-test/add"]]
             (values+depths resp)))
      (is (= 0 (entry/next-depth (:logs resp))) "after the call, back at its depth"))))

(deftest wrap-returns-fn-without-buckets
  (testing "(wrap f) and (wrap opts f) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          named (wrap/wrap {:fn-name "plus"} add)]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= "plus" (:fn (first (:logs (named (bucket/grab 3) (bucket/grab 4))))))))))

(deftest wrap-with-opts-and-buckets
  (testing "(wrap opts f b1 b2) calls immediately with options"
    (let [resp (wrap/wrap {:fn-name "plus"} add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> plus" "args: [1 2]" "returning: 3" "<-- plus"]
             (printed resp))))))

(deftest wrap-single-and-zero-args
  (testing "unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (second (printed resp)))))))

(deftest wrap-rejects-plain-values
  (testing "with a :grab-if that accepts nothing, non-bucket arguments raise a helpful error"
    (let [e (try (wrap/wrap {:grab-if (constantly false)} add (bucket/grab 1) 2) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= 1 (:index (ex-data e))))
      (is (str/includes? (ex-message e) "bucket/grab"))
      (is (str/includes? (ex-message e) "or pass a :grab-if that accepts them")))))

(deftest wrap-uses-fn-name-metadata
  (testing ":name metadata overrides the class-derived name"
    (let [resp (wrap/wrap (with-meta add {:name 'plus}) (bucket/grab 1) (bucket/grab 2))]
      (is (= "plus" (:fn (first (:logs resp))))))))

(defn- traced-name [f & args]
  (:fn (first (:logs (apply wrap/wrap f args)))))

(deftest wrap-names-functions
  (testing "clojure.core's functions, named from their compiled class"
    (is (= "clojure.core//" (traced-name / 1 2)))
    (is (= "clojure.core/inc" (traced-name inc 1)))
    (is (= "clojure.core/<=" (traced-name <= 1 2)))
    (is (= "clojure.core/comp/fn" (traced-name (comp inc inc) 1)))
    (is (= "clojure.core/partial/fn" (traced-name (partial + 1) 1))))
  (testing "a function defined here (method values and local fns: see wrap-jvm-test)"
    (is (= "bucket.wrap.wrap-calling-test/add-one" (traced-name add-one 1))))
  (testing ":fn-name overrides it, in trace lines and skip warnings"
    (is (= "abs" (traced-name {:fn-name "abs"} Math/abs -1)))
    (let [failed (bucket/fail (bucket/grab 1) "boom")]
      (is (= "skipped wrap abs: the bucket has 1 error"
             (:value (last (:logs (wrap/wrap {:fn-name "abs"} Math/abs failed))))))
      (is (= "skipped bucketize abs: the bucket has 1 error"
             (:value (last (:logs ((bucket/bucketize Math/abs :fn-name "abs") failed)))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":fn-name must be a non-blank string"
                          (misusing (fn [] (wrap/wrap {:fn-name :abs} Math/abs -1)))))))

(deftest wrap-grab-if
  (testing "the default grabs plain values; buckets pass through"
    (let [b4 (bucket/grab 4 :meta {:from :b4} :logs (log/log [] "four"))
          resp (wrap/wrap / 10 b4)]
      (is (= 5/2 (:value resp)))
      (is (= {:from :b4} (:meta resp)))
      (is (= ["four" "args: [10 4]" "returning: 5/2"]
             (remove (fn [x] (re-find #"^(-->|<--)" x)) (printed resp))))))
  (testing "a reusable function that takes plain values"
    (let [safe-div (wrap/wrap /)]
      (is (= 5/2 (:value (safe-div 10 4))))
      (is (= "Divide by zero" (:message (first (:errors (safe-div 1 0))))))))
  (testing "a map argument is an argument, never options"
    (is (= 1 (:value (wrap/wrap count {:a 1}))))
    (is (= 1 (:value (wrap/wrap {} {:a 1} :a))) "a map as the function needs options in front"))
  (testing "buckets keep their identity"
    (let [b (bucket/grab 1 :name "n")]
      (is (= [(:id b) "n" 2] ((juxt :id :name :value) (wrap/wrap inc b))))))
  (testing "a failed bucket argument still short-circuits"
    (is (bucket/failed? (wrap/wrap inc (bucket/grab nil :errors ["x"])))))
  (testing "(constantly false) requires buckets"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 1 is not a bucket"
                          (wrap/wrap {:grab-if (constantly false)} inc 1)))
    (is (= 2 (:value (wrap/wrap {:grab-if (constantly false)} inc (bucket/grab 1))))))
  (testing "only the arguments it accepts are grabbed; any other plain value is refused"
    (is (= [nil] (:value (wrap/wrap {:grab-if nil?} vector nil))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 2 is not a bucket"
                          (wrap/wrap {:grab-if nil?} vector nil 1))))
  (testing "(constantly true) grabs buckets too, so f sees the bucket itself"
    (let [b (bucket/grab 1 :name "n")
          resp (wrap/wrap {:grab-if (constantly true)} (juxt :name :value) b)]
      (is (= ["n" 1] (:value resp)))
      (is (not= (:id b) (:id resp)))))
  (testing "a :grab-if that isn't a function, and missing functions, throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :grab-if must be a function of an argument, such as nil\?, got clojure.lang.Keyword"
                          (wrap/wrap {:grab-if :sometimes} inc 1)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function after the options map"
                          (wrap/wrap {:fn-name "f"} 1 2)))))
