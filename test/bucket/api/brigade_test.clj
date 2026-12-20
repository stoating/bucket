(ns bucket.api.brigade-test
  "bucket/brigade - lining steps up into one step."
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]])
  (:import [java.time Instant]))

(deftest brigade-basic-composition
  (testing "brigade composes bucket functions sequentially"
    (let [add5 (fn [x] (bucket/grab (+ x 5)))
          mul2 (fn [x] (bucket/grab (* x 2)))
          pipeline (bucket/brigade add5 mul2)
          input-val 3
          intermediate (add5 input-val)
          result (pipeline input-val)]
      (is (not= (:id intermediate) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value 16
              :errors []
              :logs []}
             result)
          "brigade pipes result through composed functions with unique IDs"))))

(deftest brigade-log-accumulation
  (testing "brigade accumulates logs from all functions"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "Step2"}
          add-one-with-log (fn [x] (bucket/grab (+ x 1) :logs [l1]))
          triple-with-log (fn [x] (bucket/grab (* x 3) :logs [l2]))
          pipeline (bucket/brigade add-one-with-log triple-with-log)
          input-val 2
          intermediate (add-one-with-log input-val)
          result (pipeline input-val)]
      (is (not= (:id intermediate) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value 9
              :errors []
              :logs [l1 l2]}
             result)
          "brigade accumulates logs from each step in the pipeline"))))

(deftest brigade-error-short-circuit
  (testing "brigade short-circuits on error"
    (let [fail (fn [_] (bucket/grab nil :errors [{:message "fail"}]))
          next (fn [x] (bucket/grab (inc x)))
          pipeline (bucket/brigade fail next)
          err (fail :any)
          result (update (pipeline :any) :logs (fn [x] (vec (remove (fn [e] (= :warning (:level e))) x))))]
      (is (= 1 (count (:logs (pipeline :any)))) "the skipped step is logged")
      (is (not= (:id err) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "fail"}]
              :logs []}
             result)
          "brigade stops at first error without executing remaining functions"))))

(deftest brigade-metadata-behavior
  (testing "brigade preserves metadata from first function in pipeline"
    (let [add5-with-meta (fn [x] (bucket/grab (+ x 5) :meta {:step :add :value 5}))
          mul2-with-meta (fn [x] (bucket/grab (* x 2) :meta {:step :multiply :value 2}))
          pipeline (bucket/brigade add5-with-meta mul2-with-meta)
          result (pipeline 3)]
      (is (= 16
             (:value result)))
      (is (= {:step :multiply :value 2}
             (:meta result))
          "brigade merges meta; the later step wins on conflicting keys")))

  (testing "brigade metadata behavior with multiple steps"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "Step2"}
          step1 (fn [x] (bucket/grab (+ x 1) :logs [l1] :meta {:stage :first :input x}))
          step2 (fn [x] (bucket/grab (* x 3) :logs [l2] :meta {:stage :second :factor 3}))
          pipeline (bucket/brigade step1 step2)
          result (pipeline 2)]
      (is (= 9
             (:value result)))
      (is (= [l1 l2]
             (:logs result))
          "logs are accumulated")
      (is (= {:stage :second :input 2 :factor 3}
             (:meta result))
          "meta from both steps is merged"))))

(deftest brigade-many-steps
  (testing "any number of steps run in order, passing the bucket along"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "fetched"}
          fetch (fn [id] (bucket/grab {:id id} :logs [l1]))
          price (fn [order] (bucket/grab (assoc order :subtotal 10)))
          tax (fn [order] (bucket/grab (assoc order :total 12) :meta {:tax-rate 0.2}))
          checkout (bucket/brigade fetch price tax)
          result (checkout 7)]
      (is (= {:id 7 :subtotal 10 :total 12} (:value result)))
      (is (= [l1] (:logs result)))
      (is (= {:tax-rate 0.2} (:meta result)))))

  (testing "a failure in the middle skips the rest, logging each skip"
    (let [ran (atom [])
          step-a (fn [x] (swap! ran conj :a) (bucket/grab x))
          step-b (fn [_] (swap! ran conj :b) (bucket/grab nil :errors ["no stock"]))
          step-c (fn [x] (swap! ran conj :c) (bucket/grab x))
          step-d (fn [x] (swap! ran conj :d) (bucket/grab x))
          result ((bucket/brigade step-a step-b step-c step-d) 1)]
      (is (= [:a :b] @ran))
      (is (bucket/failed? result))
      (is (= 2 (count (filter (fn [entry] (= :warning (:level entry))) (:logs result))))))))

(deftest brigade-single-step
  (testing "one step is allowed, and is protected like any other"
    (is (= 2 (:value ((bucket/brigade (fn [x] (bucket/grab (inc x)))) 1))))
    (is (bucket/failed? ((bucket/brigade (fn [_] (throw (ex-info "boom" {})))) 1)))
    (is (re-find #"brigade: .* returned java.lang.Long, not a bucket"
                 (-> ((bucket/brigade (fn [x] (* 2 x))) 1)
                     :errors
                     first
                     :message)))))

(deftest brigade-is-a-step
  (let [add1 (fn [x] (bucket/grab (inc x)))
        double-it (fn [x] (bucket/grab (* 2 x)))
        both (bucket/brigade add1 double-it)]
    (testing "brigades nest"
      (is (= 5 (:value ((bucket/brigade both add1) 1)))))
    (testing "a brigade can be passed and gathered over"
      (is (= 4 (:value (bucket/pass (bucket/grab 1) both))))
      (is (= [4 6] (:value (bucket/gather-with both [1 2])))))))

(deftest brigade-checks-its-steps
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: step 2 is not a function"
                        (misusing (fn [] (bucket/brigade (fn [x] (bucket/grab x)) 42))))))
