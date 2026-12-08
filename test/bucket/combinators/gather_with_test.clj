(ns bucket.combinators.gather-with-test
  "Bucket/gather-with - call a step on each item, then gather the results."
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(deftest gather-with-success
  (testing "double numbers"
    (let [result (bucket/gather-with (fn [x] (bucket/grab (* x 2))) [1 2 3 4 5])]
      (is (= {:id (:id result) :meta {} :value [2 4 6 8 10] :errors [] :logs []} result))))

  (testing "logs from each call are gathered, tagged with the call's bucket"
    (let [log-for (fn [s] {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :debug :value (str "Do " s)})
          result (bucket/gather-with (fn [s] (bucket/grab (str s "!") :logs [(log-for s)])) ["a" "b"])]
      (is (= ["a!" "b!"] (:value result)))
      (is (= ["Do a" "Do b"] (map :value (:logs result))))
      (is (every? string? (map :bucket (:logs result))))
      (is (apply not= (map :bucket (:logs result)))))))

(deftest gather-with-errors
  (testing "every failing item contributes its errors"
    (let [ensure-positive (fn [n] (if (pos? n)
                                    (bucket/grab n)
                                    (bucket/grab nil :errors [(str n " must be positive")])))
          result (bucket/gather-with ensure-positive [1 0 3 -1])]
      (is (bucket/failed? result))
      (is (= ["0 must be positive" "-1 must be positive"] (map :message (:errors result))))))

  (testing "a step that throws or forgets to grab fails only that item"
    (let [step (fn [x] (case x 1 (bucket/grab :ok) 2 (throw (ex-info "kaboom" {})) 3 :plain))
          result (bucket/gather-with step [1 2 3])]
      (is (= [:ok nil nil] (:value result)))
      (is (= "kaboom" (:message (first (:errors result)))))
      (is (re-find #"must return a bucket" (:message (second (:errors result))))))))

(deftest gather-with-options
  (testing "meta is merged by default and accepts strategies"
    (let [step (fn [x] (bucket/grab (* x 2) :meta {:last-input x}))]
      (is (= {:last-input 3} (:meta (bucket/gather-with step [1 2 3]))))
      (is (= {:last-input 1} (:meta (bucket/gather-with step [1 2 3] :meta :take-first))))))
  (testing "unknown options throw"
    (is (thrown? clojure.lang.ExceptionInfo (bucket/gather-with bucket/grab [1] :log :none)))))
