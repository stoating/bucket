(ns bucket.monad.check-test
  "Helpers in bucket.monad.check."
  (:require [bucket.monad.check :as check]
            [clojure.test :refer [deftest is]]))

(deftest not-a-function-error
  (let [error (@#'check/not-a-function-error ":explain" "why")]
    (is (= "check: :explain must be a function of the value, got java.lang.String" (ex-message error)))
    (is (= {:fn "check"} (ex-data error)))))

(deftest rejection
  (let [rejection @#'check/rejection]
    (is (= {:kind :invalid :message "check failed: clojure.core/pos?"} (rejection pos? -1 {})))
    (is (= {:kind :invalid :message "negative"} (rejection pos? -1 {:message "negative"})))
    (is (= {:kind :invalid :message "check failed: clojure.core/pos?" :data {:got -1}}
           (rejection pos? -1 {:explain (fn [n] {:got n})})))))

(deftest check-value
  (let [check-value @#'check/check-value]
    (is (nil? (check-value pos? 1 {})))
    (is (= :invalid (:kind (check-value pos? -1 {}))))))
