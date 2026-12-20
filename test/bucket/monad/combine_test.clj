(ns bucket.monad.combine-test
  "Helpers in bucket.monad.combine."
  (:require [bucket :as bucket]
            [bucket.monad.combine :as combine]
            [bucket.core.type :as type]
            [clojure.test :refer [deftest is]]))

(deftest apply-to-values
  (let [apply-to-values @#'combine/apply-to-values
        call (type/make "t" {:value [1 2] :logs [] :errors [] :meta {}})]
    (is (= 3 (:value (apply-to-values + call :merge))) "a plain value becomes :value")
    (is (= :x (:value (apply-to-values (fn [_ _] (bucket/grab :x)) call :merge)))
        "a returned bucket is absorbed")))

