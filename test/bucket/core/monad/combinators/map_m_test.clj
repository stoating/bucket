(ns bucket.core.monad.combinators.map-m-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.core.type :as type]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

(defn- untag [entries] (mapv (fn [x] (dissoc x :bucket)) entries))

(def l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "x"})

(deftest map-m-success
  (testing "function applied to each element, logs gathered"
    (let [res (monad/map-m (fn [x] (monad/pure (* x 2) :logs [(assoc l :value (str "* " x))])) [1 2 3])]
      (is (= [2 4 6] (:value res)))
      (is (= [] (:errors res)))
      (is (= ["* 1" "* 2" "* 3"] (map :value (:logs res))))))

  (testing "empty list handled"
    (let [res (monad/map-m monad/pure [])]
      (is (= {:id (:id res) :meta {} :value [] :errors [] :logs []} res)))))

(deftest map-m-collects-errors
  (testing "every failing element contributes, logs of all elements are kept"
    (let [f (fn [s]
              (if (= s "bad")
                (monad/pure nil :logs [l] :errors [{:message "boom"}])
                (monad/pure (str s "!") :logs [l])))
          res (monad/map-m f ["a" "bad" "c"])]
      (is (type/failed? res))
      (is (= [{:kind :reported :message "boom"}] (untag (:errors res))))
      (is (= ["a!" nil "c!"] (:value res)))
      (is (= [l l l] (untag (:logs res))))))

  (testing "exceptions and non-bucket returns become errors of their element"
    (let [res (monad/map-m (fn [x] (if (= x 2) (throw (ex-info "two" {})) x)) [1 2])]
      (is (= 2 (count (:errors res))))
      (is (re-find #"must return a bucket" (:message (first (:errors res)))))
      (is (= "two" (:message (second (:errors res))))))))
