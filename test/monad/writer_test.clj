(ns monad.writer-test
  "Tests of monad.writer: tell, on the small monads of monad.instances and
   on the Bucket instance."
  (:require [bucket.monad :as bm]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]
            [monad.instances :refer [logged writer-monad]]
            [monad.writer :as writer]))

(deftest tell
  (testing "standard: a value holding nil and one log entry"
    (is (= [nil [:hello]] (writer/tell writer-monad :hello)))
    (is (= {:value nil :logs [:hello]} (writer/tell logged :hello))))
  (testing "standard: binding appends the logs in order"
    (is (= [2 [:a :b]]
           (m/bind writer-monad (writer/tell writer-monad :a)
                   (fn [_] (m/bind writer-monad (writer/tell writer-monad :b)
                                   (fn [_] (m/pure writer-monad 2))))))))
  (testing "standard: on the Bucket instance, a bucket with the entry as its only log"
    (let [told (writer/tell bm/instance {:level :info :value "hi"})]
      (is (nil? (:value told)))
      (is (= ["hi"] (map :value (:logs told))))))
  (testing "edge: the entry can be any value, nil included"
    (is (= [nil [nil]] (writer/tell writer-monad nil)))))
