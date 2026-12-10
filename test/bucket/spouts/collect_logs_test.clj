(ns bucket.spouts.collect-logs-test
  "Tests for bucket spouts collect-logs function."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.spouts.reserve :as spouts]
            [clojure.test :refer [deftest is testing]]))

(deftest collect-logs-from-multiple-buckets-test
  (testing "collects every log entry in bucket order, tagged with its bucket"
    (let [b1 (bucket/grab 1 :logs (-> []
                                      (log/log "one")
                                      (log/log "two" :indent 2)))
          b2 (bucket/grab 2)
          b3 (bucket/grab 3 :logs (log/log [] "three" :level :warning))
          logs (spouts/collect-logs [b1 b2 b3])]
      (is (= [["one" (:id b1)] ["two" (:id b1)] ["three" (:id b3)]]
             (map (juxt :value :bucket) logs)))
      (is (= [0 2 0] (map :indent logs)) "entries keep their other keys")
      (is (= :warning (:level (last logs)))))))

(deftest collect-logs-keeps-existing-origin-test
  (testing "entries that already record a :bucket keep it"
    (let [inner (bucket/grab 1 :logs (log/log [] "inner"))
          gathered (bucket/gather [inner])]
      (is (= [(:id inner)] (map :bucket (spouts/collect-logs [gathered])))))))

(deftest collect-logs-no-logs-test
  (is (= [] (spouts/collect-logs [(bucket/grab 1) (bucket/grab 2)]))))

(deftest collect-entries-test
  (let [collect-entries @#'bucket.spouts.reserve/collect-entries
        b1 (bucket/grab nil :errors ["e1"] :logs (log/log [] "l1"))
        b2 (bucket/grab nil :errors [{:message "e2" :bucket "elsewhere"}])]
    (is (= [["e1" (:id b1)] ["e2" "elsewhere"]]
           (map (juxt :message :bucket) (collect-entries :errors [b1 b2]))))
    (is (= [["l1" (:id b1)]]
           (map (juxt :value :bucket) (collect-entries :logs [b1 b2]))))))
