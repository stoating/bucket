(ns bucket.spouts.pour-test
  "Tests for bucket.spouts.pour helpers."
  (:require [bucket :as bucket]
            [bucket.spouts.pour :as pour]
            [clojure.test :refer [deftest is testing]]))

(deftest combine-meta-test
  (let [from (bucket/grab 1 :meta {:a 1 :shared :from})
        to (bucket/grab 2 :meta {:b 2 :shared :to})]
    (testing ":merge lets the to-bucket's keys win"
      (is (= {:a 1 :b 2 :shared :to} (pour/combine-meta :merge from to))))
    (testing "other :meta strategies see [from-meta to-meta]"
      (is (= {:a 1 :shared :from} (pour/combine-meta :take-first from to)))
      (is (= {:b 2 :shared :to} (pour/combine-meta :take-last from to)))
      (is (= {:a 1 :shared :from} (pour/combine-meta [:take-if :a] from to)))
      (is (= 2 (count (pour/combine-meta (fn [metas] (zipmap [:x :y] metas)) from to)))))
    (testing ":snapshot keeps to's meta and records from's under :previous-buckets"
      (is (= {:b 2 :shared :to :previous-buckets [{(:id from) {:a 1 :shared :from}}]}
             (pour/combine-meta :snapshot from to))))))
