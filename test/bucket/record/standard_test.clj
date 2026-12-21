(ns bucket.record.standard-test
  "Tests of bucket.record.standard, the standard recording function, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.record.standard :as standard]
            [clojure.test :refer [deftest is testing]]))

(def ^:private args-entry {:kind :args :fn "f" :depth 1 :value [1]})

(deftest kinds
  (testing "standard: the kinds a recording function sees"
    (is (= [:args :output :return] standard/kinds))))

(deftest kind-switches
  (testing "standard: one option per kind"
    (is (= (set standard/kinds) (set (keys @#'standard/kind-switches))))))

(deftest check-standard-opts!
  (let [check @#'standard/check-standard-opts!]
    (testing "standard: valid options are returned"
      (is (= {:args? false :limits {:return {:max-items 1}}}
             (check {:args? false :limits {:return {:max-items 1}}}))))
    (testing "edge: no options"
      (is (= {} (check {}))))
    (testing "edge: a kind's limits checked"
      (is (thrown? clojure.lang.ExceptionInfo (check {:limits {:args {:max-items -1}}}))))))

(deftest standard
  (testing "standard: an entry kept, its kind's limits attached"
    (is (= (assoc args-entry :limits {:max-items 1}) ((standard/standard :limits {:max-items 1}) args-entry))))
  (testing "edge: a kind switched off gives nil"
    (is (nil? ((standard/standard :args? false) args-entry))))
  (testing "edge: a kind with no limits of its own gets none"
    (is (= args-entry ((standard/standard :limits {:return {:max-items 1}}) args-entry)))))

(deftest default-record-fn
  (testing "standard: (standard): every entry as it is"
    (is (= args-entry (standard/default-record-fn args-entry)))))
