(ns bucket.record-test
  (:require [bucket :as bucket]
            [bucket.record :as record]
            [bucket.record.standard :as standard]
            [bucket.wrap :as wrap]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed]]))

(def ^:private entries
  [{:kind :args :fn "f" :depth 1 :value [1]}
   {:kind :output :fn "f" :depth 1 :value "a line"}
   {:kind :return :fn "f" :depth 1 :value 2}])

(deftest standard
  (testing "by default every entry, as it is"
    (is (= entries (map (record/standard) entries))))
  (testing "a kind can be left out"
    (is (= [:output :return] (map :kind (keep (record/standard :args? false) entries))))
    (is (= [:args] (map :kind (keep (record/standard :output? false :return? false) entries)))))
  (testing ":limits for every kind, or per kind"
    (is (= [{:max-items 2}] (distinct (map :limits (map (record/standard :limits {:max-items 2}) entries)))))
    (is (= [{:max-items 2} nil nil] (map :limits (map (record/standard :limits {:args {:max-items 2}}) entries))))
    (is (= [nil nil nil] (map :limits (map (record/standard :limits false) entries))) "false: whole"))
  (testing "the options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"record/standard: :return\? must be true or false"
                          (misusing (fn [] (record/standard :return? "no")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :args\?"
                          (misusing (fn [] (record/standard :arg? false)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a map of limits or false"
                          (misusing (fn [] (record/standard :limits 3)))))))

(deftest kind-limits
  (is (= {:max-items 1} (@#'standard/kind-limits {:max-items 1} :args)))
  (is (= {:max-items 1} (@#'standard/kind-limits {:return {:max-items 1}} :return)))
  (is (nil? (@#'standard/kind-limits {:return {:max-items 1}} :args))))

(deftest check-record-fn!
  (is (nil? (standard/check-record-fn! "wrap" nil)))
  (is (= identity (standard/check-record-fn! "wrap" identity)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: :record-fn must be a function of one entry"
                        (standard/check-record-fn! "wrap" 3))))

(defn job [rows] (println "working") (count rows))

(deftest recording-wrap-and-fill
  (testing "wrap's :record-fn"
    (is (= ["--> bucket.record-test/job" "args: [[0 1 ...+8]]" "working" "<-- bucket.record-test/job"]
           (printed (wrap/wrap {:record-fn (record/standard :return? false :limits {:max-items 2})}
                               job (vec (range 10)))))))
  (testing "fill's :record-fn"
    (bucket/with-tracing [#'job]
      (fn []
        (is (= ["--> bucket.record-test/job" "returning: 10" "<-- bucket.record-test/job"]
               (printed (bucket/fill {:record-fn (record/standard :args? false :output? false)}
                                     job (vec (range 10))))))))))
