(ns bucket.log.shape.parts-test
  (:require [bucket.log.shape.parts :as parts]
            [bucket.util.entries :as entries]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]))

(def ^:private call
  "The entries of a call of f returning to g, as wrap records them."
  [{:kind :enter :fn "f" :depth 1 :time 0 :level :info :value nil}
   {:kind :args :fn "f" :depth 2 :time 0 :level :info :value [1 (vec (range 10))]}
   {:kind :output :fn "f" :depth 2 :time 0 :level :info :value "a line"}
   {:kind :return :fn "f" :depth 2 :time 0 :level :info :value {:a 1} :passed? true}
   {:kind :exit :fn "f" :caller "g" :depth 1 :time 0 :level :info :value nil}
   {:depth 1 :time 0 :level :warning :value "your own"}])

(defn- messages [log-fn]
  (mapv :value (log-fn call)))

(deftest without
  (is (= [:enter :output :exit nil] (mapv :kind ((parts/without :args :return) call))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/without: invalid :kind :arg"
                        (misusing (fn [] (parts/without :arg))))))

(deftest only
  (is (= ["your own"] (messages (parts/only :level [:gte :warning]))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/only: unknown option :lvl"
                        (misusing (fn [] (parts/only :lvl [:gte :warning]))))))

(deftest note-passed
  (is (= parts/passing-note (:note (nth (parts/note-passed call) 3))))
  (is (nil? (:note (nth (parts/note-passed (assoc-in call [3 :passed?] false)) 3)))))

(deftest limited
  (testing "both lines"
    (is (= [{:max-items 2} {:max-items 2}]
           (keep :limits ((parts/limited {:max-items 2}) call)))))
  (testing "one kind"
    (is (= [:args] (->> ((parts/limited :args {:max-items 2}) call)
                        (filter :limits)
                        (map :kind)))))
  (testing "layered on limits given before"
    (is (= {:max-items 2 :max-depth 1}
           (-> ((entries/pipeline (parts/limited {:max-items 2}) (parts/limited {:max-depth 1})) call)
               (nth 1)
               :limits))))
  (testing "checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited: invalid :kind :exit"
                          (misusing (fn [] (parts/limited :exit {})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited :limits: unknown option :max-itemz"
                          (parts/limited {:max-itemz 2})))))

(deftest render
  (testing "every message as its line, the rest of the entry kept"
    (let [rendered (parts/render call)]
      (is (= "--> f" (:value (first rendered))))
      (is (= :enter (:kind (first rendered)))))))

(deftest indented
  (is (= [8 0] (map :indent ((parts/indented 4) [{:depth 2 :time 0 :level :info :value nil} {:depth 0 :time 0 :level :info :value nil}]))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/indented: the spacing must be a non-negative integer"
                        (misusing (fn [] (parts/indented -1))))))
