(ns bucket.log.line-test
  "Helpers in bucket.log.line."
  (:require [bucket.log.line :as line]
            [bucket.log.shape.parts :as parts]
            [clojure.test :refer [deftest is testing]]))

(def ^:private call
  "The entries of a call of f returning to g, as wrap records them."
  [{:kind :enter :fn "f" :depth 1 :time 0 :level :info :value nil}
   {:kind :args :fn "f" :depth 2 :time 0 :level :info :value [1 (vec (range 10))]}
   {:kind :output :fn "f" :depth 2 :time 0 :level :info :value "a line"}
   {:kind :return :fn "f" :depth 2 :time 0 :level :info :value {:a 1} :passed? true}
   {:kind :exit :fn "f" :caller "g" :depth 1 :time 0 :level :info :value nil}
   {:depth 1 :time 0 :level :warning :value "your own"}])

(defn- entry
  "A log entry: `m` over an :info entry at depth 0."
  [m]
  (merge {:depth 0 :time 0 :level :info :value nil} m))

(deftest pretty-text
  (is (= "{:a 1}" (@#'line/pretty-text {:a 1}))))

(deftest align-under-label
  (is (= "{:a 1,\n            :b 2}" (@#'line/align-under-label "returning: " "{:a 1,\n :b 2}")))
  (is (= "3" (@#'line/align-under-label "returning: " "3"))))

(deftest unloggable
  (is (= "returning: <could not be logged: ExceptionInfo>"
         (line/unloggable line/return-label "ExceptionInfo"))))

(deftest value-line
  (testing "within *limits* and the entry's own"
    (is (= "args: [0 1 ...+8]" (@#'line/value-line line/args-label (entry {:value (vec (range 10)) :limits {:max-items 2}})))))
  (testing "long values aligned after the label"
    (is (re-find #"\n {12}\S" (@#'line/value-line line/return-label (entry {:value (zipmap (range 12) (repeat "a value of some length"))}))))))

(deftest labeled-line
  (is (= "returning: (passing previous result)" (@#'line/labeled-line line/return-label (entry {:note parts/passing-note :value 1}))))
  (is (= "args: <could not be logged: ArithmeticException>" (@#'line/labeled-line line/args-label (entry {:unloggable "ArithmeticException"}))))
  (is (= "returning: 2" (@#'line/labeled-line line/return-label (entry {:value 2})))))

(deftest line
  (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
          "a line" "returning: {:a 1}" "<-- f (g)" "your own"]
         (mapv line/line call)))
  (is (= "<-- f (g, threw)" (line/line (assoc (nth call 4) :threw? true)))))
