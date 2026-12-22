(ns bucket.log.line-test
  "Tests of bucket.log.line, the text printed for one log entry, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket.log.limit :as limit]
            [bucket.log.line :as line]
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
  (testing "standard: pretty-printed without the trailing newline"
    (is (= "{:a 1}" (@#'line/pretty-text {:a 1}))))
  (testing "edge: nil"
    (is (= "nil" (@#'line/pretty-text nil)))))

(deftest align-under-label
  (testing "standard: continuation lines start after the label"
    (is (= "{:a 1,\n            :b 2}" (@#'line/align-under-label "returning: " "{:a 1,\n :b 2}"))))
  (testing "edge: one line is unchanged"
    (is (= "3" (@#'line/align-under-label "returning: " "3")))))

(deftest unloggable
  (testing "standard: the label and the class of what was thrown"
    (is (= "returning: <could not be logged: ExceptionInfo>"
           (line/unloggable line/return-label "ExceptionInfo")))))

(deftest value-line
  (testing "standard: within *limits* and the entry's own"
    (is (= "args: [0 1 ...+8]" (@#'line/value-line line/args-label (entry {:value (vec (range 10)) :limits {:max-items 2}})))))
  (testing "standard: long values aligned after the label"
    (is (re-find #"\n {12}\S" (@#'line/value-line line/return-label (entry {:value (zipmap (range 12) (repeat "a value of some length"))})))))
  (testing "edge: *limits* bound around the call apply too"
    (is (= "args: [0 ...+9]" (binding [limit/*limits* (assoc limit/default-limits :max-items 1)]
                               (@#'line/value-line line/args-label (entry {:value (vec (range 10))}))))))
  (testing "edge: limits attached to the value itself apply too"
    (is (= "args: [0 ...+9]" (@#'line/value-line line/args-label (entry {:value (limit/with-limits (vec (range 10)) {:max-items 1})}))))))

(deftest labeled-line
  (testing "standard: the value"
    (is (= "returning: 2" (@#'line/labeled-line line/return-label (entry {:value 2})))))
  (testing "edge: a note wins over the value"
    (is (= "returning: (passing previous result)" (@#'line/labeled-line line/return-label (entry {:note parts/passing-note :value 1})))))
  (testing "edge: a value that could not be recorded"
    (is (= "args: <could not be logged: ArithmeticException>" (@#'line/labeled-line line/args-label (entry {:unloggable "ArithmeticException"}))))))

(deftest enter-line
  (is (= "--> f" (line/enter-line (first call)))))

(deftest exit-line
  (testing "standard: the caller noted"
    (is (= "<-- f (g)" (line/exit-line (nth call 4)))))
  (testing "edge: no caller, and a call that threw"
    (is (= "<-- f" (line/exit-line (dissoc (nth call 4) :caller))))
    (is (= "<-- f (g, threw)" (line/exit-line (assoc (nth call 4) :threw? true))))))

(deftest line
  (testing "standard: each recorded kind as its line, your own entry's message as it is"
    (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
            "a line" "returning: {:a 1}" "<-- f (g)" "your own"]
           (mapv (partial line/line {}) call))))
  (testing "standard: the --> and <-- lines by functions of your own"
    (is (= ["start f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]" "a line" "returning: {:a 1}" "end f, back in g" "your own"]
           (mapv (partial line/line {:enter-fn (fn [entry] (str "start " (:fn entry)))
                                     :exit-fn (fn [entry] (str "end " (:fn entry) ", back in " (:caller entry)))})
                 call))))
  (testing "edge: a call that threw"
    (is (= "<-- f (g, threw)" (line/line {} (assoc (nth call 4) :threw? true)))))
  (testing "edge: a message that isn't text is returned as it is"
    (is (= {:a 1} (line/line {} (entry {:value {:a 1}}))))))
