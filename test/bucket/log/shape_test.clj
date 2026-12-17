(ns bucket.log.shape-test
  (:require [bucket :as bucket]
            [bucket.log.shape :as shape]
            [clojure.test :refer [deftest is testing]]))

(def ^:private call
  "The entries of a call of f returning to g, as wrap records them."
  [{:kind :enter :fn "f" :depth 1 :level :info :value nil}
   {:kind :args :fn "f" :depth 2 :level :info :value [1 (vec (range 10))]}
   {:kind :output :fn "f" :depth 2 :level :info :value "a line"}
   {:kind :return :fn "f" :depth 2 :level :info :value {:a 1} :passed? true}
   {:kind :exit :fn "f" :caller "g" :depth 1 :level :info :value nil}
   {:depth 1 :level :warning :value "your own"}])

(defn- messages [log-fn]
  (mapv :value (log-fn call)))

(deftest pipeline
  (is (= [3] ((shape/pipeline (fn [xs] (map inc xs)) (fn [xs] (filter odd? xs))) [1 2])))
  (is (= [1 2] ((shape/pipeline) '(1 2))) "no parts: the entries as a vector"))

(deftest each
  (is (= [2 4] ((shape/each (fn [x] (when (even? x) x))) [1 2 3 4]))))

(deftest without
  (is (= [:enter :output :exit nil] (mapv :kind ((shape/without :args :return) call))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/without: invalid :kind :arg"
                        (shape/without :arg))))

(deftest only
  (is (= ["your own"] (messages (shape/only :level [:gte :warning]))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/only: unknown option :lvl"
                        (shape/only :lvl [:gte :warning]))))

(deftest note-passed
  (is (= shape/passing-note (:note (nth (shape/note-passed call) 3))))
  (is (nil? (:note (nth (shape/note-passed (assoc-in call [3 :passed?] false)) 3)))))

(deftest limited
  (testing "both lines"
    (is (= [{:max-items 2} {:max-items 2}]
           (keep :limits ((shape/limited {:max-items 2}) call)))))
  (testing "one kind"
    (is (= [:args] (->> ((shape/limited :args {:max-items 2}) call)
                        (filter :limits)
                        (map :kind)))))
  (testing "layered on limits given before"
    (is (= {:max-items 2 :max-depth 1}
           (-> ((shape/pipeline (shape/limited {:max-items 2}) (shape/limited {:max-depth 1})) call)
               (nth 1)
               :limits))))
  (testing "checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited: invalid :kind :exit"
                          (shape/limited :exit {})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited :limits: unknown option :max-itemz"
                          (shape/limited {:max-itemz 2})))))

(deftest pretty-text
  (is (= "{:a 1}" (@#'shape/pretty-text {:a 1}))))

(deftest align-under-label
  (is (= "{:a 1,\n            :b 2}" (@#'shape/align-under-label "returning: " "{:a 1,\n :b 2}")))
  (is (= "3" (@#'shape/align-under-label "returning: " "3"))))

(deftest unloggable
  (is (= "returning: <could not be logged: ExceptionInfo>"
         (shape/unloggable shape/return-label "ExceptionInfo"))))

(deftest value-line
  (testing "within *limits* and the entry's own"
    (is (= "args: [0 1 ...+8]" (@#'shape/value-line shape/args-label {:value (vec (range 10)) :limits {:max-items 2}}))))
  (testing "long values aligned after the label"
    (is (re-find #"\n {12}\S" (@#'shape/value-line shape/return-label {:value (zipmap (range 12) (repeat "a value of some length"))})))))

(deftest labeled-line
  (is (= "returning: (passing previous result)" (@#'shape/labeled-line shape/return-label {:note shape/passing-note :value 1})))
  (is (= "args: <could not be logged: ArithmeticException>" (@#'shape/labeled-line shape/args-label {:unloggable "ArithmeticException"})))
  (is (= "returning: 2" (@#'shape/labeled-line shape/return-label {:value 2}))))

(deftest line
  (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
          "a line" "returning: {:a 1}" "<-- f (g)" "your own"]
         (mapv shape/line call)))
  (is (= "<-- f (g, threw)" (shape/line (assoc (nth call 4) :threw? true)))))

(deftest render
  (testing "every message as its line, the rest of the entry kept"
    (let [rendered (shape/render call)]
      (is (= "--> f" (:value (first rendered))))
      (is (= :enter (:kind (first rendered)))))))

(deftest per-kind-limits?
  (is (@#'shape/per-kind-limits? {:args {:max-items 2}}))
  (is (not (@#'shape/per-kind-limits? {:max-items 2})))
  (is (not (@#'shape/per-kind-limits? {})))
  (is (not (@#'shape/per-kind-limits? false))))

(deftest check-standard-opts!
  (let [check! @#'shape/check-standard-opts!]
    (is (= {:limits {:max-lines 8}} (check! {:limits {:max-lines 8}})))
    (is (= {:limits {:args {:max-lines 8} :return false}} (check! {:limits {:args {:max-lines 8} :return false}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :limit" (check! {:limit {}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":note-passed\? must be true or false" (check! {:note-passed? :no})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard :args: unknown option :max-itemz"
                          (check! {:limits {:args {:max-itemz 1}}})))))

(deftest limit-parts
  (is (= 1 (count (@#'shape/limit-parts {:max-items 2}))))
  (is (= 2 (count (@#'shape/limit-parts {:args {:max-items 2} :return {:max-items 3}})))))

(deftest standard
  (testing "the note, then the lines"
    (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
            "a line" "returning: (passing previous result)" "<-- f (g)" "your own"]
           (messages (shape/standard)))))
  (testing "knobs"
    (is (= "returning: {:a 1}" (nth (messages (shape/standard :note-passed? false)) 3)))
    (is (= "args: [1 [0 1 ...+8]]" (nth (messages (shape/standard :limits {:max-items 2})) 1)))
    (is (= "args: [1 #]" (nth (messages (shape/standard :limits {:args {:max-depth 1}})) 1)))))

(deftest check-log-fn!
  (is (nil? (shape/check-log-fn! "spill" nil)))
  (is (= identity (shape/check-log-fn! "spill" identity)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries, got java.lang.Long"
                        (shape/check-log-fn! "spill" 3))))

(deftest shown
  (testing "a bucket with its logs as the log function shows them"
    (let [b (bucket/grab 1 :logs call)]
      (is (= "--> f" (-> (shape/shown nil b) :logs first :value)))
      (is (= [:enter] (->> (shape/shown (shape/without :args :output :return :exit) b) :logs (keep :kind))))))
  (testing "a vector too"
    (is (vector? (shape/shown identity call)))))

(deftest indented
  (is (= [8 0] (map :indent ((shape/indented 4) [{:depth 2} {}]))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/indented: the spacing must be a non-negative integer"
                        (shape/indented -1))))

(deftest standard-spacing
  (is (= [0 2] (map :indent ((shape/standard :spacing 2) [{:depth 0 :value "a"} {:depth 1 :value "b"}]))))
  (is (= [0 4] (map :indent ((shape/standard) [{:depth 0 :value "a"} {:depth 1 :value "b"}]))) "4 by default")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard: :spacing must be a non-negative integer"
                        (shape/standard :spacing "2"))))
