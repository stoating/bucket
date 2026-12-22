(ns bucket.log.shape-test
  "Tests of bucket.log.shape, the standard log function, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.log.shape :as shape]
            [bucket.log.shape.parts :as parts]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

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

(defn- at-depth [depth value]
  {:depth depth :time 0 :level :info :value value})

(deftest check-standard-opts!
  (let [check! @#'shape/check-standard-opts!]
    (testing "standard: valid options are returned"
      (is (= {:limits {:max-lines 8}} (check! {:limits {:max-lines 8}})))
      (is (= {:limits {:args {:max-lines 8} :return false}} (check! {:limits {:args {:max-lines 8} :return false}}))))
    (testing "edge: an unknown option, a non-boolean switch, bad spacing"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :limit" (check! {:limit {}})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":note-passed\? must be true or false" (check! {:note-passed? :no})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":spacing must be a non-negative integer" (check! {:spacing -1})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":enter-fn must be a function of a traced call's log entry"
                            (check! {:enter-fn "-> "}))))
    (testing "edge: limits per kind are checked kind by kind"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard :args: unknown option :max-itemz"
                            (check! {:limits {:args {:max-itemz 1}}}))))))

(deftest limit-parts
  (testing "standard: one part for limits over every kind"
    (is (= 1 (count (@#'shape/limit-parts {:max-items 2})))))
  (testing "standard: one part per kind for limits by kind"
    (is (= 2 (count (@#'shape/limit-parts {:args {:max-items 2} :return {:max-items 3}}))))))

(deftest standard
  (testing "standard: the note, then the lines"
    (is (= ["--> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
            "a line" "returning: (passing previous result)" "<-- f (g)" "your own"]
           (messages (shape/standard)))))
  (testing "standard: indented 4 spaces per level"
    (is (= [0 4] (map :indent ((shape/standard) [(at-depth 0 "a") (at-depth 1 "b")])))))
  (testing "standard: :note-passed? false shows the handed-up value"
    (is (= "returning: {:a 1}" (nth (messages (shape/standard :note-passed? false)) 3))))
  (testing "standard: :limits, over every kind or by kind"
    (is (= "args: [1 [0 1 ...+8]]" (nth (messages (shape/standard :limits {:max-items 2})) 1)))
    (is (= "args: [1 #]" (nth (messages (shape/standard :limits {:args {:max-depth 1}})) 1))))
  (testing "standard: :spacing"
    (is (= [0 2] (map :indent ((shape/standard :spacing 2) [(at-depth 0 "a") (at-depth 1 "b")])))))
  (testing "standard: :enter-fn and :exit-fn make the --> and <-- lines, the other lines as before"
    (is (= ["> f" "args: [1 [0 1 2 3 4 5 6 7 8 9]]"
            "a line" "returning: (passing previous result)" "< f" "your own"]
           (messages (shape/standard :enter-fn (fn [entry] (str "> " (:fn entry)))
                                     :exit-fn (fn [entry] (str "< " (:fn entry))))))))
  (testing "edge: :spacing 0 puts every level at the margin"
    (is (= [0 0] (map :indent ((shape/standard :spacing 0) [(at-depth 0 "a") (at-depth 3 "b")])))))
  (testing "edge: the options as a map"
    (is (= [0 2] (map :indent ((shape/standard {:spacing 2}) [(at-depth 0 "a") (at-depth 1 "b")])))))
  (testing "edge: bad options throw when the function is made"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard: :spacing must be a non-negative integer"
                          (misusing (fn [] (shape/standard :spacing "2")))))))

(deftest default-log-fn
  (testing "standard: the standard log function with no options"
    (is (= (messages (shape/standard)) (messages shape/default-log-fn)))))

(deftest shown
  (testing "standard: a bucket with its logs as the log function shows them"
    (let [b (bucket/grab 1 :logs call)]
      (is (= "--> f" (-> (shape/shown nil b) :logs first :value)))
      (is (= [:enter] (->> (shape/shown (parts/without :args :output :return :exit) b) :logs (keep :kind))))))
  (testing "standard: a log vector gives a vector"
    (is (vector? (shape/shown identity call))))
  (testing "edge: the bucket keeps everything but its logs"
    (let [b (bucket/grab 1 :logs call :meta {:m 1})]
      (is (= (dissoc b :logs) (dissoc (shape/shown nil b) :logs))))))
