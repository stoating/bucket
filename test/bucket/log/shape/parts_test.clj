(ns bucket.log.shape.parts-test
  "Tests of bucket.log.shape.parts, the parts log functions are built from,
   one deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.log.shape.parts :as parts]
            [bucket.util.entries :as entries]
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

(deftest without
  (testing "standard: leaves out the kinds given, keeps your own entries"
    (is (= [:enter :output :exit nil] (mapv :kind ((parts/without :args :return) call)))))
  (testing "edge: an unknown kind throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/without: invalid :kind :arg"
                          (misusing (fn [] (parts/without :arg))))))
  (testing "edge: no kinds: a log function keeping everything"
    (is (= 2 (count ((parts/without) [{:depth 0 :time 0 :level :info :value "a"}
                                      {:depth 0 :time 0 :level :info :value "b"}]))))))

(deftest only
  (testing "standard: keeps the entries meeting every criterion"
    (is (= ["your own"] (messages (parts/only :level [:gte :warning]))))
    (is (= [nil nil] (messages (parts/only :depth [:eq 1] :level [:eq :info])))))
  (testing "edge: no criteria keeps everything"
    (is (= call ((parts/only) call))))
  (testing "edge: an unknown criterion throws when made"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/only: unknown option :lvl"
                          (misusing (fn [] (parts/only :lvl [:gte :warning])))))))

(deftest note-passed
  (testing "standard: a returning: line that only hands up a value gets the note"
    (is (= parts/passing-note (:note (nth (parts/note-passed call) 3)))))
  (testing "edge: a value the call made itself gets none"
    (is (nil? (:note (nth (parts/note-passed (assoc-in call [3 :passed?] false)) 3)))))
  (testing "edge: :passed? on any other kind is ignored"
    (is (nil? (:note (first (parts/note-passed [(assoc (first call) :passed? true)])))))))

(deftest limited
  (testing "standard: both args: and returning: lines"
    (is (= [{:max-items 2} {:max-items 2}]
           (keep :limits ((parts/limited {:max-items 2}) call)))))
  (testing "standard: one kind"
    (is (= [:args] (->> ((parts/limited :args {:max-items 2}) call)
                        (filter :limits)
                        (map :kind)))))
  (testing "edge: layered on limits given before"
    (is (= {:max-items 2 :max-depth 1}
           (-> ((entries/pipeline (parts/limited {:max-items 2}) (parts/limited {:max-depth 1})) call)
               (nth 1)
               :limits))))
  (testing "edge: a kind that has no value to cut, and unknown limits, throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited: invalid :kind :exit"
                          (misusing (fn [] (parts/limited :exit {})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/limited :limits: unknown option :max-itemz"
                          (parts/limited {:max-itemz 2})))))

(deftest rendered
  (testing "standard: the --> and <-- lines by the functions given"
    (let [lines (map :value ((parts/rendered {:enter-fn (fn [entry] (str "> " (:fn entry)))
                                              :exit-fn (fn [entry] (str "< " (:fn entry)))})
                             call))]
      (is (= "> f" (first lines)))
      (is (some #{"< f"} lines))))
  (testing "edge: none given, the standard ones"
    (is (= "--> f" (:value (first ((parts/rendered {}) call)))))))

(deftest render
  (testing "standard: every message as its line, the rest of the entry kept"
    (let [rendered (parts/render call)]
      (is (= "--> f" (:value (first rendered))))
      (is (= :enter (:kind (first rendered))))))
  (testing "edge: your own entries keep their message as it is, even when it isn't text"
    (is (= [{:a 1}] (map :value (parts/render [{:depth 0 :time 0 :level :info :value {:a 1}}]))))))

(deftest check-spacing!
  (testing "standard: a non-negative integer passes"
    (is (nil? (parts/check-spacing! "f" 0)))
    (is (nil? (parts/check-spacing! "f" 4))))
  (testing "edge: negative, fractional or text throws, naming the function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :spacing must be a non-negative integer \(spaces per nesting level\), got -1"
                          (parts/check-spacing! "f" -1)))
    (is (thrown? clojure.lang.ExceptionInfo (parts/check-spacing! "f" 1.5)))
    (is (thrown? clojure.lang.ExceptionInfo (parts/check-spacing! "f" "2")))))

(deftest indented
  (testing "standard: spacing spaces per :depth"
    (is (= [8 0] (map :indent ((parts/indented 4) [{:depth 2 :time 0 :level :info :value nil} {:depth 0 :time 0 :level :info :value nil}])))))
  (testing "edge: an entry without :depth is at the margin"
    (is (= [0] (map :indent (misusing (fn [] ((parts/indented 4) [{:time 0 :level :info :value nil}])))))))
  (testing "edge: bad spacing throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/indented: :spacing must be a non-negative integer"
                          (misusing (fn [] (parts/indented -1)))))))
