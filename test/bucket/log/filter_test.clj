(ns bucket.log.filter-test
  "The comparisons behind bucket.log.filter."
  (:require [bucket.log.filter :as filter]
            [clojure.test :refer [deftest is]]))

(deftest compares?
  (let [compares? @#'filter/compares?]
    (is (compares? :lte 1 2))
    (is (compares? :gte 2 2))
    (is (compares? :eq 2 2))
    (is (not (compares? :eq 1 2)))
    (is (not (compares? :neq 1 2)) "an unknown type keeps nothing")))

(deftest matches?
  (let [matches? @#'filter/matches?]
    (is (true? (matches? #"ab" "xaby")))
    (is (false? (matches? #"ab" "xy")))
    (is (false? (matches? #"ab" nil)) "no text never matches")))

(deftest filters
  (let [logs [{:level :info :depth 0 :value "start"}
              {:level :error :depth 4 :value "boom"}
              {:level :mystery :value "odd"}]]
    (is (= ["boom"] (map :value (filter/level logs :gte :warning))))
    (is (= ["start" "odd"] (map :value (filter/level logs :lte :info))) "unknown levels count as :debug")
    (is (= ["start" "odd"] (map :value (filter/depth logs :eq 0))) "missing depth counts as 0")
    (is (= ["boom"] (map :value (filter/value logs :eq "oo"))))
    (is (= ["start" "odd"] (map :value (filter/value logs :neq #"oo"))))))

(deftest comparison-pair?
  (let [comparison-pair? @#'filter/comparison-pair?]
    (is (comparison-pair? [:gte :info]))
    (is (not (comparison-pair? :info)))
    (is (not (comparison-pair? [:gte])))
    (is (not (comparison-pair? '(:gte :info))))))

(deftest not-a-pair-message
  (is (= "log/filter: :level takes [comparison target], e.g. :level [:gte :warning], got :info"
         (@#'filter/not-a-pair-message "log/filter" :level :info))))

(deftest check-criterion!
  (is (= [:gte :info] (filter/check-criterion! "f" :level [:gte :info])))
  (is (= [:neq "x"] (filter/check-criterion! "f" :value [:neq "x"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :depth takes \[comparison target\]"
                        (filter/check-criterion! "f" :depth 4)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :depth :neq"
                        (filter/check-criterion! "f" :depth [:neq 4])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :level :warn"
                        (filter/check-criterion! "f" :level [:gte :warn]))))

(deftest keep-matching
  (let [logs [{:level :info :depth 0 :value "start"}
              {:level :error :depth 4 :value "boom"}
              {:level :error :depth 0 :value "bang"}]]
    (is (= logs (filter/keep-matching logs {})) "no criteria keep everything")
    (is (= ["boom" "bang"] (map :value (filter/keep-matching logs {:level [:gte :error]}))))
    (is (= ["bang"] (map :value (filter/keep-matching logs {:level [:gte :error] :depth [:eq 0]}))))))
