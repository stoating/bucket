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
  (let [logs [{:level :info :indent 0 :value "start"}
              {:level :error :indent 4 :value "boom"}
              {:level :mystery :value "odd"}]]
    (is (= ["boom"] (map :value (filter/level logs :gte :warning))))
    (is (= ["start" "odd"] (map :value (filter/level logs :lte :info))) "unknown levels count as :debug")
    (is (= ["start" "odd"] (map :value (filter/indent logs :eq 0))) "missing indent counts as 0")
    (is (= ["boom"] (map :value (filter/value logs :eq "oo"))))
    (is (= ["start" "odd"] (map :value (filter/value logs :neq #"oo"))))))
