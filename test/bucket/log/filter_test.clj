(ns bucket.log.filter-test
  "Tests of bucket.log.filter, the criteria behind bucket.log/filter, one
   deftest per function: the standard calls first, then the edge cases."
  (:refer-clojure :exclude [time])
  (:require [bucket.log.filter :as filter]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(def ^:private logs
  [{:level :info :depth 0 :time 100 :value "start"}
   {:level :error :depth 4 :time 200 :value "boom"}
   {:level :error :depth 0 :time 300 :value "bang"}])

(defn- values [entries] (map :value entries))

(deftest ->millis
  (let [->millis @#'filter/->millis]
    (testing "standard: an Instant or a number of millis"
      (is (= 5 (->millis (java.time.Instant/ofEpochMilli 5))))
      (is (= 5 (->millis 5))))
    (testing "edge: a fraction is cut to a long; anything else is nil"
      (is (= 5 (->millis 5.9)))
      (is (nil? (->millis "5")))
      (is (nil? (->millis nil))))))

(deftest level-rank
  (let [level-rank @#'filter/level-rank]
    (testing "standard: :debug to :critical, in order"
      (is (= [0 1 2 3 4] (map level-rank [:debug :info :warning :error :critical]))))
    (testing "edge: an unknown level ranks as :debug"
      (is (= 0 (level-rank :mystery))))))

(deftest compares?
  (let [compares? @#'filter/compares?]
    (testing "standard: :lte, :gte, :eq"
      (is (compares? :lte 1 2))
      (is (compares? :gte 2 2))
      (is (compares? :eq 2 2))
      (is (not (compares? :eq 1 2))))
    (testing "edge: an unknown type keeps nothing"
      (is (false? (compares? :neq 1 2))))))

(deftest ->pattern
  (let [->pattern @#'filter/->pattern]
    (testing "standard: a regex is kept, a string becomes one"
      (is (= "ab" (str (->pattern #"ab"))))
      (is (= "ab" (str (->pattern "ab")))))
    (testing "edge: a string's regex characters are not escaped"
      (is (re-find (->pattern "a.b") "axb")))))

(deftest matches?
  (let [matches? @#'filter/matches?]
    (testing "standard: found anywhere in the text"
      (is (true? (matches? #"ab" "xaby")))
      (is (false? (matches? #"ab" "xy"))))
    (testing "edge: no text never matches"
      (is (false? (matches? #"ab" nil)))))
  (testing "edge: any value, as text"
    (is (true? (@#'filter/matches? #"4" 42)))
    (is (false? (@#'filter/matches? #"x" nil)))))

(deftest level
  (testing "standard: at or above a level"
    (is (= ["boom" "bang"] (values (filter/level logs :gte :warning)))))
  (testing "standard: at or below, or exactly"
    (is (= ["start"] (values (filter/level logs :lte :info))))
    (is (= ["boom" "bang"] (values (filter/level logs :eq :error)))))
  (testing "edge: an entry with an unknown level counts as :debug"
    (is (= ["odd"] (values (misusing (fn [] (filter/level [{:level :mystery :depth 0 :time 0 :value "odd"}] :lte :debug))))))))

(deftest depth
  (testing "standard: at, under or over a nesting level"
    (is (= ["start" "bang"] (values (filter/depth logs :eq 0))))
    (is (= ["boom"] (values (filter/depth logs :gte 1)))))
  (testing "edge: an entry without :depth counts as 0"
    (is (= ["odd"] (values (misusing (fn [] (filter/depth [{:level :info :time 0 :value "odd"}] :eq 0))))))))

(deftest time
  (testing "standard: at or after a time in millis"
    (is (= ["boom" "bang"] (values (filter/time logs :gte 150)))))
  (testing "standard: an Instant target"
    (is (= ["start"] (values (filter/time logs :lte (java.time.Instant/ofEpochMilli 100))))))
  (testing "edge: nil is now"
    (is (= 3 (count (filter/time logs :lte nil))))
    (is (= 0 (count (filter/time logs :gte nil)))))
  (testing "edge: an entry whose :time is an Instant compares the same"
    (is (= ["at"] (values (filter/time [{:level :info :depth 0 :time (java.time.Instant/ofEpochMilli 200) :value "at"}] :eq 200))))))

(deftest value
  (testing "standard: messages matching (:eq) or not matching (:neq) a regex"
    (is (= ["boom"] (values (filter/value logs :eq "oo"))))
    (is (= ["start" "bang"] (values (filter/value logs :neq #"oo")))))
  (testing "edge: a string target is a regex, not literal text"
    (is (= ["boom" "bang"] (values (filter/value logs :eq "^b")))))
  (testing "edge: an entry without a message never matches"
    (is (= [] (values (filter/value [{:level :info :depth 0 :time 0 :value nil}] :eq "x"))))
    (is (= [nil] (values (filter/value [{:level :info :depth 0 :time 0 :value nil}] :neq "x")))))
  (testing "edge: a value that isn't a string matches as text"
    (let [logs [{:depth 0 :time 0 :level :info :value 42} {:depth 0 :time 0 :level :info :value {:order 7}}]]
      (is (= [42] (map :value (filter/value logs :eq "4"))))
      (is (= [{:order 7}] (map :value (filter/value logs :eq ":order 7"))))
      (is (= [{:order 7}] (map :value (filter/value logs :neq "^4")))))))

(deftest criteria
  (testing "standard: each criterion's filter, comparisons and example"
    (is (= #{:level :depth :time :value} (set (keys filter/criteria))))
    (is (= [:eq :neq] (get-in filter/criteria [:value :comparisons])))))

(deftest comparison-pair?
  (let [comparison-pair? @#'filter/comparison-pair?]
    (testing "standard: a [comparison target] vector"
      (is (comparison-pair? [:gte :info])))
    (testing "edge: a lone target, a short vector, a list"
      (is (not (comparison-pair? :info)))
      (is (not (comparison-pair? [:gte])))
      (is (not (comparison-pair? '(:gte :info)))))))

(deftest not-a-pair-message
  (testing "standard: shows the criterion's example"
    (is (= "log/filter: :level takes [comparison target], e.g. :level [:gte :warning], got :info"
           (@#'filter/not-a-pair-message "log/filter" :level :info)))))

(deftest target-problem
  (let [target-problem @#'filter/target-problem]
    (testing "standard: nil for a valid target"
      (is (nil? (target-problem :depth 2)))
      (is (nil? (target-problem :time nil)))
      (is (nil? (target-problem :time (java.util.Date.))))
      (is (nil? (target-problem :value "a.b")))
      (is (nil? (target-problem :value #"a"))))
    (testing "edge: what is wrong, the value shown by its type"
      (is (= "must be a whole number, got java.lang.String" (target-problem :depth "2")))
      (is (re-find #"^must be epoch millis.*got java.lang.String$" (target-problem :time "yesterday")))
      (is (= "must be a string or a regex, got 3" (target-problem :value 3)))
      (is (re-find #"^is not a valid regex: " (target-problem :value "["))))))

(deftest check-criterion!
  (testing "standard: a valid pair passes and is returned"
    (is (= [:gte :info] (filter/check-criterion! "f" :level [:gte :info])))
    (is (= [:neq "x"] (filter/check-criterion! "f" :value [:neq "x"]))))
  (testing "standard: not a pair throws, showing an example"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :depth takes \[comparison target\], e.g. :depth \[:lte 1\], got 4"
                          (filter/check-criterion! "f" :depth 4))))
  (testing "edge: a comparison the criterion doesn't take"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :depth :neq"
                          (filter/check-criterion! "f" :depth [:neq 4]))))
  (testing "edge: an unknown level"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :level :warn"
                          (filter/check-criterion! "f" :level [:gte :warn]))))
  (testing "edge: a target of the wrong kind, or an invalid regex, throws up front"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: the target of :time must be epoch millis"
                          (misusing (fn [] (filter/check-criterion! "log/filter" :time [:gte "yesterday"])))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: the target of :depth must be a whole number"
                          (misusing (fn [] (filter/check-criterion! "log/filter" :depth [:gte "2"])))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/filter: the target of :value is not a valid regex"
                          (filter/check-criterion! "log/filter" :value [:eq "["])))))

(deftest check-criteria!
  (testing "standard: valid criteria pass and are returned"
    (is (= {:level [:gte :info] :depth [:lte 1]} (filter/check-criteria! "f" {:level [:gte :info] :depth [:lte 1]}))))
  (testing "edge: an unknown criterion throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: unknown option :levl \(:levl -> did you mean :level\?\)"
                          (filter/check-criteria! "f" {:levl [:gte :info]}))))
  (testing "edge: each criterion is checked"
    (is (thrown? clojure.lang.ExceptionInfo (filter/check-criteria! "f" {:level [:gte :info] :depth 4}))))
  (testing "edge: none passes"
    (is (= {} (filter/check-criteria! "f" {})))))

(deftest keep-matching
  (testing "standard: entries meeting every criterion"
    (is (= ["boom" "bang"] (values (filter/keep-matching logs {:level [:gte :error]}))))
    (is (= ["bang"] (values (filter/keep-matching logs {:level [:gte :error] :depth [:eq 0]})))))
  (testing "edge: no criteria keep everything, as a vector"
    (is (= logs (filter/keep-matching logs {})))
    (is (vector? (filter/keep-matching (seq logs) {}))))
  (testing "edge: criteria that exclude each other keep nothing"
    (is (= [] (filter/keep-matching logs {:depth [:eq 0] :value [:eq "boom"]})))))
