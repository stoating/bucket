(ns bucket.wrap.recorder-test
  "Tests of bucket.wrap.recorder, monad.instrument events as bucket's
   entries, one deftest per function: the standard calls first, then the
   edge cases."
  (:require [bucket :as bucket]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.record :as record]
            [bucket.wrap.recorder :as recorder]
            [bucket.wrap.entries :as entries]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :as helpers]))

(def ^:private place
  "A call at depth 2 with its body at 3, returning to \"outer\", called
   from no traced call."
  {:call-depth 2 :body-depth 3 :caller "outer" :returned-inside (atom nil) :caller-returns nil})

(deftest returned
  (let [caller-returns (atom nil)
        called (helpers/place {:caller-returns caller-returns})]
    (testing "standard: the returning: entry, the value handed up"
      (is (= {:kind :return :fn "f" :value [1] :depth 1}
             (@#'recorder/returned called "f" [1] nil nil)))
      (is (= [1] @caller-returns)))))

(deftest exited
  (let [caller-returns (atom :before)
        called (helpers/place {:caller-returns caller-returns})]
    (testing "standard: the <-- entry; a call that succeeded handed up on :return"
      (is (= :exit (:kind (@#'recorder/exited called "f" nil))))
      (is (= :before @caller-returns)))
    (testing "edge: a failed call hands nothing up"
      (is (= :exit (:kind (@#'recorder/exited called "f" [{:message "bad"}]))))
      (is (nil? @caller-returns)))))

(deftest entry
  (let [recorded (recorder/entry place "f" nil nil)]
    (testing "standard: every event, as data"
      (is (= [[:enter nil] [:args [1]] [:output "a line"] [:return 2] [:exit nil]]
             (->> [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f" nil]]
                  (map recorded)
                  (map (juxt :kind :value))))))
    (testing "standard: each names the function"
      (is (= #{"f"} (set (map (comp :fn recorded) [[:enter "f"] [:args [1]] [:return 2]]))))))
  (testing "standard: the returning: entry holds what the view shows"
    (is (= 2 (:value ((recorder/entry place "f" count nil) [:return [1 1]])))))
  (testing "standard: the recording function leaves out what it chooses; --> and <-- always stay"
    (let [recorded (recorder/entry place "f" nil (record/standard :args? false :return? false :output? false))]
      (is (= [:enter :exit]
             (->> [[:enter "f"] [:args [1]] [:output "a line"] [:return 2] [:exit "f" nil]]
                  (keep recorded)
                  (map :kind)))))))

(deftest hiding-marked
  (testing "standard: marked arguments stay marked, their text hidden from entries made meanwhile"
    (let [seen (atom nil)
          run (fn [args]
                (reset! seen {:args args :log (:value (entry/make "token hunter2"))}))]
      (@#'recorder/hiding-marked run [(secret/mark "hunter2") 1])
      (is (secret/secret? (first (:args @seen))))
      (is (not (re-find #"hunter2" (:log @seen))))))
  (testing "edge: nothing marked: run gets the arguments as they are"
    (is (= [1 2] (@#'recorder/hiding-marked identity [1 2])))))

(deftest around
  (let [seen (fn [run-around] (run-around (fn [args] [args entry/*depth* entry/*caller*]) [(secret/mark "pw")]))]
    (testing "standard: nested calls start at the body depth, under this function; arguments stay marked"
      (let [[args depth caller] (seen (recorder/around place "f"))]
        (is (secret/secret? (first args)))
        (is (= [3 "f"] [depth caller]))))
    (testing "standard: nested traced calls leave their values in the call's atom"
      (is (identical? (:returned-inside place)
                      ((recorder/around place "f")
                       (fn [_] entries/*nested-return*)
                       []))))))

(deftest result
  (let [grab (fn [value] (bucket/grab value))
        returned (bucket/grab 1 :logs [{:depth 0 :time 0 :level :info :value "own"}])]
    (testing "standard: a plain value made a bucket"
      (is (= 2 (:value (recorder/result grab 2)))))
    (testing "edge: a bucket is kept, with its logs"
      (is (= returned (recorder/result grab returned))))))

