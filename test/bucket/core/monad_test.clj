(ns bucket.core.monad-test
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad])
  (:import [java.time Instant]))

;; The monad laws hold up to skip logs; these tests check the bare operations.
(use-fixtures :each (fn [t] (binding [step/*log-skips?* false] (t))))

(deftest pure-and-bind
  (testing "pure wraps values and optional logs"
    (let [log {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "note"}
          monad-one (monad/pure 42)
          monad-two (monad/pure "hi" :logs [log])]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value "hi"
              :errors []
              :logs [log]}
             monad-two)
          "pure creates bucket with value and optional logs")))

  (testing "bind chains values and accumulates logs"
    (let [l1 {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "first"}
          l2 {:indent 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "second"}
          monad-one (monad/pure 5 :logs [l1])
          res (-> monad-one
                  (monad/bind (fn [x] (monad/pure (* x 2) :logs [l2]))))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 5
              :errors []
              :logs [l1]}
             monad-one))
      (is (= {:id (:id res)
              :meta {}
              :value 10
              :errors []
              :logs [l1 l2]}
             res)
          "bind chains computations and accumulates logs from all steps")))

  (testing "bind short-circuits on error"
    (let [err (bucket/grab nil :errors [{:message "boom"}])
          res (monad/bind err (fn [_] (monad/pure :never)))]
      (is (= err res)
          "bind returns error immediately without executing function"))))

(deftest fmap-and-lift
  (testing "fmap transforms values and preserves logs"
    (let [l {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          res (monad/fmap (monad/pure 5 :logs [l]) inc)]
      (is (= {:id (:id res)
              :meta {}
              :value 6
              :errors []
              :logs [l]}
             res)
          "fmap applies function to value while preserving logs")))

  (testing "lift composes like fmap"
    (let [inc* (monad/lift inc)
          str* (monad/lift str)
          res (-> (monad/pure 9)
                  inc*
                  str*)
          alt (monad/fmap (monad/pure 9) (comp str inc))]
      (is (= {:id (:id res)
              :meta {}
              :value "10"
              :errors []
              :logs []}
             res))
      (is (= (select-keys res [:value :errors :logs :meta])
             (select-keys alt [:value :errors :logs :meta]))
          "lift creates composable monadic functions equivalent to fmap")))

  (testing "fmap/lift short-circuit on error"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          res1 (monad/fmap err inc)
          res2 ((monad/lift inc) err)]
      (is (= err res1))
      (is (= err res2)
          "fmap and lift propagate errors without applying function"))))

(deftest join-sequence-and-mapm
  (testing "join flattens and merges logs"
    (let [l1 {:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "outer"}
          l2 {:indent 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "inner"}
          monad-one (monad/pure 7 :logs [l2])
          monad-two (monad/pure monad-one :logs [l1])
          res (monad/join monad-two)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 7
              :errors []
              :logs [l2]}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value monad-one
              :errors []
              :logs [l1]}
             monad-two))
      (is (= {:id (:id res)
              :meta {}
              :value 7
              :errors []
              :logs [l1 l2]}
             res)
          "join flattens nested bucket and merges all logs")))

  (testing "sequence-m collects values and all errors"
    (let [ok (monad/pure 1)
          err (bucket/grab nil :errors [{:message "oops"}])
          r1 (monad/sequence-m [(monad/pure 1) (monad/pure 2) (monad/pure 3)])
          r2 (monad/sequence-m [ok err ok])]
      (is (= {:id (:id r1)
              :meta {}
              :value [1 2 3]
              :errors []
              :logs []}
             r1))
      (is (= {:id (:id r2)
              :meta {}
              :value [1 nil 1]
              :errors [{:message "oops" :bucket (:id err)}]
              :logs []}
             r2)
          "sequence-m collects every value and every error, tagged with its origin")))

  (testing "map-m applies monadic fn"
    (let [f (fn [x] (monad/pure (* x 2)))
          g (fn [_] (bucket/grab nil :errors [{:message "x"}]))
          r-ok (monad/map-m f [1 2])
          r-err (monad/map-m g [1 2])]
      (is (= {:id (:id r-ok)
              :meta {}
              :value [2 4]
              :errors []
              :logs []}
             r-ok))
      (is (= [nil nil] (:value r-err)))
      (is (= ["x" "x"] (map :message (:errors r-err)))
          "map-m collects the errors of every element"))))

(deftest kleisli-composition
  (testing ">> composes monadic fns"
    (let [f (fn [x] (monad/pure (+ x 1)))
          g (fn [x] (monad/pure (* x 3)))
          h (monad/>> f g)
          r (h 3)]
      (is (= {:id (:id r)
              :meta {}
              :value 12
              :errors []
              :logs []}
             r)
          ">> composes monadic functions left-to-right")))

  (testing ">> short-circuits on error"
    (let [bad (fn [_] (bucket/grab nil :errors [{:message "bad"}]))
          never (fn [_] (monad/pure :never))
          h (monad/>> bad never)
          r (h :x)]
      (is (= {:id (:id r)
              :meta {}
              :value nil
              :errors [{:message "bad"}]
              :logs []}
             r)
          ">> stops at first error without executing remaining functions")))

  (testing ">> takes one or more steps"
    (let [add1 (fn [x] (monad/pure (inc x)))]
      (is (= 2 (:value ((monad/>> add1) 1))))
      (is (= 4 (:value ((monad/>> add1 add1 add1) 1)))))))

(deftest options-map
  (let [options-map @#'bucket.core.monad/options-map]
    (testing "pairs after the value become a map"
      (is (= {:meta {:a 1} :name "n"} (options-map 1 [:meta {:a 1} :name "n"])))
      (is (= {} (options-map 1 [])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got one map after the value"
                            (options-map 1 [{:meta {:a 1}}]))
          "grab takes no lone options map: (grab :meta {...}) would be ambiguous"))
    (testing "unpaired options, :value and unknown options throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must come in key/value pairs" (options-map 1 [:meta])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a :value option" (options-map 1 [:value 2])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :nmae" (options-map 1 [:nmae "n"]))))))

(deftest value-option-message
  (is (= "grab: the value is the first argument, not a :value option. Write (grab x :meta ...), not (grab 1 :value x ...)"
         (@#'bucket.core.monad/value-option-message 1))))

(deftest lone-map-message
  (let [lone-map-message @#'bucket.core.monad/lone-map-message]
    (is (= (str "grab: options after the value come in key/value pairs, got one map after :meta. "
                "Write (grab x :meta {...}); to grab nil with options, write (grab nil :meta {...})")
           (lone-map-message :meta)))
    (is (re-find #"got one map after the value\." (lone-map-message "secret")) "values aren't printed")))
