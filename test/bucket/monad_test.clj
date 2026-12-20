(ns bucket.monad-test
  (:require [test-helpers :refer [without-skips]]
            [bucket :as bucket]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [bucket.monad :as monad]
            [bucket.core.type :as type]
            [monad :as m]
            [monad.error :as error]
            [monad.writer :as writer])
  (:import [java.time Instant]))

(deftest pure-and-bind
  (testing "pure wraps values and optional logs"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "note"}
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
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "first"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "second"}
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
      (is (= err (without-skips res))
          "bind returns error immediately without executing function"))))

(deftest fmap-and-lift
  (testing "fmap transforms values and preserves logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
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
      (is (= err (without-skips res1)))
      (is (= err (without-skips res2))
          "fmap and lift propagate errors without applying function"))))

(deftest join-sequence-and-mapm
  (testing "join flattens and merges logs"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "outer"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "inner"}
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
              :errors [{:kind :reported :message "oops" :bucket (:id err)}]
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
          r (without-skips (h :x))]
      (is (= {:id (:id r)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "bad"}]
              :logs []}
             r)
          ">> stops at first error without executing remaining functions")))

  (testing ">> takes one or more steps"
    (let [add1 (fn [x] (monad/pure (inc x)))]
      (is (= 2 (:value ((monad/>> add1) 1))))
      (is (= 4 (:value ((monad/>> add1 add1 add1) 1)))))))

(deftest throw-error
  (testing "a new failed bucket; a vector gives several errors"
    (let [one (error/throw-error monad/instance "bad")
          two (error/throw-error monad/instance ["bad" (ex-info "worse" {})])]
      (is (type/failed? one))
      (is (= ["bad"] (map :message (:errors one))))
      (is (= ["bad" "worse"] (map :message (:errors two))))))
  (testing "an exception is recorded as caught (:thrown): instrument throws the ones it caught"
    (is (= [:reported :thrown]
           (->> (error/throw-error monad/instance ["bad" (ex-info "worse" {})])
                :errors
                (map :kind))))))

(deftest catch-error
  (testing "a success is returned as it is"
    (let [ok (monad/pure 1)]
      (is (= ok (error/catch-error monad/instance ok (fn [_] (monad/pure 2)))))))

  (testing "a failure is replaced by the handler's bucket, which gets the errors; nothing logged"
    (let [failed (monad/pure 1 :name "job" :errors ["bad"])
          recovered (error/catch-error monad/instance failed (fn [errors] (monad/pure (count errors))))]
      (is (= 1 (:value recovered)))
      (is (= [] (:errors recovered)))
      (is (= [] (:logs recovered)))
      (is (= [(:id failed) "job"] [(:id recovered) (:name recovered)]) "the failed bucket continues"))))

(deftest tell
  (testing "a new bucket holding nil and one log entry"
    (let [told (writer/tell monad/instance "hello")]
      (is (nil? (:value told)))
      (is (= [[:info "hello"]] (map (juxt :level :value) (:logs told))))))
  (testing "a map gives the entry's options"
    (let [[entry] (:logs (writer/tell monad/instance {:value "careful" :level :warning :depth 4}))]
      (is (= [:warning "careful" 4] ((juxt :level :value :depth) entry))))))

(deftest monad-with-catch
  (testing "bind catches a step's exception by default"
    (is (type/failed? (m/bind (monad/monad-with {}) (monad/pure 1) (fn [_] (throw (ex-info "boom" {})))))))
  (testing ":catch? false lets it propagate"
    (is (thrown? clojure.lang.ExceptionInfo
                 (m/bind (monad/monad-with {:catch? false}) (monad/pure 1) (fn [_] (throw (ex-info "boom" {})))))))
  (testing "a step returning a non-bucket is an error either way"
    (is (type/failed? (m/bind (monad/monad-with {:catch? false}) (monad/pure 1) (fn [_] 2))))))

(deftest recover-options
  (let [failed (monad/pure nil :errors ["a"])]
    (is (type/bucket? (monad/recover failed (fn [_] (monad/pure 1)) {:meta-fn merge :recover-if map?})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"recover: :recover-if must be a function"
                          (misusing (fn [] (monad/recover failed (fn [_] (monad/pure 1)) {:recover-if 3})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"recover: unknown option :only"
                          (monad/recover failed (fn [_] (monad/pure 1)) {:only map?})))))

(deftest fail-fast-monad
  (testing "the bare instance, naming the operation in its errors"
    (let [mon (@#'monad/fail-fast-monad "gather")]
      (is (= "gather" (:op mon)))
      (is (false? (:warn-on-skip? mon)))
      (is (= (str "gather: clojure.core/inc returned java.lang.Long, not a bucket. A step must return a bucket:"
                  " make a plain function a step with b/step or b/wrap")
             (-> (m/bind mon (bucket/grab 1) inc)
                 :errors
                 first
                 :message))))))

(deftest lift-fail-fast
  (testing "the generic monad/lift: a new bucket of f's result"
    (is (= 3 (:value (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab 1) (bucket/grab 2)])))))
  (testing "only the first failed argument's errors, and no skip log"
    (let [result (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab nil :errors ["a"]) (bucket/grab nil :errors ["b"])])]
      (is (= ["a"] (map :message (:errors result))))
      (is (empty? (:logs result)))))
  (testing "a non-bucket argument throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucketize: argument 2 is not a bucket"
                          (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab 1) 2])))))

(deftest check-options
  (let [b (monad/pure 1)]
    (is (= b (monad/check b pos? {:explain str :message "m"})))
    (is (type/bucket? (monad/check (monad/pure {}) :email {})) "keywords and sets are predicates too")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the predicate must be a function" (misusing (fn [] (monad/check b 1 {})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":explain must be a function" (misusing (fn [] (monad/check b pos? {:explain 1})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":message must be a string" (misusing (fn [] (monad/check b pos? {:message 1})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown" (monad/check b pos? {:when pos?})))))
