(ns bucket.monad-test
  "Tests of bucket.monad, the Bucket monad, one deftest per function: the
   standard calls first, then the edge cases. The laws are checked in one
   deftest of their own; the parts are tested in monad/."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.monad :as monad]
            [clojure.test :refer [deftest is testing]]
            [monad :as m]
            [monad.error :as error]
            [monad.writer :as writer]
            [schema-check :refer [misusing]]
            [test-helpers :refer [without-skips]])
  (:import [java.time Instant]))

(defn- untag [entries] (mapv (fn [x] (dissoc x :bucket)) entries))

(def l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "x"})

(deftest monad-with
  (testing "standard: bind catches a step's exception by default"
    (is (type/failed? (m/bind (monad/monad-with {}) (monad/pure 1) (fn [_] (throw (ex-info "boom" {})))))))
  (testing "standard: :catch? false lets it propagate"
    (is (thrown? clojure.lang.ExceptionInfo
                 (m/bind (monad/monad-with {:catch? false}) (monad/pure 1) (fn [_] (throw (ex-info "boom" {})))))))
  (testing "edge: a step returning a non-bucket is an error either way"
    (is (type/failed? (m/bind (monad/monad-with {:catch? false}) (monad/pure 1) (fn [_] 2))))))

(deftest instance
  (testing "standard: throw-error: a new failed bucket; a vector gives several errors"
    (let [one (error/throw-error monad/instance "bad")
          two (error/throw-error monad/instance ["bad" (ex-info "worse" {})])]
      (is (type/failed? one))
      (is (= ["bad"] (map :message (:errors one))))
      (is (= ["bad" "worse"] (map :message (:errors two))))))
  (testing "standard: catch-error: a success is returned as it is"
    (let [ok (monad/pure 1)]
      (is (= ok (error/catch-error monad/instance ok (fn [_] (monad/pure 2)))))))
  (testing "standard: catch-error: a failure is replaced by the handler's bucket, which gets the errors; nothing logged"
    (let [failed (monad/pure 1 :name "job" :errors ["bad"])
          recovered (error/catch-error monad/instance failed (fn [errors] (monad/pure (count errors))))]
      (is (= 1 (:value recovered)))
      (is (= [] (:errors recovered)))
      (is (= [] (:logs recovered)))
      (is (= [(:id failed) "job"] [(:id recovered) (:name recovered)]) "the failed bucket continues")))
  (testing "standard: tell: a new bucket holding nil and one log entry"
    (let [told (writer/tell monad/instance "hello")]
      (is (nil? (:value told)))
      (is (= [[:info "hello"]] (map (juxt :level :value) (:logs told))))))
  (testing "standard: tell: a map gives the entry's options"
    (let [[entry] (:logs (writer/tell monad/instance {:value "careful" :level :warning :depth 4}))]
      (is (= [:warning "careful" 4] ((juxt :level :value :depth) entry)))))
  (testing "edge: throw-error: an exception is recorded as caught (:thrown): instrument throws the ones it caught"
    (is (= [:reported :thrown]
           (->> (error/throw-error monad/instance ["bad" (ex-info "worse" {})])
                :errors
                (map :kind))))))

(deftest fail-fast-monad
  (testing "standard: the bare instance, naming the operation in its errors"
    (let [mon (@#'monad/fail-fast-monad "gather")]
      (is (= "gather" (:op mon)))
      (is (false? (:warn-on-skip? mon)))
      (is (= (str "gather: clojure.core/inc returned java.lang.Long, not a bucket. A step must return a bucket:"
                  " make a plain function a step with b/step or b/wrap")
             (-> (m/bind mon (bucket/grab 1) inc)
                 :errors
                 first
                 :message))))))

(deftest pure
  (testing "standard: pure wraps values and optional logs"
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
  (testing "standard: simple values wrapped"
    (let [monad-one (monad/pure 42)
          monad-two (monad/pure "hello")]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value "hello"
              :errors []
              :logs []}
             monad-two)
          "pure wraps values in monad structure")))
  (testing "standard: value with logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          monad-one (monad/pure {:a 1} :logs [l])]
      (is (= {:id (:id monad-one)
              :meta {}
              :value {:a 1}
              :errors []
              :logs [l]}
             monad-one)
          "pure includes logs when provided")))
  (testing "edge: explicit error bucket"
    (let [ex (ex-info "boom" {:k :v})
          l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :error :value "failed"}
          monad-one (monad/pure nil :logs [l] :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])]
      (is (= {:id (:id monad-one)
              :meta {}
              :value nil
              :errors [{:kind :reported :exception ex :message (ex-message ex)} {:kind :reported :message "ctx"}]
              :logs [l]}
             monad-one)
          "pure can create error buckets with explicit error parameter"))))

(deftest bind
  (testing "standard: bind chains values and accumulates logs"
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
  (testing "standard: single monadic step"
    (let [monad-one (monad/pure 5)
          res (monad/bind monad-one (fn [x] (monad/pure (* x 2))))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 5
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             res)
          "bind chains monadic computation")))
  (testing "standard: multiple bind steps chained"
    (let [monad-one (monad/pure "hi")
          res (-> monad-one
                  (monad/bind (fn [s] (monad/pure (str s " there"))))
                  (monad/bind (fn [s] (monad/pure (.toUpperCase s)))))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "hi"
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value "HI THERE"
              :errors []
              :logs []}
             res)
          "bind supports sequential monadic operations")))
  (testing "standard: logs accumulated through bind"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "a"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "b"}
          res (-> (monad/pure 5 :logs [l1])
                  (monad/bind (fn [x] (monad/pure (+ x 7) :logs [l2]))))]
      (is (= {:id (:id res)
              :meta {}
              :value 12
              :errors []
              :logs [l1 l2]}
             res)
          "bind concatenates logs from both steps")))
  (testing "edge: bind short-circuits on error"
    (let [err (bucket/grab nil :errors [{:message "boom"}])
          res (monad/bind err (fn [_] (monad/pure :never)))]
      (is (= err (without-skips res))
          "bind returns error immediately without executing function")))
  (testing "edge: error stops computation"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          res (monad/bind err (fn [_] (monad/pure :never)))]
      (is (= err (without-skips res))
          "bind short-circuits on error without calling function")))
  (testing "edge: error with prior logs retained"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "pre"}
          res (-> (monad/pure 1 :logs [l])
                  (monad/bind (fn [_] (bucket/grab nil :errors [{:message "boom"}]))))]
      (is (= {:id (:id res)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "boom"}]
              :logs [l]}
             res)
          "bind preserves logs from steps before error"))))

(deftest fmap
  (testing "standard: fmap transforms values and preserves logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          res (monad/fmap (monad/pure 5 :logs [l]) inc)]
      (is (= {:id (:id res)
              :meta {}
              :value 6
              :errors []
              :logs [l]}
             res)
          "fmap applies function to value while preserving logs")))
  (testing "standard: value transformed"
    (let [monad-one (monad/pure 10)
          result (monad/fmap monad-one (fn [x] (* x 2)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 20
              :errors []
              :logs []}
             result)
          "fmap applies function to wrapped value")))
  (testing "standard: logs preserved during transform"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "x"}
          monad-one (monad/pure "abc" :logs [l])
          result (monad/fmap monad-one count)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "abc"
              :errors []
              :logs [l]}
             monad-one))
      (is (= {:id (:id monad-one)
              :meta {}
              :value 3
              :errors []
              :logs [l]}
             result)
          "fmap preserves logs while transforming value")))
  (testing "edge: fmap short-circuits on error"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          res1 (monad/fmap err inc)
          res2 ((monad/lift inc) err)]
      (is (= err (without-skips res1)))
      (is (= err (without-skips res2))
          "fmap and lift propagate errors without applying function")))
  (testing "edge: error bypasses function"
    (let [err (bucket/grab nil :errors [{:message "bad"}])]
      (is (= err (without-skips (monad/fmap err inc)))
          "fmap short-circuits on error without applying function"))))

(deftest join
  (testing "standard: join flattens and merges logs"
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
  (testing "standard: values collected; all errors collected"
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
  (testing "standard: nested value flattened"
    (let [monad-one (monad/pure 42)
          monad-two (monad/pure monad-one)
          res (monad/join monad-two)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value {:id (:id monad-one)
                      :meta {}
                      :value 42
                      :errors []
                      :logs []}
              :errors []
              :logs []}
             monad-two))
      (is (= {:id (:id monad-two)
              :meta {}
              :value 42
              :errors []
              :logs []}
             res)
          "join extracts inner value from nested monad")))
  (testing "standard: logs merged outer then inner"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "outer"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "inner"}
          monad-one (monad/pure :ok :logs [l2])
          monad-two (monad/pure monad-one :logs [l1])
          res (monad/join monad-two)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value :ok
              :errors []
              :logs [l2]}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value {:id (:id monad-one)
                      :meta {}
                      :value :ok
                      :errors []
                      :logs [l2]}
              :errors []
              :logs [l1]}
             monad-two))
      (is (= {:id (:id monad-two)
              :meta {}
              :value :ok
              :errors []
              :logs [l1 l2]}
             res)
          "join concatenates outer logs before inner logs")))
  (testing "edge: outer error returned as-is"
    (let [err (bucket/grab nil :errors [{:message "boom"}])
          r (monad/join err)]
      (is (= err r)
          "join returns outer error without unwrapping")))
  (testing "edge: inner error surfaces with outer logs"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          inner (bucket/grab nil :errors [{:message "bad"}])
          res (monad/join (monad/pure inner :logs [l]))]
      (is (= {:id (:id res)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "bad"}]
              :logs [l]}
             res)
          "join surfaces inner error while preserving outer logs"))))

(deftest >>
  (testing "standard: >> composes monadic fns"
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
  (testing "standard: >> takes one or more steps"
    (let [add1 (fn [x] (monad/pure (inc x)))]
      (is (= 2 (:value ((monad/>> add1) 1))))
      (is (= 4 (:value ((monad/>> add1 add1 add1) 1))))))
  (testing "standard: two functions composed"
    (let [f (fn [x] (monad/pure (+ x 5)))
          g (fn [x] (monad/pure (* x 2)))
          h (monad/>> f g)
          r (h 3)]
      (is (= {:id (:id r)
              :meta {}
              :value 16
              :errors []
              :logs []}
             r)
          ">> composes monadic functions left-to-right")))
  (testing "standard: identity law with pure"
    (let [f (fn [x] (monad/pure (* x 2)))
          h (monad/>> f monad/pure)
          r1 (f 10)
          r2 (h 10)]
      (is (= (select-keys r1 [:value :errors :logs :meta])
             (select-keys r2 [:value :errors :logs :meta]))
          ">> f pure behaves the same as f alone")))
  (testing "edge: >> short-circuits on error"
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
  (testing "edge: first function error stops composition"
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
          ">> short-circuits on first error without calling subsequent functions"))))

(deftest recover
  (testing "standard: a failed bucket replaced by the handler's"
    (let [failed (monad/pure nil :errors ["a"])]
      (is (= 1 (:value (monad/recover failed (fn [_] (monad/pure 1)) {}))))))
  (testing "standard: a success passes through"
    (let [ok (monad/pure 2)]
      (is (= 2 (:value (monad/recover ok (fn [_] (monad/pure 1)) {}))))))
  (testing "edge: :recover-if that doesn't cover every error leaves it failed"
    (let [failed (monad/pure nil :errors ["a"])]
      (is (type/failed? (monad/recover failed (fn [_] (monad/pure 1)) {:recover-if (constantly false)})))))
  (testing "edge: options are checked"
    (let [failed (monad/pure nil :errors ["a"])]
      (is (type/bucket? (monad/recover failed (fn [_] (monad/pure 1)) {:meta-fn merge :recover-if map?})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"recover: :recover-if must be a function"
                            (misusing (fn [] (monad/recover failed (fn [_] (monad/pure 1)) {:recover-if 3})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"recover: unknown option :only"
                            (monad/recover failed (fn [_] (monad/pure 1)) {:only map?}))))))

(deftest check
  (testing "standard: a value the predicate accepts passes unchanged"
    (let [b (monad/pure 20)]
      (is (= b (monad/check b (fn [age] (>= age 18)) {})))))
  (testing "standard: a rejected value fails the bucket, :invalid"
    (let [checked (monad/check (monad/pure 15) (fn [age] (>= age 18)) {:message "too young"})]
      (is (= [[:invalid "too young"]] (map (juxt :kind :message) (:errors checked))))))
  (testing "edge: a failed bucket isn't checked"
    (let [failed (monad/pure nil :errors ["a"])]
      (is (= ["a"] (map :message (:errors (monad/check failed (fn [_] (throw (ex-info "never" {}))) {})))))))
  (testing "edge: options are checked"
    (let [b (monad/pure 1)]
      (is (= b (monad/check b pos? {:explain str :message "m"})))
      (is (type/bucket? (monad/check (monad/pure {}) :email {})) "keywords and sets are predicates too")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the predicate must be a function" (misusing (fn [] (monad/check b 1 {})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":explain must be a function" (misusing (fn [] (monad/check b pos? {:explain 1})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":message must be a string" (misusing (fn [] (monad/check b pos? {:message 1})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown" (monad/check b pos? {:when pos?}))))))

(deftest sequence-m
  (testing "standard: values collected in order into a new bucket"
    (let [ms [(monad/pure 1) (monad/pure 2) (monad/pure 3)]
          r (monad/sequence-m ms)]
      (is (not-any? #{(:id r)} (map :id ms)))
      (is (= {:id (:id r) :meta {} :value [1 2 3] :errors [] :logs []} r))))
  (testing "standard: logs accumulated from each item and tagged with its id"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "a"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "b"}
          m1 (monad/pure :x :logs [l1])
          m2 (monad/pure :y :logs [l2])
          r (monad/sequence-m [m1 m2])]
      (is (= [:x :y] (:value r)))
      (is (= [(assoc l1 :bucket (:id m1)) (assoc l2 :bucket (:id m2))] (:logs r)))))
  (testing "edge: all errors are collected and the result fails"
    (let [e1 (monad/pure nil :errors [{:message "bad"}])
          e2 (monad/pure nil :errors [{:message "worse"}])
          r (monad/sequence-m [(monad/pure 1) e1 (monad/pure 3) e2])]
      (is (type/failed? r))
      (is (= [{:kind :reported :message "bad" :bucket (:id e1)} {:kind :reported :message "worse" :bucket (:id e2)}] (:errors r)))
      (is (= [1 nil 3 nil] (:value r))))))

(deftest map-m
  (testing "standard: map-m applies monadic fn"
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
          "map-m collects the errors of every element")))
  (testing "standard: function applied to each element, logs gathered"
    (let [res (monad/map-m (fn [x] (monad/pure (* x 2) :logs [(assoc l :value (str "* " x))])) [1 2 3])]
      (is (= [2 4 6] (:value res)))
      (is (= [] (:errors res)))
      (is (= ["* 1" "* 2" "* 3"] (map :value (:logs res))))))
  (testing "edge: empty list handled"
    (let [res (monad/map-m monad/pure [])]
      (is (= {:id (:id res) :meta {} :value [] :errors [] :logs []} res))))
  (testing "edge: every failing element contributes, logs of all elements are kept"
    (let [f (fn [s]
              (if (= s "bad")
                (monad/pure nil :logs [l] :errors [{:message "boom"}])
                (monad/pure (str s "!") :logs [l])))
          res (monad/map-m f ["a" "bad" "c"])]
      (is (type/failed? res))
      (is (= [{:kind :reported :message "boom"}] (untag (:errors res))))
      (is (= ["a!" nil "c!"] (:value res)))
      (is (= [l l l] (untag (:logs res))))))
  (testing "edge: exceptions and non-bucket returns become errors of their element"
    (let [res (monad/map-m (fn [x] (if (= x 2) (throw (ex-info "two" {})) x)) [1 2])]
      (is (= 2 (count (:errors res))))
      (is (re-find #"must return a bucket" (:message (first (:errors res)))))
      (is (= "two" (:message (second (:errors res))))))))

(deftest lift-fail-fast
  (testing "standard: the generic monad/lift: a new bucket of f's result"
    (is (= 3 (:value (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab 1) (bucket/grab 2)])))))
  (testing "edge: only the first failed argument's errors, and no skip log"
    (let [result (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab nil :errors ["a"]) (bucket/grab nil :errors ["b"])])]
      (is (= ["a"] (map :message (:errors result))))
      (is (empty? (:logs result)))))
  (testing "edge: a non-bucket argument throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucketize: argument 2 is not a bucket"
                          (@#'monad/lift-fail-fast "bucketize" true + [(bucket/grab 1) 2])))))

(deftest lift-as
  (testing "standard: a function of plain values made a function of buckets, named for its errors"
    (let [lifted (monad/lift-as "plus" + {})]
      (is (= 3 (:value (lifted (bucket/grab 1) (bucket/grab 2)))))))
  (testing "edge: a failed argument fails the result"
    (let [lifted (monad/lift-as "plus" + {})]
      (is (type/failed? (lifted (bucket/grab nil :errors ["a"]) (bucket/grab 2)))))))

(deftest lift
  (testing "standard: lift composes like fmap"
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
  (testing "standard: lifted function applied"
    (let [f (monad/lift (fn [x] (str x "!")))
          r (f (monad/pure "A"))]
      (is (= {:id (:id r)
              :meta {}
              :value "A!"
              :errors []
              :logs []}
             r)
          "lift creates a monadic function from a regular function")))
  (testing "edge: lifted function on error"
    (let [err (bucket/grab nil :errors [{:message "nope"}])
          f (monad/lift inc)
          r (without-skips (f err))]
      (is (= err r)
          "lifted function short-circuits on error"))))

(deftest laws
  (testing "standard: pure a >>= f equals f a"
    (let [f (fn [x] (monad/pure (* x 2)))
          monad-one (monad/pure 21)
          left (monad/bind monad-one f)
          right (f 21)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 21
              :errors []
              :logs []}
             monad-one))
      (is (not= (:id left) (:id right)))
      (is (= (select-keys right [:value :errors :logs :meta])
             (select-keys left [:value :errors :logs :meta])))
      (is (= {:id (:id left)
              :meta {}
              :value 42
              :errors []
              :logs []}
             left)
          "left identity law: binding pure value to f is equivalent to applying f")))
  (testing "standard: m >>= pure equals m (success case)"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "ok"}
          monad-one (monad/pure {:a 1} :logs [l])
          r (monad/bind monad-one monad/pure)]
      (is (= (select-keys monad-one [:value :errors :logs :meta])
             (select-keys r [:value :errors :logs :meta])))
      (is (= {:id (:id r)
              :meta {}
              :value {:a 1}
              :errors []
              :logs [l]}
             r)
          "right identity law: binding to pure preserves the monad")))
  (testing "standard: (m >>= f) >>= g equals m >>= (λx. f x >>= g)"
    (let [monad-one (monad/pure 5)
          f (fn [x] (monad/pure (+ x 10)))
          g (fn [x] (monad/pure (* x 3)))
          left (-> monad-one
                   (monad/bind f)
                   (monad/bind g))
          right (monad/bind monad-one (fn [x] (monad/bind (f x) g)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value 5
              :errors []
              :logs []}
             monad-one))
      (is (= left right))
      (is (= {:id (:id left)
              :meta {}
              :value 45
              :errors []
              :logs []}
             left)
          "associativity law: order of bind operations doesn't affect value")))
  (testing "edge: left identity with logs and errors"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "run"}
          f-ok (fn [s] (monad/pure (str s "!") :logs [l]))
          f-bad (fn [_] (bucket/grab nil :errors [{:message "bad"}]))
          monad-one (monad/pure "x")
          monad-two (monad/pure :x)
          r-ok (monad/bind monad-one f-ok)
          r-bad (monad/bind monad-two f-bad)]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "x"
              :errors []
              :logs []}
             monad-one))
      (is (= {:id (:id monad-two)
              :meta {}
              :value :x
              :errors []
              :logs []}
             monad-two))
      (is (= {:id (:id r-ok)
              :meta {}
              :value "x!"
              :errors []
              :logs [l]}
             r-ok))
      (is (= (select-keys (f-bad :x) [:value :errors :logs :meta])
             (select-keys r-bad [:value :errors :logs :meta]))
          "left identity holds for both success and error cases")))
  (testing "edge: m >>= pure equals m (error case)"
    (let [err (bucket/grab nil :errors [{:message "bad"}])
          r (without-skips (monad/bind err monad/pure))]
      (is (= err r)
          "right identity holds for error cases")))
  (testing "edge: associativity with logs and errors"
    (let [l {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "step"}
          monad-one (monad/pure "ok")
          f (fn [s] (monad/pure (str s "1") :logs [l]))
          g (fn [_] (bucket/grab nil :errors [{:message "boom"}]))
          left (-> monad-one
                   (monad/bind f)
                   (monad/bind g))
          right (monad/bind monad-one (fn [x] (monad/bind (f x) g)))]
      (is (= {:id (:id monad-one)
              :meta {}
              :value "ok"
              :errors []
              :logs []}
             monad-one))
      (is (= left right))
      (is (= {:id (:id left)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "boom"}]
              :logs [l]}
             left)
          "associativity holds with logs and error handling"))))
