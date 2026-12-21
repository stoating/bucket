(ns bucket.wrap.trace-test
  "Tests of bucket.wrap.trace, tracing vars, one deftest per var: the
   standard calls first, then the edge cases. trace!, untrace! and fill,
   which use them, are tested in wrap_test."
  (:require [bucket.wrap :as wrap]
            [bucket.wrap.trace :as trace]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :refer [printed]]))

(defn total [xs] (reduce + xs))
(defn report [xs] (str "total=" (total xs)))
(defmacro a-macro [x] x)
(def a-number 3)
(defprotocol Shaped (area [s]))
(declare unbound-fn)

(use-fixtures :each (fn [t] (try (t) (finally (wrap/untrace!)))))

(deftest tracer-namespaces
  (testing "standard: bucket's and monad's own namespaces"
    (is (contains? @#'trace/tracer-namespaces 'bucket))
    (is (contains? @#'trace/tracer-namespaces 'bucket.wrap.trace))
    (is (contains? @#'trace/tracer-namespaces 'monad)))
  (testing "edge: not a test namespace named like them"
    (is (not (contains? @#'trace/tracer-namespaces 'bucket.wrap.trace-test)))
    (is (not (contains? @#'trace/tracer-namespaces 'bucketeer)))))

(deftest own-namespace?
  (let [own-namespace? @#'trace/own-namespace?]
    (testing "standard: the tracer's own and clojure.*"
      (is (true? (own-namespace? 'bucket.wrap)))
      (is (true? (own-namespace? 'clojure.string))))
    (testing "edge: a user namespace"
      (is (false? (own-namespace? 'bucket.wrap.trace-test))))))

(deftest traceable?
  (let [traceable? @#'trace/traceable?]
    (testing "standard: a plain function's var"
      (is (true? (traceable? #'total))))
    (testing "edge: macros, values, protocol functions, unbound vars, clojure.core, bucket's own"
      (is (false? (traceable? #'a-macro)))
      (is (false? (traceable? #'a-number)))
      (is (false? (traceable? #'area)))
      (is (false? (traceable? #'unbound-fn)))
      (is (false? (traceable? #'clojure.core/map)))
      (is (false? (traceable? #'wrap/wrap)))
      (is (false? (traceable? total)) "the function, not its var"))))

(deftest namespace-target?
  (let [namespace-target? @#'trace/namespace-target?]
    (testing "standard: a symbol or a namespace"
      (is (true? (namespace-target? 'bucket.wrap.trace-test)))
      (is (true? (namespace-target? *ns*))))
    (testing "edge: a var or a string"
      (is (false? (namespace-target? #'total)))
      (is (false? (namespace-target? "bucket.wrap.trace-test"))))))

(deftest interned-vars-of
  (let [interned-vars-of @#'trace/interned-vars-of
        vars (set (interned-vars-of 'bucket.wrap.trace-test))]
    (testing "standard: every var interned in the namespace, macros too"
      (is (contains? vars #'total))
      (is (contains? vars #'a-macro)))
    (testing "edge: a symbol and a namespace object name the same namespace"
      (is (= vars (set (interned-vars-of (the-ns 'bucket.wrap.trace-test))))))))

(deftest traceable-vars-of
  (let [traceable-vars-of @#'trace/traceable-vars-of]
    (testing "standard: only the traceable ones"
      (let [vars (set (traceable-vars-of 'bucket.wrap.trace-test))]
        (is (contains? vars #'total))
        (is (not (contains? vars #'a-macro)))
        (is (not (contains? vars #'a-number)))))
    (testing "edge: the tracer's own namespaces throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace!: can't trace bucket.wrap"
                            (traceable-vars-of 'bucket.wrap))))
    (testing "edge: a namespace not loaded throws"
      (is (thrown? Exception (traceable-vars-of 'not.loaded))))))

(deftest target->vars
  (testing "standard: a var, or a namespace's traceable vars"
    (is (= [#'total] (trace/target->vars #'total)))
    (is (some #{#'report} (trace/target->vars 'bucket.wrap.trace-test))))
  (testing "edge: a var is taken as it is (trace-var! checks it)"
    (is (= [#'a-macro] (trace/target->vars #'a-macro))))
  (testing "edge: anything else throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace!: expected a var or a namespace, got java.lang.String"
                          (misusing (fn [] (trace/target->vars "x")))))))

(deftest restorable-vars
  (testing "standard: the var, or every var of a namespace"
    (is (= [#'total] (trace/restorable-vars #'total)))
    (is (contains? (set (trace/restorable-vars 'bucket.wrap.trace-test)) #'report))))

(deftest tracing
  (testing "standard: each traced var's original function"
    (trace/trace-var! #'total)
    (is (= [#'total] (keys @@#'trace/tracing)))
    (is (= "total=6" (report [1 2 3])) "the original is still called outside fill")))

(deftest var-name
  (testing "standard: namespace/name"
    (is (= "bucket.wrap.trace-test/total" (@#'trace/var-name #'total)))))

(deftest traced-fn
  (let [f (@#'trace/traced-fn #'total total)]
    (testing "standard: calls the original outside fill, named after the var"
      (is (= 3 (f [1 2])))
      (is (= {:name "bucket.wrap.trace-test/total"} (meta f))))
    (testing "standard: inside fill, the call is recorded"
      (is (= "--> bucket.wrap.trace-test/total" (first (printed (wrap/fill f [1 2]))))))))

(deftest traced?
  (testing "standard: true once traced"
    (trace/trace-var! #'total)
    (is (true? (trace/traced? #'total))))
  (testing "edge: false otherwise"
    (is (false? (trace/traced? #'report)))))

(deftest trace-var!
  (testing "standard: the var holds a traced function; the var is returned"
    (is (= #'total (trace/trace-var! #'total)))
    (is (= "bucket.wrap.trace-test/total" (:name (meta total)))))
  (testing "edge: a var that can't be traced throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace!: #'bucket.wrap.trace-test/a-macro can't be traced"
                          (trace/trace-var! #'a-macro)))))

(deftest untrace-var!
  (testing "standard: the original function put back"
    (let [original total]
      (trace/trace-var! #'total)
      (is (= #'total (trace/untrace-var! #'total)))
      (is (identical? original total))
      (is (false? (trace/traced? #'total))))))

(deftest traced-vars
  (testing "standard: the vars traced now"
    (trace/trace-var! #'total)
    (trace/trace-var! #'report)
    (is (= #{#'total #'report} (trace/traced-vars))))
  (testing "edge: none"
    (wrap/untrace!)
    (is (= #{} (trace/traced-vars)))))
