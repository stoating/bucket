(ns bucket.util.vars-test
  "Tests of bucket.util.vars, finding a namespace's functions: the standard
   calls first, then the edge cases. The vars below are the namespace's
   fixtures, so function-vars has something to find."
  (:require [bucket.util.vars :as vars]
            [clojure.test :refer [deftest is testing]]))

(defn- private-fn [] :hidden)

(defmacro ^:no-doc a-macro [] nil)

(def a-value 3)

(defn public-fn [] :shown)

(deftest plain-function-var?
  (testing "standard: a public function"
    (is (true? (@#'vars/plain-function-var? #'public-fn))))
  (testing "edge: a value, a macro, a multimethod"
    (is (false? (@#'vars/plain-function-var? #'a-value)))
    (is (false? (@#'vars/plain-function-var? #'a-macro)))
    (is (false? (@#'vars/plain-function-var? #'clojure.core/print-method))))
  (testing "edge: an unbound var"
    (is (false? (@#'vars/plain-function-var? (intern *ns* (with-meta 'unbound-var {:private true})))))))

(deftest name-key
  (testing "standard: the var's name as a keyword, without the namespace"
    (is (= :public-fn (vars/name-key #'public-fn)))
    (is (= :parse-long (vars/name-key #'clojure.core/parse-long)))))

(deftest function-vars
  (testing "standard: the public functions, sorted by name (deftests are functions too)"
    (is (= [#'function-vars #'name-key #'plain-function-var? #'public-fn]
           (vars/function-vars 'bucket.util.vars-test))))
  (testing "edge: private functions are left out"
    (is (not-any? #{#'private-fn} (vars/function-vars 'bucket.util.vars-test))))
  (testing "edge: a namespace that isn't loaded throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace not.loaded is loaded; require it first"
                          (vars/function-vars 'not.loaded)))))
