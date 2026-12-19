(ns bucket.util.vars-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.util.vars :as vars]))

(defn- private-fn [] :hidden)

(defmacro ^:no-doc a-macro [] nil)

(def a-value 3)

(defn public-fn [] :shown)

(deftest plain-function-var?
  (is (true? (@#'vars/plain-function-var? #'public-fn)))
  (is (false? (@#'vars/plain-function-var? #'a-value)))
  (is (false? (@#'vars/plain-function-var? #'a-macro)))
  (is (false? (@#'vars/plain-function-var? #'clojure.core/print-method)) "a multimethod"))

(deftest name-key
  (is (= :public-fn (vars/name-key #'public-fn)))
  (is (= :parse-long (vars/name-key #'clojure.core/parse-long))))

(deftest function-vars
  (testing "the public functions, sorted by name"
    (is (= [#'function-vars #'name-key #'plain-function-var? #'public-fn]
           (vars/function-vars 'bucket.util.vars-test)))
    (is (not-any? #{#'private-fn} (vars/function-vars 'bucket.util.vars-test))))
  (testing "a namespace that isn't loaded throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace not.loaded is loaded"
                          (vars/function-vars 'not.loaded)))))
