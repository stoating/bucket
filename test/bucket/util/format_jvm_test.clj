(ns bucket.util.format-jvm-test
  "fn-name's naming from compiled classes, which only the JVM has: babashka
   interprets these functions (see bucket.util.format-test for what holds in both)."
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.util.format :as format]))

(defn- named-fn [x] x)

(defn- outer-fn []
  (fn [x] x))

(deftest fn-name
  (testing "standard: an anonymous fn made inside a named one"
    (is (= "bucket.util.format-jvm-test/outer-fn/fn" (format/fn-name (outer-fn))))))

(deftest class-pieces
  (let [class-pieces @#'format/class-pieces]
    (testing "standard: the namespace, then the enclosing names (still munged), without the compiler's suffixes"
      (is (= ["bucket.util.format-jvm-test" ["outer_fn" "fn"]]
             (update (class-pieces (outer-fn)) 1 vec))))
    (testing "edge: a Java class has only its name"
      (is (= ["java.lang.String" []]
             (update (class-pieces "a string") 1 vec))))))

(deftest name-from-class
  (let [name-from-class @#'format/name-from-class]
    (testing "standard: ns/name from a compiled function's class"
      (is (= "bucket.util.format-jvm-test/named-fn" (name-from-class named-fn))))
    (testing "edge: anything else is named by its class"
      (is (= "java.lang.String" (name-from-class "a string"))))
    (testing "edge: a Java method value"
      (is (= "Math/abs" (name-from-class Math/abs))))))
