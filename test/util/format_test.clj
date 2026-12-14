(ns util.format-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [util.format :as format]))

(defn- named-fn [x] x)

(defn- outer-fn []
  (fn [x] x))

(deftest fn-name
  (testing "a var's function"
    (is (= "clojure.core/inc" (format/fn-name inc)))
    (is (= "clojure.core//" (format/fn-name /))))
  (testing "a function defined in this namespace"
    (is (= "util.format-test/named-fn" (format/fn-name named-fn))))
  (testing "an anonymous fn made inside a named one"
    (is (= "util.format-test/outer-fn/fn" (format/fn-name (outer-fn)))))
  (testing ":name metadata wins"
    (is (= "custom" (format/fn-name (with-meta (fn [x] x) {:name "custom"}))))))

(deftest generated-piece?
  (let [generated-piece? @#'format/generated-piece?]
    (is (true? (generated-piece? "eval123")))
    (is (false? (generated-piece? "outer")))
    (is (false? (generated-piece? "evaluate")))))

(deftest class-pieces
  (let [class-pieces @#'format/class-pieces]
    (testing "the namespace, then the enclosing names (still munged), without the compiler's suffixes"
      (is (= ["util.format-test" ["outer_fn" "fn"]]
             (update (class-pieces (outer-fn)) 1 vec))))
    (testing "a Java class has only its name"
      (is (= ["java.lang.String" []]
             (update (class-pieces "a string") 1 vec))))))

(deftest local-fn-name
  (let [local-fn-name @#'format/local-fn-name]
    (is (= "my.ns/total" (local-fn-name "my.ns" ["total"])))
    (is (= "my.ns/outer/fn" (local-fn-name "my.ns" ["outer" "fn"])) "an anonymous fn inside outer")
    (is (= "my.ns/fn" (local-fn-name "my.ns" ["fn"])) "an anonymous fn at the top")
    (is (= "my.ns/a-b" (local-fn-name "my.ns" ["a_b"])) "demunged")))

(deftest name-from-class
  (let [name-from-class @#'format/name-from-class]
    (is (= "util.format-test/named-fn" (name-from-class named-fn)))
    (is (= "java.lang.String" (name-from-class "a string")) "anything else is named by its class")))

(deftest pretty-text
  (is (= "{:a 1}\n" (format/pretty-text {:a 1})))
  (is (str/includes? (format/pretty-text (vec (range 40))) "\n ") "long values break across lines"))

(deftest filename
  (is (= "job.edn" (format/filename "job" :ext "edn")))
  (is (= "meta.edn" (format/filename nil :type "meta" :ext "edn")) "no name: named after its type")
  (is (re-matches #"\d{15}-job\.edn" (format/filename "job" :timestamp? true :ext "edn"))))
