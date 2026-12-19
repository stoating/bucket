(ns bucket.util.format-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [bucket.util.format :as format]))

(defn- named-fn [x] x)

(deftest fn-name
  (testing "a var's function"
    (is (= "clojure.core/inc" (format/fn-name inc)))
    (is (= "clojure.core//" (format/fn-name /))))
  (testing "a function defined in this namespace"
    (is (= "bucket.util.format-test/named-fn" (format/fn-name named-fn))))
  (testing ":name metadata wins"
    (is (= "custom" (format/fn-name (with-meta (fn [x] x) {:name "custom"}))))))

(deftest generated-piece?
  (let [generated-piece? @#'format/generated-piece?]
    (is (true? (generated-piece? "eval123")))
    (is (false? (generated-piece? "outer")))
    (is (false? (generated-piece? "evaluate")))))

(deftest local-fn-name
  (let [local-fn-name @#'format/local-fn-name]
    (is (= "my.ns/total" (local-fn-name "my.ns" ["total"])))
    (is (= "my.ns/outer/fn" (local-fn-name "my.ns" ["outer" "fn"])) "an anonymous fn inside outer")
    (is (= "my.ns/fn" (local-fn-name "my.ns" ["fn"])) "an anonymous fn at the top")
    (is (= "my.ns/a-b" (local-fn-name "my.ns" ["a_b"])) "demunged")))

(deftest interpreted?
  (let [interpreted? @#'format/interpreted?]
    (testing "a function defined here is interpreted only in babashka"
      (is (= (some? (System/getProperty "babashka.version"))
             (interpreted? named-fn))))
    (testing "clojure.core is compiled everywhere"
      (is (false? (interpreted? inc))))))

(deftest var-holding
  (let [var-holding @#'format/var-holding]
    (is (= #'bucket.util.format-test/named-fn (var-holding named-fn)))
    (is (nil? (var-holding (fn [x] x))) "no var holds an anonymous fn")))

(deftest name-from-var
  (let [name-from-var @#'format/name-from-var]
    (is (= "bucket.util.format-test/named-fn" (name-from-var named-fn)))
    (is (= "fn" (name-from-var (fn [x] x))) "no var holds it")))

(deftest pretty-text
  (is (= "{:a 1}\n" (format/pretty-text {:a 1})))
  (is (str/includes? (format/pretty-text (vec (range 40))) "\n ") "long values break across lines"))

(deftest filename
  (is (= "job.edn" (format/filename "job" {:ext "edn"})))
  (is (= "meta.edn" (format/filename nil {:type "meta" :ext "edn"})) "no name: named after its type")
  (is (re-matches #"\d{15}-job\.edn" (format/filename "job" {:timestamp? true :ext "edn"}))))
