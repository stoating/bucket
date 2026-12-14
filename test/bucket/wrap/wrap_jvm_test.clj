(ns bucket.wrap.wrap-jvm-test
  "wrap's names for functions that only the JVM compiles to classes of their
   own: Java method values and local or anonymous functions. In babashka
   these are interpreted and named \"fn\" (see bucket.wrap.wrap-test)."
  (:require [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]))

(defn- traced-name [f & args]
  (subs (:value (first (:logs (apply wrap/wrap f args)))) 4))

(defn- make-anon [] (fn [x] x))
(defn- make-local [] (letfn [(price [x] x)] price))

(deftest wrap-names-functions
  (testing "Java method values"
    (is (= "Math/abs" (traced-name Math/abs -1)))
    (is (= "String/.toUpperCase" (traced-name String/.toUpperCase "a")))
    (is (= "StringBuilder/new" (traced-name StringBuilder/new "a"))))
  (testing "local and anonymous functions, named from their class"
    (is (= "bucket.wrap.wrap-jvm-test/make-anon/fn" (traced-name (make-anon) 1)))
    (is (= "bucket.wrap.wrap-jvm-test/price" (traced-name (make-local) 1)))
    (is (= "bucket.wrap.wrap-jvm-test/fn" (traced-name (fn [x] (inc x)) 1)))))
