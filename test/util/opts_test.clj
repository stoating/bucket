(ns util.opts-test
  (:require [clojure.test :refer [deftest is testing]]
            [util.opts :as opts]))

(deftest distance
  (let [distance @#'opts/distance]
    (is (= 0 (distance "name" "name")))
    (is (= 1 (distance "nme" "name")) "one insertion")
    (is (= 2 (distance "nmae" "name")) "a swap is two edits")
    (is (= 3 (distance "kitten" "sitting")))
    (is (= 4 (distance "" "name")))))

(deftest likely-typo?
  (let [likely-typo? @#'opts/likely-typo?]
    (is (likely-typo? "nmae" 2) "short names: up to 2 edits")
    (is (not (likely-typo? "nmae" 3)))
    (is (likely-typo? "max-string-length" 5) "long names: a third of the length")))

(deftest check!
  (testing "the message names the unknown keys, a suggestion and the allowed keys"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown options :nmae, :zzz \(:nmae -> did you mean :name\?\)\. Allowed: :meta, :name$"
                          (opts/check! "f" #{:name :meta} {:nmae 1 :zzz 2}))))
  (testing "no hint when nothing is close"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown option :zzz\. Allowed: :name$"
                          (opts/check! "f" #{:name} {:zzz 1}))))
  (is (= {:name 1} (opts/check! "f" #{:name} {:name 1}))))
