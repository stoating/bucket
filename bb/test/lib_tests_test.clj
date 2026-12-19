(ns lib-tests-test
  (:require [clojure.test :refer [deftest is]]
            [lib-tests]))

(deftest jvm-only?
  (is (true? (@#'lib-tests/jvm-only? "test/bucket/util/format_jvm_test.clj")))
  (is (false? (@#'lib-tests/jvm-only? "test/bucket/util/format_test.clj"))))

(deftest path->ns
  (is (= 'bucket.core.type-test
         (@#'lib-tests/path->ns "test" "test/bucket/core/type_test.clj"))))

(deftest test-namespaces
  (let [namespaces (lib-tests/test-namespaces "test")]
    (is (some #{'bucket.core.type-test} namespaces))
    (is (not-any? #{'bucket.core.type-jvm-test} namespaces))))
