(ns bucket.log.secret.marked-jvm-test
  "The Secret type with print-dup, which only the JVM dispatches on a
   deftype (in babashka it throws: no method for sci's type); see
   marked-test for the rest."
  (:require [bucket.log.secret.marked :as marked]
            [clojure.test :refer [deftest is testing]]))

(deftest Secret
  (testing "edge: print-dup prints <redacted> too"
    (is (= "<redacted>" (binding [*print-dup* true] (pr-str (marked/->Secret "hunter2")))))))
