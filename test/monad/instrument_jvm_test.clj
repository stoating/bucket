(ns monad.instrument-jvm-test
  "monad.instrument with the JVM's own errors, which babashka can't create
   (see monad.instrument-test for the rest)."
  (:require [clojure.test :refer [deftest is testing]]
            [monad.instrument :as instrument]))

(deftest attempt
  (testing "errors propagate"
    (is (thrown? StackOverflowError (instrument/attempt (fn [] (throw (StackOverflowError.))))))))
