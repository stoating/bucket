(ns bucket.core.type-jvm-test
  "bucket.core.type's failure rule for the JVM's own errors, which babashka
   can't create (see bucket.core.type-test for what holds in both)."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.wrap]
            [clojure.test :refer [deftest is testing]]))

(deftest failure-rule
  (testing "a stack overflow becomes a bucket error"
    (is (type/catchable? (StackOverflowError.))))
  (testing "the JVM's other errors are rethrown"
    (is (not (type/catchable? (OutOfMemoryError.))))
    (is (not (type/catchable? (InternalError.))))
    (is (not (type/catchable? (NoClassDefFoundError. "x"))))
    (is (not (type/catchable? (ExceptionInInitializerError. "x"))))))

(deftest interrupt?
  (is (true? (type/interrupt? (java.nio.channels.ClosedByInterruptException.)))
      "a channel closed by an interrupt"))

(deftest every-operation-applies-the-rule
  (let [oom (fn [& _] (throw (OutOfMemoryError. "fake")))]
    (testing "StackOverflowError becomes an error"
      (let [r (bucket.wrap/wrap (fn f [n] (inc (f n))) 1)]
        (is (instance? StackOverflowError (:exception (first (:errors r)))))))
    (testing "JVM errors are rethrown"
      (is (thrown? OutOfMemoryError (bucket.wrap/wrap oom 1)))
      (is (thrown? OutOfMemoryError ((bucket/bucketize oom) 1)))
      (is (thrown? OutOfMemoryError (bucket/stir-in (bucket/grab 1) oom)))
      (is (thrown? OutOfMemoryError (bucket/pass (bucket/grab 1) oom))))))

(deftest attempt
  (testing "what try-catching rethrows is rethrown"
    (is (thrown? OutOfMemoryError (type/attempt (fn [] (throw (OutOfMemoryError. "x"))))))))
