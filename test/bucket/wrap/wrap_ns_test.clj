(ns bucket.wrap.wrap-ns-test
  (:require [bucket :as bucket]
            [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]
            [test-helpers :refer [printed]]))

(defn add [x y] (+ x y))

(defn add-one [x] (+ x 1))

(deftest wrap-ns
  (testing "a map from each public function's name to the function, wrapped"
    (let [string-steps (wrap/wrap-ns 'clojure.string)
          resp ((:upper-case string-steps) "pear")]
      (is (= "PEAR" (:value resp)))
      (is (= ["--> clojure.string/upper-case" "args: [\"pear\"]" "returning: \"PEAR\"" "<-- clojure.string/upper-case"]
             (printed resp)))))
  (testing "options apply to every function"
    (is (thrown? NullPointerException
                 ((:upper-case (wrap/wrap-ns {:throw-if any?} 'clojure.string)) nil))))
  (testing "the namespace itself is unchanged"
    (wrap/wrap-ns 'bucket.wrap.wrap-ns-test)
    (is (= 3 (add 1 2))))
  (testing "a step for pass"
    (is (= 2 (:value (bucket/pass (bucket/grab 1) (:add-one (wrap/wrap-ns 'bucket.wrap.wrap-ns-test)))))))
  (testing "it calls through the var, so a later redefinition is used"
    (let [steps (wrap/wrap-ns 'bucket.wrap.wrap-ns-test)]
      (with-redefs [add-one (fn [x] (+ x 100))]
        (is (= 101 (:value ((:add-one steps) 1)))))))
  (testing "misuse throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap-ns: expected a namespace name"
                          (misusing (fn [] (wrap/wrap-ns "clojure.string")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                          (wrap/wrap-ns {:log-arg? false} 'clojure.string)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no namespace not.loaded is loaded"
                          (wrap/wrap-ns 'not.loaded)))))
