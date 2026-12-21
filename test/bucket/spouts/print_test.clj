(ns bucket.spouts.print-test
  "Tests of bucket.spouts.print, the whole bucket as text, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.error.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.spouts.print :as print]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest printable
  (testing "standard: the bucket, ready to print"
    (let [b (bucket/grab 1 :meta {:m 1})]
      (is (= b (print/printable b)))))
  (testing "edge: secrets redacted, lazy values unrealized"
    (let [p (print/printable (bucket/grab (map inc [1]) :meta {:token (secret/mark "t")}))]
      (is (= "<lazy, unrealized>" (pr-str (:value p))))
      (is (= secret/redacted (get-in p [:meta :token])))))
  (testing "edge: an error hiding strings shows its exception as class and message"
    (let [e (entry/hiding (entry/make (ex-info "pw hunter2" {})) #{"hunter2"})
          p (print/printable (bucket/grab nil :errors [e]))]
      (is (= {:class "clojure.lang.ExceptionInfo" :message "pw <redacted>"} (:exception (first (:errors p))))))))

(deftest text
  (testing "standard: EDN, readable back"
    (let [b (bucket/grab {:a 1} :name "n")]
      (is (= {:a 1} (:value (edn/read-string (print/text b)))))))
  (testing "edge: nothing is cut"
    (is (str/includes? (print/text (bucket/grab (vec (range 100)))) " 99]"))))
