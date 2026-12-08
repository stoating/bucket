(ns bucket.logging.secret-keys-test
  (:require [bucket :as bucket]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]))

(defrecord Conn [host password-ish])

(deftest redact-keys-walks-structures
  (testing "redacts flagged keys inside maps, vectors, sets and records"
    (is (= [{:a 1 :s secret/redacted}
            #{{:s secret/redacted}}
            (list {:x {:s secret/redacted}})]
           (secret/redact-keys [{:a 1 :s "x"} #{{:s "y"}} (list {:x {:s "z"}})] #{:s})))
    (let [r (secret/redact-keys (->Conn "h" "p") #{:password-ish})]
      (is (instance? Conn r))
      (is (= secret/redacted (:password-ish r)))))
  (testing "no flagged keys leaves data untouched"
    (let [data {:s "x"}]
      (is (identical? data (secret/redact-keys data #{})))))
  (testing "string and keyword keys are distinct"
    (is (= {"s" "x" :s secret/redacted}
           (secret/redact-keys {"s" "x" :s "y"} #{:s})))))

(deftest flag-keys-globally
  (testing "flag-keys! / unflag-keys! manage the global set"
    (let [before secret/*secret-keys*]
      (try
        (secret/flag-keys! ::token ::other)
        (is (contains? secret/*secret-keys* ::token))
        (let [resp (wrap/wrap (fn [m] (count m)) (bucket/grab {::token "abc" :n 1}))]
          (is (= 2 (:value resp)))
          (is (not (re-find #"abc" (:value (second (:logs resp)))))))
        (secret/unflag-keys! ::token ::other)
        (is (= before secret/*secret-keys*))
        (finally
          (alter-var-root #'secret/*secret-keys* (constantly before)))))))

(deftest wrap-secret-keys-option
  (testing ":secret-keys on wrap accepts any collection"
    (let [resp (wrap/wrap (fn [m] (:n m)) {:secret-keys [:conn]} (bucket/grab {:conn "db://x" :n 5}))]
      (is (= 5 (:value resp)))
      (is (= "args: [{:conn <redacted>, :n 5}]" (:value (second (:logs resp))))))))
