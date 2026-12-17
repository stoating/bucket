(ns bucket.log.secret-keys-test
  (:require [bucket :as bucket]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.pprint]
            [bucket.spouts.reserve]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed]]))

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
          (is (not (re-find #"abc" (second (printed resp))))))
        (secret/unflag-keys! ::token ::other)
        (is (= before secret/*secret-keys*))
        (finally
          (alter-var-root #'secret/*secret-keys* (constantly before)))))))

(deftest wrap-flagged-keys
  (testing "a flagged key is redacted from what wrap records"
    (let [resp (binding [secret/*secret-keys* #{:conn}]
                 (wrap/wrap (fn [m] (:n m)) (bucket/grab {:conn "db://x" :n 5})))]
      (is (= 5 (:value resp)))
      (is (= [{:conn '<redacted> :n 5}] (:value (second (:logs resp))))))))

(deftest marked-values
  (testing "a marked value prints as <redacted> everywhere and derefs to the value"
    (let [pw (secret/mark "hunter2")]
      (is (= "<redacted>" (pr-str pw) (str pw)))
      (is (= "{:pw <redacted>}\n" (with-out-str (clojure.pprint/pprint {:pw pw}))))
      (is (= "hunter2" @pw (secret/reveal pw)))
      (is (= "plain" (secret/reveal "plain")))
      (is (identical? pw (secret/mark pw)))
      (is (= pw (secret/mark "hunter2")))))
  (testing "with :unmark-args :auto wrap logs a marked argument as <redacted> and passes it unwrapped"
    (let [resp (wrap/wrap {:unmark-args :auto}
                          (fn [user pw] (str user ":" (count pw)))
                          (bucket/grab "ann") (bucket/grab (secret/mark "correct horse")))]
      (is (= "ann:13" (:value resp)))
      (is (= "args: [\"ann\" <redacted>]" (second (printed resp))))))
  (testing "by default it arrives marked; secret/reveal works either way"
    (let [resp (wrap/wrap (fn [user pw] (str user ":" (secret/secret? pw) ":" (count (secret/reveal pw))))
                          "ann" (secret/mark "correct horse"))]
      (is (= "ann:true:13" (:value resp)))))
  (testing "printed output inside a wrapped fn is redacted too"
    (let [resp (wrap/wrap (fn [pw] (println "using" pw) :ok) (bucket/grab (secret/mark "s3cret")))]
      (is (some (fn [x] (= "using <redacted>" (:value x))) (:logs resp))))))

(deftest redaction-in-printers
  (testing "flagged keys and marked values are hidden by bucket printing and serialization"
    (binding [secret/*secret-keys* #{:conn}]
      (let [b (bucket/grab {:conn "db://x" :token (secret/mark "t0k") :host "h"} :meta {:conn "m"})
            printed (with-out-str (bucket/print b :out :stdout))
            edn (bucket.spouts.reserve/serialize-bucket b :out :none)
            json (bucket.spouts.reserve/serialize-bucket b :format :json :out :none)]
        (doseq [s [printed edn json]]
          (is (not (re-find #"db://x|t0k|\"m\"" s)))
          (is (re-find #"\"h\"" s)))))))
