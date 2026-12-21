(ns bucket.spouts.emit-test
  "Tests of bucket.spouts.emit, printing and writing spill's parts, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.spouts.destination :as destination]
            [bucket.spouts.emit :as emit]
            [bucket.spouts.path :as path]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest to-stdout!
  (let [to-stdout! @#'emit/to-stdout!]
    (testing "standard: an EDN part under its header"
      (is (= "\n=== Bucket Value ===\n1\n" (with-out-str (to-stdout! :value "1\n")))))
    (testing "edge: logs have no header"
      (is (= "a line\n" (with-out-str (to-stdout! :logs "a line")))))))

(deftest to-file!
  (let [to-file! @#'emit/to-file!
        file (str th/test-temp-root "/x.log")]
    (testing "standard: writes the text and says where"
      (is (= (str "Logs written to: " file "\n") (with-out-str (to-file! :logs "a line" file))))
      (is (= "a line\n" (slurp file))))
    (testing "edge: an EDN part is written as it is"
      (with-out-str (to-file! :value "1\n" (str th/test-temp-root "/v.edn")))
      (is (= "1\n" (slurp (io/file th/test-temp-root "v.edn")))))))

(deftest emit-parts!
  (let [b (bucket/grab 1 :meta {:m 1})
        file {:parts [:meta] :format :json-lines :path (path/path :dir th/test-temp-root :name "b" :timestamp? false)}]
    (testing "standard: the stdout parts printed, the file parts written"
      (let [out (with-out-str (emit/emit-parts! b (destination/destination :stdout [:value]) file nil nil))]
        (is (str/includes? out "=== Bucket Value ==="))
        (is (str/includes? out "Meta written to:"))
        (is (= "{:m 1}\n" (slurp (io/file th/test-temp-root "b-meta.edn"))))))
    (testing "edge: no parts anywhere, nothing at all"
      (is (= "" (with-out-str (emit/emit-parts! b {:parts []} {:parts []} nil nil)))))))
