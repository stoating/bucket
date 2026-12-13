(ns test-helpers
  (:require [bucket.spouts :as spouts]
            [clojure.java.io :as io]
            [clojure.test :refer [is]]))

(defn assert-no-error
  "Assert that a bucket response has no error. If there is an error,
   print error."
  [bucket]
  (is (empty? (spouts/drain-errors bucket))
      (str "Expected no errors but got " (pr-str (mapv :message (spouts/drain-errors bucket))))))

(defn assert-error
  "Assert that a bucket response has an error."
  ([bucket]
   (is (seq (spouts/drain-errors bucket)) "Expected an error but got none")))

(def test-temp-root
  "Where tests write files: a folder of this JVM's own under the system temp
   dir, so test runs leave nothing behind in the repository."
  (-> (System/getProperty "java.io.tmpdir")
      (io/file (str "bucket-test-" (.pid (java.lang.ProcessHandle/current))))
      str))

(defn- delete-recursively! [^java.io.File f]
  (when (.exists f)
    (when (.isDirectory f)
      (doseq [child (.listFiles f)]
        (delete-recursively! child)))
    (.delete f)))

(defn delete-test-temp!
  "Deletes the test folder and everything in it."
  []
  (delete-recursively! (io/file test-temp-root)))

(defn clean-test-temp!
  "Empties the test folder, creating it when it doesn't exist."
  []
  (delete-test-temp!)
  (doto (io/file test-temp-root)
    (.mkdirs)))

(defn clean-test-temp-fixture [f]
  (clean-test-temp!)
  (try
    (f)
    (finally (delete-test-temp!))))
