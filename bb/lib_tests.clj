(ns lib-tests
  "Run the library's test suite under babashka, to check bucket loads and
   behaves the same there. The *_jvm_test.clj files are skipped: they test
   what only the JVM has (its own errors, names of compiled classes)."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :as t]))

(defn- jvm-only?
  "True for a test file that babashka can't run."
  [path]
  (str/ends-with? (str path) "_jvm_test.clj"))

(defn- path->ns
  "The namespace symbol of the test file at `path`, relative to `root`:
   test/bucket/core/type_test.clj -> bucket.core.type-test."
  [root path]
  (-> (fs/relativize root path)
      str
      (str/replace #"\.clj$" "")
      (str/replace "/" ".")
      (str/replace "_" "-")
      symbol))

(defn test-namespaces
  "The namespaces of the test files under `root` that babashka runs."
  [root]
  (->> (fs/glob root "**_test.clj")
       (remove jvm-only?)
       (map (partial path->ns root))
       sort))

(defn -main
  "Load and run the test namespaces under test/; exit 1 when a test fails."
  [& _]
  (let [namespaces (test-namespaces "test")]
    (apply require namespaces)
    (let [{:keys [fail error]} (apply t/run-tests namespaces)]
      (when (pos? (+ fail error))
        (System/exit 1)))))
