(ns test-helpers
  (:require [bucket.log.shape :as shape]
            [bucket.wrap.collect.stream :as stream]
            [bucket.spouts :as spouts]
            [clojure.java.io :as io]
            [clojure.test :refer [is]]))

(defn place
  "A traced call's place (bucket.wrap.entries/layout): a call at depth 0,
   its body at 1, called from no traced call, with `m` over it."
  [m]
  (merge {:call-depth 0 :body-depth 1 :caller nil :returned-inside (atom nil) :caller-returns nil} m))

(defn fill-trace
  "What fill collects while it runs (bucket.wrap.collect), with `m` over an empty one."
  [m]
  (merge {:logs (atom []) :opts {} :record-fn nil :seen (atom #{})} m))

(defn streaming-trace
  "A fill trace streaming into the atom `streamed`, as fill makes it from a :stream-fn."
  [streamed]
  (fill-trace {:stream (stream/streamer (fn [entry] (swap! streamed conj entry)))}))

(defn printed-logs
  "The log entries of `sink` (a bucket or a log vector) as spill prints them
   by default: through bucket.log/standard."
  [sink]
  (shape/default-log-fn (if (map? sink) (:logs sink) sink)))

(defn printed
  "The messages of `sink`'s logs as spill prints them by default."
  [sink]
  (mapv :value (printed-logs sink)))

(defn outputs
  "The lines the traced calls of `sink` printed."
  [sink]
  (->> (if (map? sink) (:logs sink) sink)
       (filter (fn [entry] (= :output (:kind entry))))
       (mapv :value)))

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

(defn without-skips
  "`bucket` without the :skip entries of its logs: for comparing what the
   bare operations return, which leave the skip of a failed bucket in the
   logs."
  [bucket]
  (update bucket :logs (fn [logs] (filterv (fn [entry] (not= :skip (:kind entry))) logs))))
