(ns schema-check
  "Checks every call of bucket's functions against its type (the
   {:malli/schema} on its defn) while the tests run, on the JVM and in
   babashka. A call that breaks one fails the test it was made in; the call
   itself goes on, so bucket's own checks still run. A test that misuses
   bucket on purpose wraps that call in `misusing`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t]
            [malli.core :as m]
            [malli.error :as me]
            [malli.instrument :as mi]))

(def ^:dynamic *misuse*
  "True while a test calls bucket wrongly on purpose."
  false)

(defn misusing
  "Call `thunk`, which breaks a type of bucket on purpose (to see bucket's own error), unchecked."
  [thunk]
  (binding [*misuse* true]
    (thunk)))

(defn- source-namespaces
  "The namespaces of the files under src/."
  []
  (->> (file-seq (io/file "src"))
       (map str)
       (filter (fn [path] (str/ends-with? path ".clj")))
       (map (fn [path] (-> path
                           (subs (count "src/"))
                           (str/replace #"\.clj$" "")
                           (str/replace "/" ".")
                           (str/replace "_" "-")
                           symbol)))
       sort))

(defn- typed-vars
  "Every var of `a-namespace`, private ones too, carrying a :malli/schema."
  [a-namespace]
  (->> (ns-interns a-namespace)
       vals
       (filter (fn [v] (:malli/schema (meta v))))))

(defn- register-var!
  [v]
  (let [{:keys [ns name malli/schema]} (meta v)]
    (m/-register-function-schema! (ns-name ns) name schema {})))

(defn- problem
  "What a broken call says: which function, which side, and why."
  [kind {:keys [fn-name input output args value]}]
  (if (= ::m/invalid-input kind)
    (str fn-name " was called with arguments that don't fit its type: "
         (pr-str (me/humanize (m/explain input args))))
    (str fn-name " returned a value that doesn't fit its type: "
         (pr-str (me/humanize (m/explain output value))))))

(defn- report
  [kind data]
  (when-not *misuse*
    (t/do-report {:type :fail
                  :message (problem kind data)
                  :expected (m/form (or (:input data) (:output data)))
                  :actual (if (= ::m/invalid-input kind) (:args data) (:value data))})))

(defn register!
  "Load bucket's namespaces and register each typed function's schema with malli."
  []
  (let [namespaces (source-namespaces)]
    (apply require namespaces)
    (run! register-var! (mapcat (comp typed-vars the-ns) namespaces))))

(defn instrument!
  "Load bucket's namespaces and check every call of a typed function from now on."
  []
  (register!)
  (mi/instrument! {:report report}))

(defn -main
  "Instrument, then run the tests as cognitect's test-runner does."
  [& args]
  (instrument!)
  (apply (requiring-resolve 'cognitect.test-runner/-main) args))
