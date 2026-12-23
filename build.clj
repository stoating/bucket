(ns build
  "Build and release bucket to Clojars.

   clojure -T:build jar      build target/bucket-<version>.jar and its pom
   clojure -T:build deploy   build, then upload to Clojars

   deploy reads the Clojars credentials from CLOJARS_USERNAME and
   CLOJARS_PASSWORD (a deploy token, not the account password)."
  (:require [clojure.tools.build.api :as b]
            [deps-deploy.deps-deploy :as dd]))

(def lib 'io.github.stoating/bucket)
(def version "0.2.0")

(def class-dir "target/classes")
(def jar-file (format "target/%s-%s.jar" (name lib) version))
(def repository "https://github.com/stoating/bucket")

(def pom-data
  "What the pom says beyond the coordinates and dependencies."
  [[:description "A beginner-friendly monad that carries a value with its logs, errors and metadata."]
   [:url repository]
   [:licenses
    [:license
     [:name "MIT License"]
     [:url "https://opensource.org/license/mit"]]]])

(defn- clean [_]
  (b/delete {:path "target"}))

(defn jar
  "Build the jar: the sources under src/ and a pom listing deps.edn's :deps."
  [_]
  (clean nil)
  (let [basis (b/create-basis {:project "deps.edn"})]
    (b/write-pom {:class-dir class-dir
                  :lib lib
                  :version version
                  :basis basis
                  :src-dirs ["src"]
                  :scm {:url repository
                        :connection "scm:git:https://github.com/stoating/bucket.git"
                        :tag (str "v" version)}
                  :pom-data pom-data})
    (b/copy-dir {:src-dirs ["src" "resources"]
                 :target-dir class-dir})
    (b/copy-file {:src "LICENSE"
                  :target (str class-dir "/META-INF/LICENSE")})
    (b/jar {:class-dir class-dir
            :jar-file jar-file})
    (println "built" jar-file)))

(defn deploy
  "Build the jar, then upload it and its pom to Clojars."
  [_]
  (jar nil)
  (dd/deploy {:installer :remote
              :artifact jar-file
              :pom-file (b/pom-path {:lib lib
                                     :class-dir class-dir})}))
