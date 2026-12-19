(ns agent-config
  "Connects a coding agent to clojure-mcp in this repository.

   No agent config is committed: each developer creates the files for the
   agents they use, in the devenv shell:

     agent-config claude codex

   Every agent starts the same server, `clojure -X:mcp` (the :mcp alias in
   deps.edn), which finds the project nREPL through .nrepl-port. An existing
   config file keeps its other settings and servers."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def server-name "clojure-mcp")

(def json-server
  "clojure-mcp as a JSON config entry. It has no \"type\": Claude Code calls a
   local server \"stdio\" and Copilot CLI calls it \"local\", and both assume
   it when a command is given."
  {"command" "clojure"
   "args" ["-X:mcp"]})

(def toml-header (str "[mcp_servers." server-name "]"))

(def toml-section
  (str toml-header "\n"
       "command = \"clojure\"\n"
       "args = [\"-X:mcp\"]\n"))

(def agents
  "Each agent's config file, relative to the repository root, and its format.
   Claude Code and Copilot CLI read the same file."
  {"claude"  {:file ".mcp.json"             :format :json}
   "copilot" {:file ".mcp.json"             :format :json}
   "gemini"  {:file ".gemini/settings.json" :format :json}
   "codex"   {:file ".codex/config.toml"    :format :toml}})

(defn- parse-json
  "The JSON config in `text`, or an empty one when there is no text."
  [text]
  (if (str/blank? text)
    {}
    (json/parse-string text)))

(defn has-server?
  "True when the config `text` already starts clojure-mcp."
  [format text]
  (case format
    :json (= json-server (get-in (parse-json text) ["mcpServers" server-name]))
    :toml (str/includes? text toml-header)))

(defn- json-with-server
  "The JSON config `text` with clojure-mcp set under mcpServers."
  [text]
  (-> (parse-json text)
      (assoc-in ["mcpServers" server-name] json-server)
      (json/generate-string {:pretty true})
      (str "\n")))

(defn- toml-with-server
  "The TOML config `text` with clojure-mcp's section appended."
  [text]
  (if (str/blank? text)
    toml-section
    (str (str/trimr text) "\n\n" toml-section)))

(defn with-server
  "The config `text`, in `format`, changed to start clojure-mcp."
  [format text]
  (case format
    :json (json-with-server text)
    :toml (toml-with-server text)))

(defn- read-text
  "The content of the file at `path`, or \"\" when there is none."
  [path]
  (if (fs/exists? path)
    (slurp (fs/file path))
    ""))

(defn- write-config!
  "Writes `text` to the file at `path`, creating its directory. A symlink
   there is replaced by a plain file rather than written through: devenv
   links the configs it generates into the read-only Nix store."
  [path text]
  (fs/create-dirs (fs/parent (fs/absolutize path)))
  (when (fs/sym-link? path)
    (fs/delete path))
  (spit (fs/file path) text))

(defn configure!
  "Adds clojure-mcp to `agent`'s config file under the directory `root`.
   Returns a line saying what it did."
  [root agent]
  (let [{:keys [file format]} (get agents agent)
        path (fs/path root file)
        current (read-text path)]
    (if (has-server? format current)
      (str agent ": " file " already starts clojure-mcp")
      (do (write-config! path (with-server format current))
          (str agent ": added clojure-mcp to " file)))))

(defn usage []
  (str "Usage: agent-config <agent> ...\n"
       "Agents: " (str/join ", " (sort (keys agents)))))

(defn- repository-root
  "The directory of the bb.edn this runs from, else the working directory."
  []
  (if-let [config (System/getProperty "babashka.config")]
    (fs/parent (fs/absolutize config))
    (fs/cwd)))

(defn -main [& args]
  (let [unknown (remove agents args)]
    (cond
      (empty? args)
      (println (usage))

      (seq unknown)
      (do (binding [*out* *err*]
            (println "Unknown agent:" (str/join ", " unknown))
            (println (usage)))
          (System/exit 1))

      :else
      (doseq [agent (distinct args)]
        (println (configure! (repository-root) agent))))))
