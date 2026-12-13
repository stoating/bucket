(ns agent-config-test
  (:require [agent-config :as config]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- servers
  "The mcpServers of a JSON config text."
  [text]
  (get (json/parse-string text) "mcpServers"))

(deftest parse-json
  (is (= {} (@#'config/parse-json "")))
  (is (= {"a" 1} (@#'config/parse-json "{\"a\": 1}"))))

(deftest has-server?
  (testing "json: only when the entry is the one we write"
    (is (not (config/has-server? :json "")))
    (is (config/has-server? :json (config/with-server :json "")))
    (is (not (config/has-server? :json "{\"mcpServers\": {\"clojure-mcp\": {\"command\": \"other\"}}}"))))
  (testing "toml: when the section is there"
    (is (not (config/has-server? :toml "model = \"x\"\n")))
    (is (config/has-server? :toml config/toml-section))))

(deftest json-with-server
  (testing "a new file holds only clojure-mcp"
    (is (= {"clojure-mcp" config/json-server}
           (servers (@#'config/json-with-server "")))))
  (testing "other servers and settings are kept"
    (let [existing "{\"theme\": \"dark\", \"mcpServers\": {\"other\": {\"command\": \"x\"}}}"
          updated (@#'config/json-with-server existing)]
      (is (= #{"other" "clojure-mcp"} (set (keys (servers updated)))))
      (is (= "dark" (get (json/parse-string updated) "theme"))))))

(deftest toml-with-server
  (is (= config/toml-section (@#'config/toml-with-server "")))
  (is (= (str "model = \"x\"\n\n" config/toml-section)
         (@#'config/toml-with-server "model = \"x\"\n"))))

(deftest with-server
  (is (str/includes? (config/with-server :toml "") config/toml-header))
  (is (= config/json-server
         (get (servers (config/with-server :json "")) "clojure-mcp"))))

(deftest read-text
  (let [dir (fs/create-temp-dir)]
    (try
      (is (= "" (@#'config/read-text (fs/path dir "missing"))))
      (spit (fs/file dir "present") "text")
      (is (= "text" (@#'config/read-text (fs/path dir "present"))))
      (finally (fs/delete-tree dir)))))

(deftest write-config!
  (let [dir (fs/create-temp-dir)]
    (try
      (testing "creates missing directories"
        (@#'config/write-config! (fs/path dir "a" "b.json") "new")
        (is (= "new" (slurp (fs/file dir "a" "b.json")))))
      (testing "a symlink is replaced by a plain file; its target is untouched"
        (let [target (fs/path dir "target.json")
              link (fs/path dir "link.json")]
          (spit (fs/file target) "old")
          (fs/create-sym-link link target)
          (@#'config/write-config! link "new")
          (is (not (fs/sym-link? link)))
          (is (= "new" (slurp (fs/file link))))
          (is (= "old" (slurp (fs/file target))))))
      (finally (fs/delete-tree dir)))))

(deftest configure!
  (let [root (fs/create-temp-dir)]
    (try
      (testing "creates the file, and its directory"
        (is (= "gemini: added clojure-mcp to .gemini/settings.json"
               (config/configure! root "gemini")))
        (is (config/has-server? :json (slurp (fs/file root ".gemini/settings.json")))))
      (testing "claude and copilot share .mcp.json: the second finds it done"
        (is (= "claude: added clojure-mcp to .mcp.json" (config/configure! root "claude")))
        (is (= "copilot: .mcp.json already starts clojure-mcp" (config/configure! root "copilot"))))
      (testing "codex appends to an existing config once"
        (fs/create-dirs (fs/path root ".codex"))
        (spit (fs/file root ".codex/config.toml") "model = \"x\"\n")
        (is (= "codex: added clojure-mcp to .codex/config.toml" (config/configure! root "codex")))
        (is (= "codex: .codex/config.toml already starts clojure-mcp" (config/configure! root "codex")))
        (is (str/starts-with? (slurp (fs/file root ".codex/config.toml")) "model = \"x\"")))
      (finally (fs/delete-tree root)))))

(deftest usage
  (is (str/includes? (config/usage) "claude, codex, copilot, gemini")))
