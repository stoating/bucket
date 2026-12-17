(ns bucket.log.likely-secret-test
  "What bucket.log.secret redacts without being told: keys named like a
   secret and secrets in text."
  (:require [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

(def redacted secret/redacted)

(deftest name-words
  (is (= ["api" "key"] (@#'secret/name-words :api-key)))
  (is (= ["api" "key"] (@#'secret/name-words :apiKey)))
  (is (= ["api" "key"] (@#'secret/name-words "API_KEY")))
  (is (= ["db" "password"] (@#'secret/name-words 'db.password)))
  (is (= [] (@#'secret/name-words 42)) "a key with no name has no words"))

(deftest secret-name?
  (testing "a secret word, or a secret pair of words"
    (doseq [k [:password :auth-token "Authorization" :apiKey :private-key :session-id :pw :credentials]]
      (is (secret/secret-name? k) (str k))))
  (testing "other names"
    (doseq [k [:user :host :keyboard :passport :author :id 42]]
      (is (not (secret/secret-name? k)) (str k))))
  (testing "a describing last word: something about the secret, not the secret"
    (doseq [k [:credential-source :token-count :password-length :token-from :api-key-env :secret-name]]
      (is (not (secret/secret-name? k)) (str k)))
    (is (secret/secret-name? :source-token) "only as the last word")))

(deftest hide-secret-entries
  (is (= {:user "ann" :password redacted :token-count 3}
         (@#'secret/hide-secret-entries {:user "ann" :password "p" :token-count 3}))))

(deftest secret-argument?
  (is (true? (@#'secret/secret-argument? :password "p")))
  (is (not (@#'secret/secret-argument? :password :user)) "a keyword after it is the next name")
  (is (not (@#'secret/secret-argument? :user "ann"))))

(deftest hide-secret-arguments
  (is (= [:password redacted :user "ann"]
         (@#'secret/hide-secret-arguments [:password "hunter2" :user "ann"]))))

(deftest hide-url-password
  (is (= (str "postgres://u:" redacted "@db/x") (secret/hide-url-password "postgres://u:pw@db/x")))
  (is (= "https://example.com/a:b" (secret/hide-url-password "https://example.com/a:b")) "no credentials"))

(deftest hide-secret-text
  (is (= (str "login with password=" redacted " now") (secret/hide-secret-text "login with password=hunter2 now")))
  (is (= (str "\"api_key\": \"" redacted "\"") (secret/hide-secret-text "\"api_key\": \"k-1\"")))
  (is (= (str "Authorization: Bearer " redacted) (secret/hide-secret-text "Authorization: Bearer abc.def")))
  (is (= "nothing secret here" (secret/hide-secret-text "nothing secret here"))))

(deftest hide-likely
  (let [hide @#'secret/hide-likely]
    (is (= {:token redacted} (hide {:token "t"})))
    (is (= (first {:token "t"}) (hide (first {:token "t"}))) "a map entry is left to its map")
    (is (= {:m 1} (meta (hide (with-meta [:token "t"] {:m 1})))) "vectors keep their metadata")
    (is (= (list :pw redacted) (hide (list :pw "x"))))
    (is (= (str "pw=" redacted) (hide "pw=x")) "text")
    (is (= 3 (hide 3)))))

(deftest redact-likely
  (is (= {:a [{:password redacted}] :url (str "https://u:" redacted "@h") :n 1 :credential-source "env:X"}
         (secret/redact-likely {:a [{:password "p"}] :url "https://u:p@h" :n 1 :credential-source "env:X"}))))
