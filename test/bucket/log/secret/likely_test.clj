(ns bucket.log.secret.likely-test
  "Tests of bucket.log.secret.likely, what bucket redacts without being
   told, one deftest per function: the standard calls first, then the edge
   cases. likely-secret?'s table of examples is with the front door, in
   log/secret_test."
  (:require [bucket.log.secret :as secret]
            [bucket.log.secret.likely :as likely]
            [clojure.test :refer [deftest is testing]]))

(def redacted secret/redacted)

(deftest contains-word?
  (testing "standard: matches a whole word"
    (is (true? (likely/contains-word? "my pin here" "pin")))
    (is (true? (likely/contains-word? "pin" "pin"))))
  (testing "edge: _ and - are not letters or digits"
    (is (true? (likely/contains-word? "user_pin" "pin")))
    (is (true? (likely/contains-word? "pin-code" "pin"))))
  (testing "edge: not inside a longer word"
    (is (false? (likely/contains-word? "spinning" "pin")))
    (is (false? (likely/contains-word? "pin2" "pin")))
    (is (false? (likely/contains-word? "section" "sec"))))
  (testing "edge: case-sensitive"
    (is (false? (likely/contains-word? "PIN" "pin")))))

(deftest matches-ignoring-case?
  (testing "standard: the regex anywhere, any case"
    (is (true? (likely/matches-ignoring-case? "API_KEY" "api.*key")))
    (is (true? (likely/matches-ignoring-case? "my-api-value" "api.*val"))))
  (testing "edge: order matters; empty text"
    (is (false? (likely/matches-ignoring-case? "key-api" "api.*key")))
    (is (false? (likely/matches-ignoring-case? "" "api.*key")))))

(deftest strict-secret?
  (testing "standard: parts of words count, erring towards hiding"
    (is (true? (@#'likely/strict-secret? "compass")))
    (is (true? (@#'likely/strict-secret? "monkey business"))))
  (testing "edge: text with nothing secret-like"
    (is (false? (@#'likely/strict-secret? "all done")))))

(deftest text-words
  (testing "standard: the lower-case words, letters only, camelCase split"
    (is (= ["my" "password" "is" "set"] (likely/text-words "myPassword123 is set"))))
  (testing "edge: punctuation and digits separate words; no letters, no words"
    (is (= ["api" "key"] (likely/text-words "API_KEY=1")))
    (is (= [] (likely/text-words "123 !?")))))

(deftest lenient-secret?
  (testing "standard: a whole secret word, or a secret pair of words"
    (is (true? (@#'likely/lenient-secret? "the password is set")))
    (is (true? (@#'likely/lenient-secret? "api key rotated")))
    (is (true? (@#'likely/lenient-secret? "myPassword123"))))
  (testing "standard: words that only contain one are kept"
    (is (false? (@#'likely/lenient-secret? "monkey business")))
    (is (false? (@#'likely/lenient-secret? "compass")))
    (is (false? (@#'likely/lenient-secret? "author: ann"))))
  (testing "edge: exact matches and URLs with credentials still count"
    (is (true? (@#'likely/lenient-secret? "Confidential")))
    (is (true? (@#'likely/lenient-secret? "https://a:b@host")))))

(deftest likely-secret?
  (testing "standard: :strict by default, :lenient when asked"
    (is (true? (likely/likely-secret? "compass")))
    (is (true? (likely/likely-secret? "compass" :strict)))
    (is (false? (likely/likely-secret? "compass" :lenient))))
  (testing "standard: each kind of pattern"
    (is (true? (likely/likely-secret? "Confidential")) "an exact match, any case")
    (is (true? (likely/likely-secret? "my token")) "contains")
    (is (true? (likely/likely-secret? "sig")) "a whole word")
    (is (true? (likely/likely-secret? "key = val")) "a compound pattern")
    (is (true? (likely/likely-secret? "https://a:b@host")) "a URL with credentials"))
  (testing "edge: the empty string"
    (is (false? (likely/likely-secret? "")))))

(deftest name-words
  (let [name-words @#'likely/name-words]
    (testing "standard: the lower-case words of a keyword, camelCase or SNAKE_CASE name"
      (is (= ["api" "key"] (name-words :api-key)))
      (is (= ["api" "key"] (name-words :apiKey)))
      (is (= ["api" "key"] (name-words "API_KEY")))
      (is (= ["db" "password"] (name-words 'db.password))))
    (testing "edge: a key with no name has no words; a keyword's namespace is left out"
      (is (= [] (name-words 42)))
      (is (= ["token"] (name-words :my.app/token))))))

(deftest name-text
  (let [name-text @#'likely/name-text]
    (testing "standard: the name of a keyword, symbol or string"
      (is (= "pw" (name-text :ns/pw)))
      (is (= "pw" (name-text 'pw)))
      (is (= "pw" (name-text "pw"))))
    (testing "edge: any other key has none"
      (is (nil? (name-text 42))))))

(deftest secret-name?
  (testing "standard: a secret word, or a secret pair of words"
    (doseq [k [:password :auth-token "Authorization" :apiKey :private-key :session-id :pw :credentials]]
      (is (likely/secret-name? k) (str k))))
  (testing "standard: other names"
    (doseq [k [:user :host :keyboard :passport :author :id 42]]
      (is (not (likely/secret-name? k)) (str k))))
  (testing "edge: a describing last word: something about the secret, not the secret"
    (doseq [k [:credential-source :token-count :password-length :token-from :api-key-env :secret-name]]
      (is (not (likely/secret-name? k)) (str k))))
  (testing "edge: a describing word only counts last"
    (is (likely/secret-name? :source-token))))

(deftest secret-key?
  (testing "standard: :strict: a name holding a secret word, even inside a longer one"
    (is (true? (likely/secret-key? :password :strict)))
    (is (true? (likely/secret-key? :pin :strict)))
    (is (true? (likely/secret-key? :token-count :strict))))
  (testing "standard: :lenient: secret-name?, so describing names are kept"
    (is (true? (likely/secret-key? :api-key :lenient)))
    (is (false? (likely/secret-key? :pin :lenient)))
    (is (false? (likely/secret-key? :token-count :lenient))))
  (testing "edge: string and symbol keys count; keys without a name never do"
    (is (true? (likely/secret-key? "password" :strict)))
    (is (true? (likely/secret-key? 'token :lenient)))
    (is (false? (likely/secret-key? 42 :strict)))))

(deftest checked-arguments
  (let [checked-arguments @#'likely/checked-arguments]
    (testing "standard: the value after a keyword naming a secret"
      (is (= [:token redacted :n 1] (checked-arguments [:token "t" :n 1] :strict))))
    (testing "edge: a keyword after it is not a value; strictness decides the name"
      (is (= [:token :n] (checked-arguments [:token :n] :strict)))
      (is (= [:pin 1234] (checked-arguments [:pin 1234] :lenient))))))

(deftest hide-checked
  (testing "standard: values of keys naming a secret, the key kept"
    (is (= {:password redacted :user "ann"} (likely/hide-checked {:password "pw" :user "ann"} :strict))))
  (testing "standard: a string that looks secret, alone, wherever it is"
    (is (= {:note redacted :order 7} (likely/hide-checked {:note "the api key is abc" :order 7} :lenient)))
    (is (= #{redacted "ok"} (likely/hide-checked #{"secret sauce" "ok"} :strict))))
  (testing "standard: :lenient keeps what only contains a secret word"
    (is (= {:pin 1234 :note "compass"} (likely/hide-checked {:pin 1234 :note "compass"} :lenient)))
    (is (= {:pin redacted :note redacted} (likely/hide-checked {:pin 1234 :note "compass"} :strict))))
  (testing "edge: at any depth, in keyword arguments, lists keep their type"
    (is (= {:a {:b [:auth redacted]}} (likely/hide-checked {:a {:b [:auth "z"]}} :strict)))
    (is (= (list :token redacted) (likely/hide-checked '(:token "t") :strict)))
    (is (list? (likely/hide-checked '(:token "t") :strict))))
  (testing "edge: map keys are never redacted, even a string key that looks secret"
    (is (= {"api" redacted} (likely/hide-checked {"api" 1} :strict)))
    (is (= {"password" redacted} (likely/hide-checked {"password" 1} :lenient)))))

(deftest hide-secret-entries
  (testing "standard: the values of secret-named keys redacted"
    (is (= {:user "ann" :password redacted :token-count 3}
           (@#'likely/hide-secret-entries {:user "ann" :password "p" :token-count 3})))))

(deftest secret-argument?
  (let [secret-argument? @#'likely/secret-argument?]
    (testing "standard: a value after a secret-named keyword"
      (is (true? (secret-argument? :password "p"))))
    (testing "edge: a keyword after it is the next name; other names"
      (is (false? (secret-argument? :password :user)))
      (is (false? (secret-argument? :user "ann")))
      (is (false? (secret-argument? "password" "p")) "only keywords name arguments"))))

(deftest hide-secret-arguments
  (testing "standard: each value after a secret-named keyword"
    (is (= [:password redacted :user "ann"]
           (@#'likely/hide-secret-arguments [:password "hunter2" :user "ann"]))))
  (testing "edge: a secret name at the end has no value to hide"
    (is (= [:user "ann" :password] (@#'likely/hide-secret-arguments [:user "ann" :password])))))

(deftest hide-url-password
  (testing "standard: the password of a URL with credentials"
    (is (= (str "postgres://u:" redacted "@db/x") (likely/hide-url-password "postgres://u:pw@db/x"))))
  (testing "edge: a URL without credentials, with a colon in its path"
    (is (= "https://example.com/a:b" (likely/hide-url-password "https://example.com/a:b"))))
  (testing "edge: several URLs in one text"
    (is (= (str "a://u:" redacted "@h b://v:" redacted "@k") (likely/hide-url-password "a://u:p@h b://v:q@k")))))

(deftest hide-secret-text
  (testing "standard: assigned secrets, HTTP credentials, URL passwords"
    (is (= (str "password=" redacted) (likely/hide-secret-text "password=hunter2")))
    (is (= (str "Token: " redacted) (likely/hide-secret-text "Token: abc")))
    (is (= (str "Basic " redacted) (likely/hide-secret-text "Basic dXNlcjpwdw=="))))
  (testing "edge: the value ends at a separator"
    (is (= (str "pwd=" redacted ";next=1") (likely/hide-secret-text "pwd=x;next=1")))))

(deftest hide-likely
  (let [hide @#'likely/hide-likely]
    (testing "standard: maps, vectors, lists and text"
      (is (= {:token redacted} (hide {:token "t"})))
      (is (= (list :pw redacted) (hide (list :pw "x"))))
      (is (= (str "pw=" redacted) (hide "pw=x"))))
    (testing "edge: a map entry is left to its map; vectors keep their metadata; other values unchanged"
      (is (= (first {:token "t"}) (hide (first {:token "t"}))))
      (is (= {:m 1} (meta (hide (with-meta [:token "t"] {:m 1})))))
      (is (= 3 (hide 3))))))
