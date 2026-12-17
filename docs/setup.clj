;; The code the docs build on, loaded by docs/check.clj before any page runs.
;; Signing users up, twice over, as in the README:
;; - legacy.signup is existing code: plain functions that print as they go and
;;   throw when something is wrong. It knows nothing about buckets.
;; - signup is code written for bucket: every step takes a plain value and
;;   returns a bucket, logging what it did.
;; - users holds the four users the examples sign up.

;; One file holds several namespaces, so their names can't match the file's.
#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns legacy.signup
  "An existing codebase: plain functions that print and throw.")

(defn check-email
  "The user, or throws when it has no email."
  [{:keys [name email] :as user}]
  (when-not email
    (throw (ex-info (str "no email for " name) {:name name})))
  (println "email ok for" name)
  user)

(defn check-age
  "The user, or throws when it is under 18."
  [{:keys [name age] :as user}]
  (when (< age 18)
    (throw (ex-info (str name " is under 18") {:name name :age age})))
  (println "age ok for" name)
  user)

(defn create-account
  "The user, active, printing what it does."
  [user]
  (println "creating account for" (:name user))
  (assoc user :active? true))

(defn register
  "Check a user, then create their account."
  [user]
  (-> user
      check-email
      check-age
      create-account))

(defn register-all
  "Register every user, in order."
  [users]
  (mapv register users))

#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns signup
  "Code written for bucket: each step takes a plain value and returns a bucket."
  (:require [bucket :as b]
            [bucket.log :as log]))

(defn check-email
  "Step: a bucket holding the user, or a failed bucket when it has no email."
  [{:keys [name email] :as user}]
  (if email
    (-> (b/grab user)
        (log/info (str "email ok for " name)))
    (b/grab nil :errors [(ex-info (str "no email for " name) {:name name})])))

(defn check-age
  "Step: a bucket holding the user, or a failed bucket when it is under 18."
  [{:keys [name age] :as user}]
  (if (>= age 18)
    (-> (b/grab user)
        (log/info (str "age ok for " name)))
    (b/grab nil :errors [(ex-info (str name " is under 18") {:name name :age age})])))

(defn create-account
  "Step: a bucket holding the user, active."
  [user]
  (-> (b/grab (assoc user :active? true))
      (log/info (str "creating account for " (:name user)))))

(def register
  "Step: check a user, then create their account."
  (b/brigade check-email check-age create-account))

(defn greeting
  "A plain function (no bucket): the welcome message for a user."
  [user]
  (str "Welcome, " (:name user) "!"))

#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns users
  "The users the examples sign up.")

(def ann {:name "Ann" :email "ann@example.com" :age 34})
(def bob {:name "Bob" :age 40})                          ; no email
(def cy  {:name "Cy" :email "cy@example.com" :age 15})   ; under 18
(def dee {:name "Dee" :email "dee@example.com" :age 52})
