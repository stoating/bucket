;; Error schemas
(ns schemas.error
  "Schemas for error handling")

(def ErrorEntry
  "Schema for one error entry (see bucket.error.entry). Every entry has a
   :kind (bucket.error.entry/make adds it); the other keys are optional.

  ```clojure
  [:map
   [:kind [:enum :reported :thrown :invalid :misuse]]
   [:exception {:optional true} [:fn (fn [e] (instance? Throwable e))]]
   [:message {:optional true} [:maybe :string]]
   [:data {:optional true} :any]
   [:bucket {:optional true} :string]]
  ```"
  [:map
   [:kind [:enum :reported :thrown :invalid :misuse]]
   [:exception {:optional true} [:fn (fn [e] (instance? Throwable e))]]
   [:message {:optional true} [:maybe :string]]
   [:data {:optional true} :any]
   [:bucket {:optional true} :string]])

(def Errors
  "Schema for a bucket's :errors: a vector of entries; non-empty means failed.

  ```clojure
  [:vector ErrorEntry]
  ```"
  [:vector ErrorEntry])
