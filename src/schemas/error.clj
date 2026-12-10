;; Error schemas
(ns schemas.error
  "Schemas for error handling")

(def ErrorEntry
  "Schema for one error entry (see bucket.error.entry). All keys are optional:
   an empty map is still an error.

  ```clojure
  [:map
   [:exception {:optional true} [:fn (fn [e] (instance? Throwable e))]]
   [:message {:optional true} [:maybe :string]]
   [:data {:optional true} :any]
   [:bucket {:optional true} :string]]
  ```"
  [:map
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
