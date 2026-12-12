(ns schemas.logging
  "Schemas for logging functionality")

(def LogLevel
  "Schema for log levels

  ```clojure
  [:enum :debug :info :warning :error :critical]
  ```"
  [:enum :debug :info :warning :error :critical])

(def LogEntry
  "Schema for a single log entry

  :depth is the nesting level (a traced call's body is one deeper than its
  --> line); printing turns it into spaces. :bucket is the id of the bucket
  the entry came from; it is set when entries
  move into a different bucket (e.g. by gather). :call marks the --> and <--
  entries of a traced call (see bucket.log.entry/call-marker).

  ```clojure
  [:map
   [:depth [:int {:min 0}]]
   [:time :int]
   [:level LogLevel]
   [:value :string]
   [:bucket {:optional true} :string]
   [:call {:optional true} [:map
                            [:event [:enum :enter :exit]]
                            [:fn :string]
                            [:error {:optional true} :string]]]]
  ```"
  [:map
   [:depth [:int {:min 0}]]
   [:time :int]
   [:level LogLevel]
   [:value :string]
   [:bucket {:optional true} :string]
   [:call {:optional true} [:map
                            [:event [:enum :enter :exit]]
                            [:fn :string]
                            [:error {:optional true} :string]]]])

(def Logs
  "Schema for a vector of log entries

  ```clojure
  [:vector LogEntry]
  ```"
  [:vector LogEntry])
