(ns bucket.wraps.compose
  (:require [bin.defaults :as default]
            [bucket.wraps.wrapper.redirect-stdout :refer [redirect-stdout]]
            [bucket.wraps.wrapper.catch-error :refer [catch-error]]
            [bucket.wraps.wrapper.log-function :refer [log-function]]
            [bucket.wraps.wrapper.log-args :refer [log-args]]
            [clojure.math :as math]))

(defn wrappers
  "Main decorator that combines error handling and function logging.

   Args:
   - f: function to wrap (should take opts map and return Bucket)
   - opts: optional map with keys:
     - :catch-error?       enable error-as-value wrapping (default true)
     - :log-args?          log sanitized arguments before invocation (default true)
     - :args-check-secrets  when logging args, redact password-like values (default true)
     - :secret-keys        set of map keys whose values are always redacted in logged args
     - :log-function?      enable entry/exit tracing (default true)
     - :spacing            indentation spacing used by log-function (default 4)
     - :redirect-stdout?   capture stdout output into logs (default true)
     - :stack-exclude      map forwarded to redirect-stdout to control stack filtering

   Returns the decorated function."
  ([f]
   (wrappers f {}))
  ([f {:keys [catch-error? log-args? args-check-secrets log-function? spacing
              redirect-stdout? stack-exclude redirect-mode secret-keys]
       :or {args-check-secrets true
            catch-error? true
            log-args? true
            log-function? true
            redirect-stdout? true
            redirect-mode :basic
            secret-keys #{}
            spacing default/spacing
            stack-exclude {}}}]
   (cond-> f
     catch-error? catch-error
     redirect-stdout? (redirect-stdout
                       :spacing (int (math/ceil (/ spacing 2.0)))
                       :stack-exclude stack-exclude
                       :mode redirect-mode)
     log-args? (log-args :check-secrets args-check-secrets
                         :secret-keys (set secret-keys))
     log-function? (log-function :spacing spacing))))