(ns bucket.wraps.compose
  (:require [bin.defaults :as default]
            [bin.opts :as opts]
            [bucket.wraps.wrapper.redirect-stdout :refer [redirect-stdout]]
            [bucket.wraps.wrapper.catch-error :refer [catch-error]]
            [bucket.wraps.wrapper.log-function :refer [log-function]]
            [bucket.wraps.wrapper.log-args :refer [log-args]]
            [bucket.wraps.wrapper.log-return :refer [log-return]]
            [bucket.wraps.wrapper.unmark-args :refer [unmark-args]]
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
                           and return values
     - :log-return?        log the pretty-printed return value (default true)
     - :log-limits         size limits for the args: and returning: lines (map or false)
     - :args-limits        limits for the args: line only, on top of :log-limits
     - :return-limits      limits for the returning: line only, on top of :log-limits
     - :log-function?      enable entry/exit tracing (default true)
     - :spacing            indentation spacing used by log-function (default 4)
     - :redirect-stdout?   capture stdout output into logs (default true)
     - :unmark-args        :auto (default) pass marked arguments to f unwrapped,
                           hiding them in everything logged during the call |
                           :never pass them as they are
     - :stack-exclude      map forwarded to redirect-stdout to control stack filtering

   Returns the decorated function."
  ([f]
   (wrappers f {}))
  ([f {:keys [catch-error? log-args? log-return? args-check-secrets log-function? spacing
              log-limits args-limits return-limits
              redirect-stdout? stack-exclude redirect-mode secret-keys]
       unmark-mode :unmark-args
       :or {args-check-secrets true
            catch-error? true
            log-args? true
            log-return? true
            log-function? true
            redirect-stdout? true
            redirect-mode :basic
            secret-keys #{}
            spacing default/spacing
            stack-exclude {}
            unmark-mode :auto}
       :as options}]
   (opts/check! "wrap" #{:catch-error? :log-args? :log-return? :args-check-secrets :secret-keys :log-function?
                         :log-limits :args-limits :return-limits
                         :spacing :redirect-stdout? :redirect-mode :stack-exclude :unmark-args}
                options)
   (opts/check-choice! "wrap" :unmark-args [:auto :never] unmark-mode)
   (cond-> f
     catch-error? catch-error
     redirect-stdout? (redirect-stdout
                       :spacing (int (math/ceil (/ spacing 2.0)))
                       :stack-exclude stack-exclude
                       :mode redirect-mode)
     log-return? (log-return :check-secrets args-check-secrets
                             :secret-keys (set secret-keys)
                             :limits [log-limits return-limits])
     (= :auto unmark-mode) unmark-args
     log-args? (log-args :check-secrets args-check-secrets
                         :secret-keys (set secret-keys)
                         :limits [log-limits args-limits])
     log-function? (log-function :spacing spacing))))