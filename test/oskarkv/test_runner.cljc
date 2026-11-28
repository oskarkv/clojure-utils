(ns oskarkv.test-runner
  "Runs the tests, and exits with a non-zero status if any of them fail.

   * Clojure: `clojure -M:test`
   * ClojureScript: `clojure -M:cljs-test && node target/cljs-test/main.js`"
  (:require
   [clojure.test :as t]
   [oskarkv.utils-test]))

;; In ClojureScript `run-tests` reports the result instead of returning it.
#?(:cljs
   (defmethod t/report [::t/default :end-run-tests] [m]
     (when-not (t/successful? m)
       (set! (.-exitCode js/process) 1))))

(defn -main [& _]
  (let [result (t/run-tests 'oskarkv.utils-test)]
    #?(:clj (System/exit (if (t/successful? result) 0 1))
       :cljs result)))

#?(:cljs (set! *main-cli-fn* -main))
