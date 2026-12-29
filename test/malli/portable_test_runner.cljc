(ns malli.portable-test-runner
  "Runs the portable part of the test suite, for platforms without their own test
  tooling or SCI. A platform's runner calls `run-tests` and turns the result into an
  exit code."
  (:require [clojure.test :as t]
            [malli.core :as m]))

(def test-namespaces
  "Portable test namespaces, those that need the least from the platform first.

  Left out are JVM-only namespaces (.clj), and those that need java.time, fipp or
  virhe (malli.experimental.time*, malli.clj-kondo, malli.dev.*)."
  '[malli.impl.platform-test
    malli.registry-test
    malli.assert-test
    malli.dot-test
    malli.distributive-test
    malli.destructure-test
    malli.plantuml-test
    malli.experimental.lite-test
    malli.experimental.describe-test
    malli.experimental.validate-test
    malli.util-test
    malli.provider-test
    malli.transform-test
    malli.error-test
    malli.swagger-test
    malli.json-schema-test
    malli.parser-test
    malli.generator-test
    malli.core-test])

;; Without SCI, `m/eval` fails with ::m/sci-not-available. Like the cherry test setup
;; (test-cherry), the tests install their own evaluator: this one evaluates like
;; babashka's (`load-string`), with the same aliases as the default SCI options, and
;; keeps the rest of `m/eval`'s behaviour, including ::m/disable-sci.
#_{:clj-kondo/ignore [:unresolved-symbol]} ;; not used on ClojureScript
(defn- test-eval
  ([?code] (test-eval ?code nil))
  ([?code options]
   (cond (vector? ?code) ?code
         (or (symbol? ?code) (string? ?code) (sequential? ?code))
         (if (::m/disable-sci options)
           (m/-fail! ::m/sci-not-available {:code ?code})
           (load-string (str "(ns user (:require [malli.core :as m] [clojure.string :as str]))\n" ?code)))
         :else ?code)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(defn- install-test-eval! []
  ;; the real behaviour, checked before swapping in the test evaluator
  (assert (= ::m/sci-not-available
             (try (m/eval 'inc) nil (catch Exception e (:type (ex-data e)))))
          "m/eval should fail with ::m/sci-not-available without SCI")
  (alter-var-root #'m/eval (constantly test-eval)))

(defn- load-error
  "Loads the namespace. Returns the exception if that fails."
  [load-ns ns-sym]
  (try (load-ns ns-sym) nil
       (catch Exception e e)))

(defn run-tests
  "Loads and runs `test-namespaces`, or the given ones, one at a time. Returns the sum
  of their :test, :pass, :fail and :error counts. A namespace that doesn't load counts
  as an error, and the others still run.

  Options: `:load-ns` loads a namespace by its symbol, `require` by default."
  ([] (run-tests test-namespaces))
  ([namespaces] (run-tests namespaces nil))
  ([namespaces {:keys [load-ns] :or {load-ns require}}]
   (install-test-eval!)
   (let [errors (into {} (keep (fn [n] (when-let [e (load-error load-ns n)] [n e]))) namespaces)
         summary (reduce (fn [acc n] (merge-with + acc (select-keys (t/run-tests n) [:test :pass :fail :error])))
                         {:test 0, :pass 0, :fail 0, :error (count errors)}
                         (remove errors namespaces))]
     (doseq [[n e] errors]
       (println "Could not load" (str n ":") (str e)))
     (println "Total:" summary)
     summary)))
