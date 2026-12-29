(ns default-branch-test-runner
  "Runs the portable tests on the JVM as a new platform would read them: with no
  platform key, so that every reader conditional takes its :default branch (or none).

  The Clojure reader always adds :clj, so the .cljc files of Malli are read with
  tools.reader here. Namespaces with a file for the platform, like
  malli.impl.platform, are loaded as usual."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.reader :as reader]
            [clojure.tools.reader.reader-types :as reader-types])
  (:import (clojure.lang Compiler RT)))

(defn- portable-source [ns-sym]
  (let [path (-> (name ns-sym) (str/replace "." "/") (str/replace "-" "_"))]
    (when-not (io/resource (str path ".clj"))
      (io/resource (str path ".cljc")))))

(defn- required-malli-namespaces [ns-form]
  (for [clause ns-form
        :when (and (seq? clause) (= :require (first clause)))
        lib (rest clause)
        :let [ns-sym (if (vector? lib) (first lib) lib)]
        :when (str/starts-with? (name ns-sym) "malli.")]
    ns-sym))

(defn load-ns
  "Like `require`, but loads Malli's .cljc files, and those they require, with only
  the :default branches."
  [ns-sym]
  (when-not (contains? (loaded-libs) ns-sym)
    (if-let [source (portable-source ns-sym)]
      (with-open [in (io/reader source)]
        (let [in (reader-types/indexing-push-back-reader (reader-types/push-back-reader in))
              eof (Object.)
              opts {:read-cond :allow, :features #{}, :eof eof}]
          (with-bindings {#'*ns* *ns*
                          #'*file* (str source)
                          Compiler/SOURCE (.getName (io/file (.getPath source)))
                          ;; finds the classes of record literals, as in clojure.core/load
                          Compiler/LOADER (RT/makeClassLoader)}
            (loop []
              (let [form (reader/read opts in)]
                (when-not (identical? eof form)
                  (when (and (seq? form) (= 'ns (first form)))
                    (run! load-ns (required-malli-namespaces form)))
                  (eval form)
                  (recur)))))))
      (require ns-sym))))

(defn run-tests []
  (load-ns 'malli.portable-test-runner)
  ((resolve 'malli.portable-test-runner/run-tests)
   @(resolve 'malli.portable-test-runner/test-namespaces)
   {:load-ns load-ns}))

(defn -main [& _args]
  (let [{:keys [fail error]} (run-tests)]
    (shutdown-agents)
    (System/exit (if (and (zero? fail) (zero? error)) 0 1))))
