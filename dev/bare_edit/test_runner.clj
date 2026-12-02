(ns bare-edit.test-runner
  "Runs the server and shared tests under Babashka, found by their file names.
  Every `_test.clj` and `_test.cljc` file in a folder on the classpath is a test namespace
  and runs, except the few in [[browser-only]]. The folders are those the `test` task in
  `bb.edn` puts on the classpath, so that is the one place that says where tests are. A
  new test runs without being listed, and one that cannot load under Babashka fails the
  run until it is named in [[browser-only]]. The browser's tests are found the same way by
  their build in `shadow-cljs.edn`, which leaves out the server's."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :as t]))

(def browser-only
  "The test namespaces that run only in the browser's tests, not under Babashka.
  They are `.cljc` files, but the code they test is in `src/app`, which Babashka does not
  read. A name here that no test file has fails the run, see [[stale]]."
  '#{bare-edit.keys-test bare-edit.model-test})

(defn namespace-of
  "The namespace of the test file `path` under the folder `root`, as a symbol.
  `test/bare_edit/spar/talk_test.cljc` under `test` is `bare-edit.spar.talk-test`."
  [root path]
  (-> (str (fs/relativize root path))
      (str/replace #"\.cljc?$" "")
      (str/replace "/" ".")
      (str/replace "_" "-")
      symbol))

(defn found
  "The namespaces of the test files under the folders `roots`, sorted.
  A root that is not a folder, such as a jar, holds none."
  [roots]
  (sort (for [root roots
              :when (fs/directory? root)
              f (fs/glob root "**_test.{clj,cljc}")]
          (namespace-of root f))))

(defn stale
  "The names in `excluded` that none of the namespaces `found-nss` is, sorted."
  [excluded found-nss]
  (sort (remove (set found-nss) excluded)))

(defn classpath-roots
  "The folders and jars on the classpath, as strings."
  []
  (str/split (cp/get-classpath) (re-pattern java.io.File/pathSeparator)))

(defn -main
  "Runs every test namespace on the classpath but [[browser-only]], and exits with 1 on a failure.
  A name in [[browser-only]] that no test file has is a failure too, with a sentence that
  says to remove it."
  [& _]
  (let [all (found (classpath-roots))
        gone (stale browser-only all)
        nss (remove browser-only all)]
    (if (seq gone)
      (do (println (str "No test file has " (str/join ", " gone)
                        ". Remove it from bare-edit.test-runner/browser-only."))
          (System/exit 1))
      (do (apply require nss)
          (let [{:keys [fail error]} (apply t/run-tests nss)]
            (System/exit (if (zero? (+ fail error)) 0 1)))))))
