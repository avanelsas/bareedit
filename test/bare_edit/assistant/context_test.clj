(ns bare-edit.assistant.context-test
  "Tests that a call's files are read in one place, a buffer's text over the disk."
  (:require [bare-edit.assistant.context :as context]
            [bare-edit.assistant.index :as index]
            [bare-edit.protocol :as p]
            [babashka.fs :as fs]
            [clojure.test :refer [deftest is testing]]))

(defn- project
  "A temporary project holding `files`, `{path text}`, and its root."
  [files]
  (let [root (str (fs/create-temp-dir {:prefix "bareedit-context-"}))]
    (doseq [[rel text] files]
      (fs/create-dirs (fs/parent (fs/path root rel)))
      (spit (str (fs/path root rel)) text))
    root))

(def ^:private never
  "The default patterns of files never sent."
  (:never-send p/default-assistant))

(deftest a-call-is-one-snapshot
  (let [root (project {"src/a.clj" "(ns a) ; on disk"
                       "deps.edn" "{:deps {}}"
                       "docs/spec.md" "# Spec\n"
                       "notes/b.md" "B"})
        read-text (context/reader root {"src/a.clj" "(ns a) ; in the buffer"})
        parts (context/fill {:read {:source "src/a.clj" :files ["notes/b.md"]} :buffers {"x" "y"} :text "How?"}
                            :coding read-text never {:paths [] :cache (index/new-cache)})]
    (testing "a file open in a buffer goes as the buffer, another as on disk"
      (is (= {:path "src/a.clj" :text "(ns a) ; in the buffer"} (:source parts)))
      (is (= [{:path "notes/b.md" :text "B"}] (:files parts))))
    (testing "the dependency files that exist, and the spec, are added"
      (is (= [{:path "deps.edn" :text "{:deps {}}"}] (:deps parts)))
      (is (= {:path "docs/spec.md" :text "# Spec\n"} (:spec parts))))
    (testing "what was asked for, and the buffers, are not sent on as parts"
      (is (not (contains? parts :buffers)))
      (is (not (contains? parts :read))))
    (testing "a document assistant gets its files read, and nothing about code"
      (let [doc (context/fill {:read {:files ["notes/b.md"]} :document "# E"} :exploration read-text never {:paths [] :cache (index/new-cache)})]
        (is (= [{:path "notes/b.md" :text "B"}] (:files doc)))
        (is (not (contains? doc :deps)))))
    (testing "without a spec there is none, and a missing file says it could not be read"
      (let [bare (project {"src/a.clj" "(ns a)"})
            parts (context/fill {:read {:source "src/a.clj" :files ["gone.md"]}} :coding (context/reader bare {}) never {:paths [] :cache (index/new-cache)})]
        (is (nil? (:spec parts)))
        (is (= [] (:deps parts)))
        (is (= context/unreadable (:text (first (:files parts)))))))))

(deftest a-call-may-not-send-some-files
  (let [root (project {"src/a.clj" "(ns a)" ".env" "KEY=1"})]
    (is (nil? (context/refused root {:read {:source "src/a.clj" :files []}} never)))
    (testing "a file that matches a pattern is refused, with the pattern"
      (is (= [".env" ".env"] (context/refused root {:read {:files [".env"]}} never))))
    (testing "a path outside the project is refused"
      (is (= ["../x.clj" :outside] (context/refused root {:read {:source "../x.clj"}} never))))))
