(ns bare-edit.spar.context-test
  "Tests that a call's files are read in one place, a buffer's text over the disk."
  (:require [bare-edit.spar.context :as context]
            [bare-edit.spar.index :as index]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.seam :as seam]
            [clojure.string :as str]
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
  (:never-send sp/default-settings))

(def ^:private coding-talk
  "The parts a coding question's recipe names that come from files."
  [:source :deps :spec :plan-step :signatures])

(deftest a-call-is-one-snapshot
  (let [root (project {"src/a.clj" "(ns a) ; on disk"
                       "deps.edn" "{:deps {}}"
                       "docs/spec.md" "# Spec\n"
                       "notes/b.md" "B"})
        read-text (context/reader (seam/resolver root) {"src/a.clj" "(ns a) ; in the buffer"})
        parts (context/fill {:read {:source "src/a.clj" :files ["notes/b.md"]} :buffers {"x" "y"} :text "How?"}
                            :coding read-text never {:paths [] :cache (index/new-cache)} coding-talk)]
    (testing "a file open in a buffer goes as the buffer, another as on disk"
      (is (= {:path "src/a.clj" :text "(ns a) ; in the buffer"} (:source parts)))
      (is (= [{:path "notes/b.md" :text "B"}] (:files parts))))
    (testing "the dependency files that exist, and the spec, are added"
      (is (= [{:path "deps.edn" :text "{:deps {}}"}] (:deps parts)))
      (is (= {:path "docs/spec.md" :text "# Spec\n"} (:spec parts))))
    (testing "what was asked for, and the buffers, are not sent on as parts"
      (is (not (contains? parts :buffers)))
      (is (not (contains? parts :read))))
    (testing "a call gets only the parts its recipe names"
      (let [doc (context/fill {:read {:files ["notes/b.md"]} :document "# E"} :exploration read-text never
                              {:paths [] :cache (index/new-cache)} [:files :document])]
        (is (= [{:path "notes/b.md" :text "B"}] (:files doc)))
        (is (not-any? #(contains? doc %) [:source :deps :spec :plan-step]))))
    (testing "an assistant reads no document its row does not name, whatever the recipe says"
      (is (nil? (:spec (context/fill {:read {:files []}} :exploration read-text never
                                     {:paths [] :cache (index/new-cache)} [:spec])))))
    (testing "without a spec there is none, and a missing file says it could not be read"
      (let [bare (project {"src/a.clj" "(ns a)"})
            parts (context/fill {:read {:source "src/a.clj" :files ["gone.md"]}} :coding (context/reader (seam/resolver bare) {}) never {:paths [] :cache (index/new-cache)} coding-talk)]
        (is (nil? (:spec parts)))
        (is (= [] (:deps parts)))
        (is (= context/unreadable (:text (first (:files parts)))))))))

(deftest a-call-may-not-send-some-files
  (let [root (project {"src/a.clj" "(ns a)" ".env" "KEY=1"})]
    (is (nil? (context/refused (seam/resolver root) {:read {:source "src/a.clj" :files []}} never)))
    (testing "a file that matches a pattern is refused, with the pattern"
      (is (= [".env" ".env"] (context/refused (seam/resolver root) {:read {:files [".env"]}} never))))
    (testing "a path outside the project is refused"
      (is (= ["../x.clj" :outside] (context/refused (seam/resolver root) {:read {:source "../x.clj"}} never))))
    (testing "a name in other letters is refused, since the file system may find the same file"
      (is (= [".ENV" ".env"] (context/refused (seam/resolver root) {:read {:files [".ENV"]}} never))))
    (testing "a symlink with another name is refused by the file it leads to"
      (fs/create-sym-link (fs/path root "config.txt") (fs/path root ".env"))
      (is (= ["config.txt" ".env"] (context/refused (seam/resolver root) {:read {:files ["config.txt"]}} never))))))

(deftest a-coding-call-gets-the-step-being-worked-on
  (let [plan-text (str "# Plan\n\n## Goal\n\n## Steps\n\n- **1. Find the marks** (done)\n\n"
                       "- **2. Make cards** (doing)\n  Delivers: a card per mark.\n\n## Risks\n")
        root (project {"src/a.clj" "(ns a)" "docs/plan.md" plan-text})
        fill (fn [buffers wanted] (context/fill {:read {:source "src/a.clj" :files []}} :coding
                                                (context/reader (seam/resolver root) buffers) never
                                                {:paths [] :cache (index/new-cache)} wanted))]
    (is (= {:path "docs/plan.md" :text "- **2. Make cards** (doing)\n  Delivers: a card per mark."}
           (:plan-step (fill {} [:plan-step]))))
    (testing "an open buffer of the plan wins over the disk"
      (is (= "- **1. Find the marks** (doing)"
             (:text (:plan-step (fill {"docs/plan.md" (str/replace plan-text "(done)" "(doing)")} [:plan-step]))))))
    (testing "a call whose recipe does not name it does not get it"
      (is (not (contains? (fill {} [:source]) :plan-step))))))

(deftest what-next-gets-the-plan-the-acceptance-and-the-outline
  (let [root (project {"src/a.clj" "(ns a)\n(defn f [x] x)\n"
                       "docs/plan.md" "# Plan\n\n## Steps\n"
                       "docs/spec.md" "# Spec\n\n## Acceptance\n\n- f returns x.\n\n## Open questions\n"})
        parts (context/fill {:read {:files []}} :coding (context/reader (seam/resolver root) {}) never
                            {:paths ["src/a.clj"] :cache (index/new-cache)} [:plan :acceptance :outline])]
    (is (= {:path "docs/plan.md" :text "# Plan\n\n## Steps\n"} (:plan parts)))
    (is (= {:path "docs/spec.md" :text "- f returns x."} (:acceptance parts)))
    (is (= "a\n  f [x]" (:outline parts)))))

