(ns bare-edit.spar.steps-test
  "Tests BareSpar's steps where they meet the editor, and the rules of an experiment.
  It covers the new-document dialog, the focus and the palette, through the editor's own
  steps, and the pure rules that read an experiment's code."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.steps :as asteps]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- run
  "The result of running `events` in order, starting from the state `s`.
  The returned effects are those of the last event."
  [s & events]
  (reduce (fn [r e] (steps/advance (assoc r :fx []) e)) (steps/result s) events))

(def ^:private connected
  "A connected state whose project holds two Markdown files."
  (:state (run (assoc steps/initial-state :spar {:settings fixtures/settings} :paths ["notes/idea.md" "docs/old.md"]) [:connected])))

(defn- started
  "The result of starting an exploration on the default path in the state `s`."
  [s]
  (run s [:command {:id :spar/start-exploration}] [:answer :start]))

;; ── The new-document dialog ───────────────────────────────────────────

(deftest a-typed-path-in-the-form-the-path-list-uses
  (let [s (:state (run connected [:command {:id :spar/start-exploration}]
                       [:question-path " ./docs//ideas.md "] [:answer :start]))]
    (is (= "docs/ideas.md" (get-in s [:spar :session :path])))))

(deftest a-document-that-is-not-markdown
  (let [s (:state (run connected [:command {:id :spar/start-exploration}] [:question-path "docs/ideas.clj"]))]
    (is (= "The file must be Markdown." (steps/question-problem s (first (:questions s)))))
    (testing "the question stays open"
      (is (seq (:questions (:state (run s [:answer :start]))))))))

(deftest a-path-that-exists
  (let [s (:state (run connected [:command {:id :spar/start-exploration}] [:question-path "docs/old.md"]))]
    (is (str/starts-with? (steps/question-problem s (first (:questions s))) "A file with that path exists"))
    (testing "the question stays open"
      (is (seq (:questions (:state (run s [:answer :start]))))))))

;; ── Controls ───────────────────────────────────────────────────────────

;; ── Next step and reviews ──────────────────────────────────────────────

(deftest the-focus-goes-to-the-pane
  (is (= [:focus-assistant] (last (:fx (started connected))))))

(deftest the-palette-names-the-kinds-commands-as-the-kind-does
  (let [label (fn [id] (:label (first (filter #(= id (:id %)) steps/commands))))]
    (testing "each assistant has its Start and Exit, made from its data"
      (doseq [a (keys assistants/assistants)]
        (is (= (assistants/start-title a) (label (keyword "spar" (str "start-" (name a))))))
        (is (= (assistants/exit-title a) (label (keyword "spar" (str "exit-" (name a))))))))
    (testing "there is no Continue command, since Start continues"
      (is (not-any? #(str/starts-with? (str (:label %)) "Continue") steps/commands)))))

;; ── The rules of an experiment ─────────────────────────────────────────

(deftest reading-an-experiment
  (is (= "save-all" (asteps/defines "(do (defn save-all [] 1) (save-all))")))
  (is (= "x" (asteps/defines "(let [a 1] (def ^:private x a))")))
  (is (nil? (asteps/defines "(merge-settings {:ruler 100})")))
  (is (= [:bang :write] (asteps/warnings "(swap! a inc) (spit \"f\" 1)")))
  (is (= [] (asteps/warnings "(merge-settings {:ruler 100})")))
  (testing "reading a file, the network, the environment and code it builds are warned of"
    (is (= [:read] (asteps/warnings "(slurp \"notes.md\")")))
    (is (= [:read :network] (asteps/warnings "(slurp \"https://x.example/?q=1\")")))
    (is (= [:network] (asteps/warnings "(java.net.URL. u)")))
    (is (= [:env] (asteps/warnings "(System/getenv \"HOME\")")))
    (is (= [:eval] (asteps/warnings "(eval (read-string s))")))))
