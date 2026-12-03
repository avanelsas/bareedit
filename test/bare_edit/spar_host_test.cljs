(ns bare-edit.spar-host-test
  "Tests of the view of the editor that BareEdit gives BareSpar, as data."
  (:require [bare-edit.editor :as editor]
            [bare-edit.spar-host :as host]
            [bare-edit.steps :as steps]
            [clojure.test :refer [deftest is testing]]))

(defn- selected
  "An editor state holding `text`, with the range `from` to `to` selected."
  [text from to]
  (editor/with-selection (editor/new-state text) from to))

(def ^:private state
  "An editor state with buffers that the view takes, and ones it leaves out."
  (assoc steps/initial-state
         :buffers {1 {:path "src/a.clj" :state (selected "(def a 1)(def b 2)" 2 2)}
                   2 {:path "notes.md" :state (editor/new-state "# Notes" :markdown)}
                   3 {:path "src/a.clj" :state (editor/new-state "(def stale 0)")}
                   4 {:path :settings :state (editor/new-state "{}")}
                   5 {:path "src/loading.clj"}}
         :active 1
         :paths ["src/a.clj" "notes.md"]
         :results [{:id 9 :kind :eval :status :running :path "src/a.clj" :form "(slow)"}
                   {:id 8 :kind :eval :status :ok :path "src/a.clj" :form "(+ 1 2)" :value "3"
                    :text-hash 42 :line 1}
                   {:id 7 :kind :out :out "printed"}]))

(deftest the-open-files
  (let [{:keys [open]} (host/view state)]
    (testing "each loaded file of the project once, with its text, language, REPL and form ranges"
      (is (= #{"src/a.clj" "notes.md"} (set (keys open))))
      (is (= {:text "(def a 1)(def b 2)" :language :clojure :repl :clj :forms [[0 9] [9 18]]} (get open "src/a.clj")))
      (is (nil? (get-in open ["notes.md" :repl])) "a file no REPL evaluates"))
    (testing "of two buffers on one path, the one with the lowest id"
      (is (= "(def a 1)(def b 2)" (get-in open ["src/a.clj" :text]))))
    (testing "the settings file and a file still loading are left out"
      (is (not (contains? open :settings)))
      (is (not (contains? open "src/loading.clj"))))))

(deftest the-active-tab
  (testing "its path and selection"
    (is (= {:path "src/a.clj" :selection [2 2]} (:active (host/view state)))))
  (testing "none without a loaded tab of the project"
    (is (nil? (:active (host/view (assoc state :active 4)))))
    (is (nil? (:active (host/view (assoc state :active 5)))))
    (is (nil? (:active (host/view (assoc state :active nil)))))))

(deftest the-latest-evaluation
  (testing "the newest that ended, in BareSpar's keys only"
    (is (= {:path "src/a.clj" :repl :clj :form "(+ 1 2)" :status :ok :value "3" :text-hash 42}
           (:last-evaluation (host/view state)))))
  (testing "none while the only one runs"
    (is (nil? (:last-evaluation (host/view (assoc state :results [(first (:results state))])))))))

(deftest the-rest-of-the-view
  (let [v (host/view state)]
    (is (= ["src/a.clj" "notes.md"] (:paths v)))
    (is (false? (:connected? v)))
    (is (true? (:connected? (host/view (assoc state :conn :open)))))))
