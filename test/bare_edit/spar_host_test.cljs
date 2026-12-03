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

(defn- did
  "The result of BareSpar's effect `fx` on the state `s`, as the host does it."
  [s fx]
  (#'host/run-effect {:state (assoc s :next-buffer 6 :conn :open) :fx []} fx))

(defn- sent
  "The operations of the requests in the effects of the result `r`, in order."
  [r]
  (keep #(when (= :send (first %)) (:op (second %))) (:fx r)))

(defn- in-tab
  "The text of the active tab of the result `r`."
  [r]
  (let [s (:state r)]
    (editor/text (get-in s [:buffers (:active s) :state]))))

(deftest showing-a-file
  (let [s (assoc state :active 2 :paths ["src/a.clj" "notes.md" "src/b.clj"])]
    (testing "an open file's tab, with the cursor at the line when one is given"
      (let [r (did s [:open "src/a.clj" 3])]
        (is (= 1 (get-in r [:state :active])))
        (is (= [[:goto 3]] (:fx r)))))
    (testing "without a line, the cursor stays"
      (let [r (did s [:open "src/a.clj" nil])]
        (is (= 1 (get-in r [:state :active])))
        (is (empty? (:fx r)))))
    (testing "a file in no tab opens in a new one, which loads, and the cursor goes to the line"
      (let [r (did s [:open "src/b.clj" 4])]
        (is (= {:path "src/b.clj" :loading? true :goto 4}
               (select-keys (get-in r [:state :buffers (get-in r [:state :active])]) [:path :loading? :goto])))
        (is (= [:read] (sent r)))))
    (testing "and without a line, it opens"
      (let [r (did s [:open "src/b.clj" nil])]
        (is (= "src/b.clj" (get-in r [:state :buffers (get-in r [:state :active]) :path])))
        (is (= [:read] (sent r)))))))

(deftest changing-a-tab
  (testing "an edit is made in the file's tab"
    (is (= "# Ideas" (in-tab (did (assoc state :active 2) [:edit "notes.md" [[2 7 "Ideas"]]])))))
  (testing "a selection is made in the file's tab, which becomes active"
    (is (= {:path "notes.md" :selection [2 7]} (:active (host/view (:state (did state [:select "notes.md" 2 7])))))))
  (testing "a file in no tab is left alone"
    (is (= state (:state (#'host/run-effect {:state state :fx []} [:edit "src/b.clj" [[0 0 "x"]]]))))))

(deftest saving-and-making-files
  (testing "a tab with unsaved changes is saved"
    (is (= [:save] (sent (did state [:save "notes.md"]))))
    (is (empty? (sent (did (assoc-in state [:buffers 2 :disk-text] "# Notes") [:save "notes.md"])))))
  (testing "a new document opens in a new, active tab, and is saved"
    (let [r (did state [:create-document "docs/x.md" :markdown "# X"])]
      (is (= "docs/x.md" (get-in r [:state :buffers (get-in r [:state :active]) :path])))
      (is (= "# X" (in-tab r)))
      (is (= [:save] (sent r))))))

(deftest questions-and-focus
  (testing "a question is asked, and the open questions of a kind are taken back"
    (let [r (did state [:ask {:kind :spar/experiment :experiment 1}])]
      (is (= [{:kind :spar/experiment :experiment 1}] (get-in r [:state :questions])))
      (is (empty? (get-in (#'host/run-effect r [:withdraw :spar/experiment]) [:state :questions])))))
  (testing "the focus goes to the pane"
    (is (= [[:focus-assistant]] (:fx (did state [:focus]))))))

(deftest what-barespar-may-not-do
  (testing "an effect the host does not know is an error"
    (is (thrown-with-msg? js/Error #"not known" (did state [:goto 3]))))
  (testing "a change of the page state outside :spar is found"
    (is (= [:questions] (#'host/changed-outside-spar state (assoc state :questions [{:kind :close}]))))
    (is (empty? (#'host/changed-outside-spar state (assoc-in state [:spar :pane :draft] "x"))))))
