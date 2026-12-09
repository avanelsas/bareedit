(ns bare-edit.spar-host-test
  "Tests of the seam between BareEdit and BareSpar, both ways, as data.
  It covers the view BareEdit gives BareSpar, the effects the host runs, and the events
  BareEdit hands BareSpar. Each checks the smallest fact that shows the crossing worked."
  (:require [bare-edit.editor :as editor]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host :as host]
            [bare-edit.spar.talk :as talk]
            [bare-edit.steps :as steps]
            [clojure.test :refer [deftest is testing]]))

(defn- selected
  "An editor state holding `text`, with the range `from` to `to` selected."
  [text from to]
  (editor/with-selection (editor/new-state text) from to))

(def ^:private state
  "An editor state with buffers that the view takes, and ones it leaves out."
  (assoc steps/initial-state
         :buffers {1 {:buffer/path "src/a.clj" :buffer/state (selected "(def a 1)(def b 2)" 2 2)
                      :buffer/disk {:file/text "(def a 1)(def b 2)" :file/version "v1"}}
                   2 {:buffer/path "notes.md" :buffer/state (editor/new-state "# Notes" :markdown)
                      :buffer/disk {:file/text "" :file/version "v1"}}
                   3 {:buffer/path "src/a.clj" :buffer/state (editor/new-state "(def stale 0)")
                      :buffer/disk {:file/text "(def stale 0)" :file/version "v1"}}
                   4 {:buffer/path :settings :buffer/state (editor/new-state "{}")
                      :buffer/disk {:file/text "{}" :file/version "v1"}}
                   5 {:buffer/path "src/loading.clj"}}
         :active 1
         :paths ["src/a.clj" "notes.md"]
         :results [{:entry/id 9 :entry/kind :eval :entry/status :running :entry/path "src/a.clj" :entry/form "(slow)"}
                   {:entry/id 8 :entry/kind :eval :entry/status :ok :entry/path "src/a.clj" :entry/form "(+ 1 2)" :entry/value "3"
                    :entry/text-hash 42 :entry/line 1}
                   {:entry/id 7 :entry/kind :out :entry/out "printed"}]))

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
  [r]
  (let [s (:state r)]
    (editor/text (get-in s [:buffers (:active s) :buffer/state]))))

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
        (is (= {:buffer/path "src/b.clj" :buffer/goto 4}
               (select-keys (get-in r [:state :buffers (get-in r [:state :active])]) [:buffer/path :buffer/disk :buffer/goto])))
        (is (= [:read] (sent r)))))
    (testing "and without a line, it opens"
      (let [r (did s [:open "src/b.clj" nil])]
        (is (= "src/b.clj" (get-in r [:state :buffers (get-in r [:state :active]) :buffer/path])))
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
    (is (empty? (sent (did (assoc-in state [:buffers 2 :buffer/disk :file/text] "# Notes") [:save "notes.md"])))))
  (testing "a new document opens in a new, active tab, and is saved"
    (let [r (did state [:create-document "docs/x.md" :markdown "# X"])]
      (is (= "docs/x.md" (get-in r [:state :buffers (get-in r [:state :active]) :buffer/path])))
      (is (= "# X" (in-tab r)))
      (is (= [:save] (sent r))))))

(deftest questions-and-focus
  (testing "a question is asked, and the open questions of a kind are taken back"
    (let [r (did state [:ask {:kind :spar/experiment :experiment 1}])]
      (is (= [{:kind :spar/experiment :experiment 1}] (get-in r [:state :questions])))
      (is (empty? (get-in (#'host/run-effect r [:withdraw :spar/experiment]) [:state :questions])))))
  (testing "the focus goes to the pane"
    (is (= [[:focus-assistant]] (:fx (did state [:focus]))))))

(deftest effects-that-send-run-and-toast
  (testing "a request goes out without the keys BareSpar keeps for its reply, which wait with it"
    (let [r (did state [:send :read {:paths ["notes.md"]} {:reply-as :spar/what-next}])
          [[_ req]] (:fx r)]
      (is (= {:op :read :paths ["notes.md"]} (dissoc req :id)))
      (is (= :spar/what-next (get-in r [:state :pending (:id req) :reply-as])))))
  (testing "a run is an evaluation in the results, with the hash of the text it ran on and its experiment"
    (let [r (did state [:run {:path "src/a.clj" :ns "scratch" :code "(+ 1 2)" :limits {:length 50} :timeout 1000
                              :text-hash 42 :experiment 3}])]
      (is (= [:eval] (sent r)))
      (is (= {:entry/kind :eval :entry/path "src/a.clj" :entry/form "(+ 1 2)" :entry/text-hash 42 :entry/experiment 3}
             (select-keys (first (filter :entry/experiment (get-in r [:state :results]))) [:entry/kind :entry/path :entry/form :entry/text-hash :entry/experiment])))))
  (testing "a toast is the editor's"
    (is (= [[:toast :info "Hi."]] (:fx (did state [:toast :info "Hi."]))))))

(deftest an-effect-the-host-does-not-know
  (is (thrown-with-msg? js/Error #"not known" (did state [:goto 3]))))

;; ── What BareEdit hands BareSpar ───────────────────────────────────────

(defn- run
  "The result of running `events` in order through BareEdit's steps, from the state `s`.
  The returned effects are those of the last event."
  [s & events]
  (reduce (fn [r e] (steps/advance (assoc r :fx []) e)) (steps/result s) events))

(defn- request
  [r op]
  (last (filter #(= op (:op %)) (keep #(when (= :send (first %)) (second %)) (:fx r)))))

(defn- message
  "The `:message` event that carries `msg`, as the server sends it."
  [msg]
  [:message (p/encode msg)])

(defn- answer
  "The `:message` event that answers the request `req` with `status` and `extra`."
  [req status extra]
  (message (p/reply (:id req) status extra)))

(def ^:private spar-settings
  "BareSpar's settings as the server sends them, with one provider that has a key."
  {:provider "p" :providers {"p" {:name "p" :adapter :anthropic :url "https://api.example.com/v1" :model "m"}}
   :never-send [] :has-key true})

(def ^:private connected
  "A connected state with BareSpar's settings in, whose project holds a note and `src/a.clj`."
  (:state (run (assoc steps/initial-state :spar {:settings spar-settings} :paths ["notes/idea.md" "src/a.clj"]) [:connected])))

(defn- session
  [r]
  (get-in r [:state :spar :session]))

(defn- started
  "An exploration started through the editor, with its document made and saved."
  []
  (let [r (run connected [:command {:id :spar/start-exploration}] [:answer :start])]
    (run (:state r) (answer (request r :save) :ok {:version "v1"}))))

(defn- coding
  "A coding session started through the editor on `src/a.clj`, opened and loaded."
  []
  (let [r (run connected [:open-file "src/a.clj"])]
    (run (:state r) (answer (request r :read) :ok {:files {"src/a.clj" {:file/text "(defn f [x]\n  (inc x))\n" :file/version "v1"}}})
         [:command {:id :spar/start-coding}])))

(deftest a-reply-with-the-keys-barespar-kept
  (let [r (run (:state (coding)) [:command {:id :spar/what-next :label "What next"}])
        req (request r :read)]
    (is (nil? (:reply-as req)))
    (testing "the reply comes back to BareSpar, which reads it as what it asked for"
      (is (= :no-plan (:kind (last (:notes (session (run (:state r) (answer req :ok {:files {}})))))))))))

(deftest a-call-and-its-events
  (let [r (run (:state (started)) [:spar/send "Hi"])
        req (request r :spar/call)]
    (testing "a server event for the call reaches BareSpar"
      (is (= "So" (get-in (session (run (:state r) (message (p/event :spar/text {:call (:call req) :text "So"}))))
                          [:scratch (:call req) :text]))))
    (testing "its reply ends the call"
      (is (nil? (talk/running (session (run (:state r) (answer req :ok {:value {:move "ask" :text "Who?"} :asked {:role :user :texts []}
                                                                        :answered {:role :assistant :text ""} :usage {}
                                                                        :stop-reason :end :sent {}})))))))
    (testing "a dropped connection ends it too"
      (is (nil? (talk/running (session (run (:state r) [:disconnected]))))))))

(deftest an-evaluation-reaches-barespar
  (let [r (run (:state (coding)) [:command {:id :eval-top-form}])
        r2 (run (:state r) (answer (request r :eval) :error {:out "" :err "ClassCastException" :message "It threw."}))]
    (is (= :offer-send (:kind (last (:notes (session r2))))))))

(deftest what-changes-in-the-editor
  (let [r (started)
        s (:state r)
        id (host/tab-of s "docs/exploration.md")
        old (get-in s [:buffers id :buffer/state])]
    (testing "an edit in the editor is the developer's"
      (is (= :developer (:change/by (last (:changes (session (run s [:editor-state old (editor/replaced old (str (editor/text old) "More.\n"))]))))))))
    (testing "a change read from disk is the disk's"
      (let [r2 (run s [:focus])
            r3 (run (:state r2) (answer (request r2 :read) :ok {:files {"docs/exploration.md" {:file/text (str (editor/text old) "Disk.\n") :file/version "v2"}}}))]
        (is (= :disk (:change/by (last (:changes (session r3))))))))
    (testing "a rename of the document takes the session with it"
      (let [r2 (run s [:command {:id :rename-file}] [:question-path "docs/idea-talk.md"] [:answer :rename])]
        (is (= "docs/idea-talk.md" (:path (session (run (:state r2) (answer (request r2 :rename) :ok {:version "v1"}))))))))))
