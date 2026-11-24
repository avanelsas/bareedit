(ns bare-edit.assistant.steps-test
  "Tests the exploration assistant's steps as values in and values out.
  The model's events and replies are written here, as the server sends them."
  (:require [bare-edit.assistant.steps :as asteps]
            [bare-edit.assistant.session :as session]
            [bare-edit.assistant.talk :as talk]
            [bare-edit.editor :as editor]
            [bare-edit.exploration :as exploration]
            [bare-edit.protocol :as p]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- run
  "The result of running `events` in order, starting from the state `s`.
  The returned effects are those of the last event."
  [s & events]
  (reduce (fn [r e] (steps/advance (assoc r :fx []) e)) (steps/result s) events))

(defn- requests
  "The requests that the result `r` sends."
  [r]
  (keep #(when (= :send (first %)) (second %)) (:fx r)))

(defn- request-of
  "The request for the operation `op` that the result `r` sends, or `nil`."
  [r op]
  (last (filter #(= op (:op %)) (requests r))))

(defn- reply-to
  "The `:message` event that answers the request `req` with `status` and `extra`."
  [req status extra]
  [:message (p/encode (p/reply (:id req) status extra))])

(defn- event
  "The `:message` event of the server event `k` for the call `call`, holding `extra`."
  [call k extra]
  [:message (p/encode (p/event k (assoc extra :call call)))])

(defn- kinds
  "The kinds of the notes of the session in the state `s`."
  [s]
  (mapv :kind (get-in s [:assistant :notes])))

(defn- last-note
  "The latest note of the session in the state `s`, without its `:t`."
  [s]
  (dissoc (last (get-in s [:assistant :notes])) :t))

(def ^:private connected
  "A connected state whose project holds two Markdown files."
  (:state (run (assoc steps/initial-state :paths ["notes/idea.md" "docs/old.md"]) [:connected])))

(defn- started
  "The result of starting an exploration on the default path in the state `s`."
  [s]
  (run s [:command {:id :start-exploration}] [:answer :start]))

(defn- document
  "The text of the session's document in the state `s`."
  [s]
  (editor/text (session/document-state s)))

(def ^:private idea
  "A suggestion that adds the developer's idea to its section, as the model writes it."
  {:section "The idea as first stated" :op "add" :find "" :text "\"Flashcards from my notes.\""})

(defn- replied
  "The result of a whole talk turn from the state `s`: `text` sent, the events, the reply.
  The reply makes the suggestion `suggestion`, or none when it is `nil`."
  [s text suggestion]
  (let [r (run s [:assistant-send text])
        req (request-of r :assistant/call)
        id (:id req)
        value {:move "restate" :text "So you want cards." :suggestion suggestion}]
    (apply run (:state r)
           (concat [(event id :assistant/move {:move "restate"})
                    (event id :assistant/text {:text "So you "})
                    (event id :assistant/text {:text "want cards."})]
                   (when suggestion
                     [(event id :assistant/suggestion-follows {})
                      (event id :assistant/suggestion {:suggestion suggestion})])
                   [(reply-to req :ok {:value value
                                       :message {:role "user" :content [{:type "text" :text text}]}
                                       :content [{:type "text" :text "{}"}]
                                       :usage {:input 4 :output 100}
                                       :stop-reason "end_turn"
                                       :sent {:model "m"}})]))))

;; ── Start and continue ─────────────────────────────────────────────────

(deftest starting-an-exploration
  (let [r (run connected [:command {:id :start-exploration}])]
    (testing "the path is asked for, starting from the default"
      (is (= {:kind :exploration :path asteps/default-path} (first (get-in r [:state :questions]))))))
  (let [{s :state :as r} (started connected)]
    (testing "the template is written to the new file, which opens in a tab"
      (is (= (exploration/markdown) (document s)))
      (is (= asteps/default-path (get-in s [:buffers (:active s) :path])))
      (is (= asteps/default-path (:path (request-of r :save)))))
    (testing "the pane says what is sent, then what to do, and nothing is sent to the model"
      (is (= [:privacy :opening] (kinds s)))
      (is (nil? (request-of r :assistant/call))))
    (testing "starting again while one is open is refused"
      (is (nil? (get-in (run s [:command {:id :start-exploration}]) [:state :questions 0]))))
    (testing "a second session in the same page does not say what is sent again"
      (let [s2 (:state (run s [:command {:id :exit-exploration}]
                            [:command {:id :start-exploration}]
                            [:question-path "docs/two.md"]
                            [:answer :start]))]
        (is (= [:opening] (kinds s2)))))))

(deftest a-path-that-exists
  (let [s (:state (run connected [:command {:id :start-exploration}] [:question-path "docs/old.md"]))]
    (is (str/starts-with? (steps/question-problem s (first (:questions s))) "A file with that path exists"))
    (testing "the question stays open"
      (is (seq (:questions (:state (run s [:answer :start]))))))))

(deftest continuing-an-exploration
  (let [r (run connected [:open-file "docs/old.md"])
        read (request-of r :read)
        s (:state (run (:state r) (reply-to read :ok {:files {"docs/old.md" {:text "# Exploration\n" :version "v1"}}})))
        r2 (run s [:command {:id :continue-exploration}])
        call (request-of r2 :assistant/call)]
    (testing "the open file becomes the document, and Where were we? is sent as a turn"
      (is (= "docs/old.md" (get-in r2 [:state :assistant :path])))
      (is (= asteps/continue-words (get-in call [:parts :text])))
      (is (= "# Exploration\n" (get-in call [:parts :document])))
      (is (= asteps/continue-words (:text (first (get-in r2 [:state :assistant :talk]))))))
    (testing "a file that is not Markdown cannot be continued"
      (is (nil? (:assistant (:state (run connected [:command {:id :continue-exploration}]))))))))

;; ── A turn ─────────────────────────────────────────────────────────────

(deftest a-turn
  (let [s (:state (started connected))
        r (run s [:assistant-send "I want flashcards."])
        req (request-of r :assistant/call)
        a (get-in r [:state :assistant])]
    (testing "the turn and the call are facts, and the call sends the parts"
      (is (= :talk (:recipe req)))
      (is (= {:talk [] :result nil :text "I want flashcards." :files []
              :document (exploration/markdown) :pending []}
             (:parts req)))
      (is (= {:role :developer :call (:id req) :text "I want flashcards."}
             (dissoc (last (:talk a)) :t)))
      (is (= (:id req) (:from (last (:calls a)))))
      (is (= (:id req) (:id (talk/running a)))))
    (let [s2 (:state (replied s "I want flashcards." idea))
          a2 (:assistant s2)
          turn (last (:talk a2))]
      (testing "the reply makes the assistant turn, with its move, text and suggestion"
        (is (= {:role :assistant :move :restate :text "So you want cards." :suggestion 1}
               (select-keys turn [:role :move :text :suggestion])))
        (is (nil? (talk/running a2)))
        (is (= "end_turn" (:stop-reason (last (:replies a2))))))
      (testing "the suggestion is placed against the document the call sent"
        (is (= :pending (:status (talk/suggestion-status a2 (first (:suggestions a2))))))
        (is (= :add (:op (first (:suggestions a2))))))
      (testing "the scratch of the call is dropped, and the request as sent is kept"
        (is (nil? (get-in a2 [:scratch (:call turn)])))
        (is (= {:call (:call turn) :body {:model "m"}} (:last-sent a2))))
      (testing "the next call sends the earlier messages and what became of the suggestion"
        (let [req2 (request-of (run s2 [:assistant-send "Go on."]) :assistant/call)]
          (is (= 2 (count (get-in req2 [:parts :talk]))))
          (is (= {:id 1 :status :pending} (get-in req2 [:parts :result])))
          (is (= [1] (map :id (get-in req2 [:parts :pending])))))))))

(deftest what-arrives-while-a-reply-runs
  (let [s (:state (started connected))
        r (run s [:assistant-send "Hi"])
        id (:id (request-of r :assistant/call))
        a (get-in (run (:state r)
                       (event id :assistant/move {:move "ask"})
                       (event id :assistant/text {:text "Who "})
                       (event id :assistant/text {:text "has it?"}))
                  [:state :assistant])]
    (is (= {:move :ask :text "Who has it?"} (get-in a [:scratch id])))
    (testing "events of another call change nothing"
      (is (= (get-in r [:state :assistant])
             (get-in (run (:state r) (event 999 :assistant/text {:text "x"})) [:state :assistant]))))))

(deftest a-message-waits-for-the-reply
  (let [s (:state (started connected))
        r (run s [:assistant-send "First"])
        req (request-of r :assistant/call)
        r2 (run (:state r) [:assistant-send "Second"])]
    (testing "nothing is sent while the reply runs, and the message waits"
      (is (nil? (request-of r2 :assistant/call)))
      (is (= "Second" (get-in r2 [:state :assistant :queued]))))
    (testing "when the reply ends, the waiting message is sent"
      (let [r3 (run (:state r2) (reply-to req :ok {:value {:move "ask" :text "Ok." :suggestion nil}
                                                   :message {} :content [] :usage {} :stop-reason "end_turn"
                                                   :sent {}}))]
        (is (= "Second" (get-in (request-of r3 :assistant/call) [:parts :text])))
        (is (nil? (get-in r3 [:state :assistant :queued])))))))

(deftest a-call-that-fails
  (let [s (:state (started connected))
        r (run s [:assistant-send "Hi"])
        req (request-of r :assistant/call)
        a (get-in (run (:state r) (reply-to req :error {:message "The service is busy. Try again in a moment."}))
                  [:state :assistant])]
    (is (nil? (talk/running a)))
    (is (= "The service is busy. Try again in a moment." (:error (last (:replies a)))))
    (is (= {:kind :error :message "The service is busy. Try again in a moment."} (dissoc (last (:notes a)) :t)))
    (testing "a call that runs when the connection closes ends as failed"
      (let [a2 (get-in (run (:state r) [:disconnected]) [:state :assistant])]
        (is (nil? (talk/running a2)))
        (is (:error (last (:replies a2))))))))

(deftest a-suggestion-that-cannot-be-placed
  (let [s (:state (replied (:state (started connected)) "Hi"
                           {:section "The problem" :op "replace" :find "nowhere" :text "x"}))
        a (:assistant s)]
    (is (nil? (:at (first (:suggestions a)))))
    (is (= {:kind :unplaced :section "The problem" :find "nowhere" :reason :not-found :count 0}
           (last-note s)))))

(deftest stopping-a-reply
  (let [r (run (:state (started connected)) [:assistant-send "Hi"])
        id (:id (request-of r :assistant/call))]
    (is (= {:call id} (select-keys (request-of (run (:state r) [:assistant-stop]) :assistant/stop) [:call])))
    (testing "with no reply running, nothing is sent"
      (is (empty? (requests (run (:state (started connected)) [:assistant-stop])))))))

;; ── Answers ────────────────────────────────────────────────────────────

(deftest a-bare-yes-accepts-the-latest-suggestion
  (let [s (:state (replied (:state (started connected)) "Hi" idea))
        s2 (:state (run s [:assistant-send "yes"]))
        a (:assistant s2)]
    (testing "the edit is made in the document, as a change by the suggestion"
      (is (str/includes? (document s2) "## The idea as first stated\n\n\"Flashcards from my notes.\"\n"))
      (is (= [1] (:by (last (:changes a)))))
      (is (= 1 (count (:changes a)))))
    (testing "the decision is a fact, and a note says so"
      (is (= :accepted (:decision (talk/decision-of a 1))))
      (is (= {:kind :accepted :ids [1]} (last-note s2))))
    (testing "a bare yes with nothing pending is talk"
      (is (= "yes" (get-in (request-of (run s2 [:assistant-send "yes"]) :assistant/call) [:parts :text]))))))

(deftest an-edit-is-a-change-by-the-developer
  (let [accepted (:state (run (:state (replied (:state (started connected)) "Hi" idea)) [:assistant-send "yes"]))
        s (:state (replied accepted "Shorter?"
                           {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}))
        id (session/buffer-id s)
        old (get-in s [:buffers id :state])
        edited (editor/replaced old (str/replace (document s) "Flashcards" "Flashcardz"))
        s2 (:state (run s [:editor-state old edited]))
        a (:assistant s2)]
    (is (= :developer (:by (last (:changes a)))))
    (is (= 2 (talk/version a)))
    (testing "the suggestion its edit touched is stale, and cannot be accepted"
      (is (= :stale (:status (talk/suggestion-status a (second (:suggestions a))))))
      (is (= {:kind :not-answered :id 2 :reason :stale :by :developer}
             (last-note (:state (run s2 [:assistant-send "yes 2"])))))
      (is (= {:kind :rejected :ids [2]} (last-note (:state (run s2 [:assistant-send "no stale"]))))))
    (testing "an editor state with the same text is no change"
      (let [same (.-state (.update ^js edited #js {:selection #js {:anchor 0}}))]
        (is (= 2 (talk/version (get-in (run s2 [:editor-state edited same]) [:state :assistant]))))))))

(deftest answers-that-cannot-apply
  (let [s (:state (replied (:state (started connected)) "Hi" idea))]
    (is (= {:kind :not-answered :id 9 :reason :unknown} (last-note (:state (run s [:assistant-send "yes 9"])))))
    (is (= {:kind :not-answered :id 1 :reason :rejected}
           (last-note (:state (run s [:assistant-send "no"] [:assistant-send "no 1"])))))
    (is (= {:kind :no-review} (last-note (:state (run s [:assistant-send "yes all"])))))))

;; ── Controls ───────────────────────────────────────────────────────────

(deftest pointing-to-files
  (let [s (:state (started connected))
        s2 (:state (run s [:assistant-send "read notes/idea.md"]))]
    (is (= ["notes/idea.md"] (talk/files-now (get-in s2 [:assistant :reads]))))
    (is (= {:kind :reads :path "notes/idea.md"} (last-note s2)))
    (is (= {:kind :no-file :path "notes/idee.md"} (last-note (:state (run s [:assistant-send "read notes/idee.md"])))))
    (is (= {:kind :files :paths ["notes/idea.md"]} (last-note (:state (run s2 [:assistant-send "files"])))))
    (testing "a call sends the files pointed to"
      (is (= ["notes/idea.md"] (get-in (request-of (run s2 [:assistant-send "Hi"]) :assistant/call) [:parts :files]))))
    (let [s3 (:state (run s2 [:assistant-send "forget notes/idea.md"]))]
      (is (= [] (talk/files-now (get-in s3 [:assistant :reads]))))
      (is (= {:kind :forgets :path "notes/idea.md"} (last-note s3))))))

(deftest listing-the-pending-suggestions
  (let [s (:state (started connected))]
    (is (= {:kind :pending :ids []} (last-note (:state (run s [:assistant-send "pending"])))))
    (is (= {:kind :pending :ids [1]} (last-note (:state (run (:state (replied s "Hi" idea)) [:assistant-send "pending"])))))))

;; ── Exit ───────────────────────────────────────────────────────────────

(deftest exiting
  (let [s (:state (started connected))]
    (testing "a running reply keeps the session open"
      (is (:assistant (:state (run (:state (run s [:assistant-send "Hi"])) [:command {:id :exit-exploration}])))))
    (testing "otherwise the session ends"
      (is (nil? (:assistant (:state (run s [:command {:id :exit-exploration}]))))))))
