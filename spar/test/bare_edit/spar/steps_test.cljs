(ns bare-edit.spar.steps-test
  "Tests the assistant's steps as values in and values out.
  The model's events and replies are written here, as the server sends them."
  (:require [bare-edit.editor :as editor]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host :as host]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.steps :as asteps]
            [bare-edit.spar.talk :as talk]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- session-of
  "BareSpar's session in the page state `s`, or `nil` when none is open."
  [s]
  (get-in s [:spar :session]))

(defn- document-tab
  "The id of the tab that holds the document of the session in the state `s`, or `nil`."
  [s]
  (host/tab-of s (:path (session-of s))))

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
  (mapv :kind (get-in s [:spar :session :notes])))

(defn- last-note
  "The latest note of the session in the state `s`, without its `:t`."
  [s]
  (dissoc (last (get-in s [:spar :session :notes])) :t))

(def ^:private connected
  "A connected state whose project holds two Markdown files."
  (:state (run (assoc steps/initial-state :spar {:settings fixtures/settings} :paths ["notes/idea.md" "docs/old.md"]) [:connected])))

(defn- started
  "The result of starting an exploration on the default path in the state `s`."
  [s]
  (run s [:command {:id :spar/start-exploration}] [:answer :start]))

(defn- document
  "The text of the session's document in the state `s`."
  [s]
  (editor/text (get-in s [:buffers (document-tab s) :state])))

(def ^:private idea
  "A suggestion that adds the developer's idea to its section, as the model writes it."
  {:section "The idea as first stated" :op "add" :find "" :text "\"Flashcards from my notes.\""})

(defn- replied
  "The result of a whole talk turn from the state `s`: `text` sent, the events, the reply.
  The reply makes the suggestion `suggestion`, or none when it is `nil`."
  [s text suggestion]
  (let [r (run s [:spar/send text])
        req (request-of r :spar/call)
        id (:call req)
        value {:move "restate" :text "So you want cards." :suggestion suggestion}]
    (apply run (:state r)
           (concat [(event id :spar/move {:move "restate"})
                    (event id :spar/text {:text "So you "})
                    (event id :spar/text {:text "want cards."})]
                   (when suggestion
                     [(event id :spar/suggestion-follows {})
                      (event id :spar/suggestion {:suggestion suggestion})])
                   [(reply-to req :ok {:value value
                                       :asked {:role :user :texts [text]}
                                       :answered {:role :assistant :text "{}" :provider-data {:content [{:type "text" :text "{}"}]}}
                                       :usage {:input 4 :output 100}
                                       :stop-reason :end
                                       :sent {:model "m"}})]))))

(defn- answered
  "The state after the bare answer `word`, `yes` or `no`, from the state `s`, and the reply.
  A bare answer also goes to the model as a turn, and the model's reply asks a question."
  [s word]
  (let [r (run s [:spar/send word])
        req (request-of r :spar/call)]
    (:state (run (:state r) (reply-to req :ok {:value {:move "ask" :text "Who has it?" :suggestion nil}
                                               :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                               :usage {} :stop-reason :end :sent {}})))))

;; ── Start and continue ─────────────────────────────────────────────────

(deftest starting-an-exploration
  (let [r (run connected [:command {:id :spar/start-exploration}])]
    (testing "the path is asked for, starting from the default"
      (is (= {:kind :spar/new-document :assistant :exploration :path "docs/exploration.md" :language :markdown}
             (first (get-in r [:state :questions]))))))
  (let [{s :state :as r} (started connected)]
    (testing "the template is written to the new file, which opens in a tab"
      (is (= (documents/markdown :exploration) (document s)))
      (is (= "docs/exploration.md" (get-in s [:buffers (:active s) :path])))
      (is (= "docs/exploration.md" (:path (request-of r :save))))
      (is (= :exploration (get-in s [:spar :session :kind]))))
    (testing "the pane says what is sent, then what to do, and nothing is sent to the model"
      (is (= [:privacy :opening] (kinds s)))
      (is (nil? (request-of r :spar/call))))
    (testing "starting again while one is open is refused"
      (is (nil? (get-in (run s [:command {:id :spar/start-exploration}]) [:state :questions 0]))))
    (testing "a second session in the same page does not say what is sent again"
      (let [s2 (:state (run s [:command {:id :spar/exit-exploration}]
                            [:command {:id :spar/start-exploration}]))]
        (testing "and with the exploration still in the open tab, Start continues it"
          (is (= [:continuing] (kinds s2))))))))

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

(defn- with-open-file
  "The state `s` with the Markdown file `path` open in a tab, holding `text`."
  [s path text]
  (let [r (run s [:open-file path])]
    (:state (run (:state r) (reply-to (request-of r :read) :ok {:files {path {:text text :version "v1"}}})))))

(deftest starting-from-an-exploration-in-the-open-tab
  (let [s (with-open-file connected "docs/old.md" (documents/markdown :exploration))
        r (run s [:command {:id :spar/start-exploration}])
        call (request-of r :spar/call)]
    (testing "Start continues the open exploration at once, a note says so, and Where were we? is sent"
      (is (empty? (get-in r [:state :questions])))
      (is (= "docs/old.md" (get-in r [:state :spar :session :path])))
      (is (= {:kind :continuing :path "docs/old.md"} (dissoc (last (get-in r [:state :spar :session :notes])) :t)))
      (is (= asteps/continue-words (get-in call [:parts :text])))
      (is (= asteps/continue-words (:text (first (get-in r [:state :spar :session :talk]))))))
    (testing "a Markdown file that is not an exploration is not continued, and the question says which"
      (let [r2 (run (with-open-file connected "notes/idea.md" "# Idea\n") [:command {:id :spar/start-exploration}])]
        (is (nil? (get-in r2 [:state :spar :session])))
        (is (= {:kind :spar/new-document :assistant :exploration :path "docs/exploration.md" :language :markdown :passed-over "notes/idea.md"}
               (first (get-in r2 [:state :questions]))))))))

;; ── A turn ─────────────────────────────────────────────────────────────

(deftest a-turn
  (let [s (:state (started connected))
        r (run s [:spar/send "I want flashcards."])
        req (request-of r :spar/call)
        a (get-in r [:state :spar :session])]
    (testing "the turn and the call are facts, and the call names its kind and role, and sends the parts"
      (is (= [:exploration :talk] [(:assistant req) (:recipe req)]))
      (is (= {:talk [] :result nil :text "I want flashcards." :read {:files []}
              :document (documents/markdown :exploration) :pending []}
             (:parts req)))
      (is (= {:role :developer :call (:call req) :text "I want flashcards."}
             (dissoc (last (:talk a)) :t)))
      (is (= (:call req) (:from (last (:calls a)))))
      (is (= (:call req) (:id (talk/running a)))))
    (let [s2 (:state (replied s "I want flashcards." idea))
          a2 (session-of s2)
          turn (last (:talk a2))]
      (testing "the reply makes the assistant turn, with its move, text and suggestion"
        (is (= {:role :assistant :move :restate :text "So you want cards." :suggestion 1}
               (select-keys turn [:role :move :text :suggestion])))
        (is (nil? (talk/running a2)))
        (is (= :end (:stop-reason (last (:replies a2))))))
      (testing "the suggestion is placed against the document the call sent"
        (is (= :pending (:status (talk/suggestion-status a2 (first (:suggestions a2))))))
        (is (= :add (:op (first (:suggestions a2))))))
      (testing "the scratch of the call is dropped, and the request as sent is kept"
        (is (nil? (get-in a2 [:scratch (:call turn)])))
        (is (= {:call (:call turn) :body {:model "m"}} (:last-sent a2))))
      (testing "the next call sends the earlier messages and what became of the suggestion"
        (let [req2 (request-of (run s2 [:spar/send "Go on."]) :spar/call)]
          (is (= 2 (count (get-in req2 [:parts :talk]))))
          (is (= {:id 1 :status :pending} (get-in req2 [:parts :result])))
          (is (= [1] (map :id (get-in req2 [:parts :pending])))))))))

(deftest what-arrives-while-a-reply-runs
  (let [s (:state (started connected))
        r (run s [:spar/send "Hi"])
        id (:call (request-of r :spar/call))
        a (get-in (run (:state r)
                       (event id :spar/move {:move "ask"})
                       (event id :spar/text {:text "Who "})
                       (event id :spar/text {:text "has it?"}))
                  [:state :spar :session])]
    (is (= {:move :ask :text "Who has it?"} (get-in a [:scratch id])))
    (testing "events of another call change nothing"
      (is (= (get-in r [:state :spar :session])
             (get-in (run (:state r) (event 999 :spar/text {:text "x"})) [:state :spar :session]))))))

(deftest a-message-waits-for-the-reply
  (let [s (:state (started connected))
        r (run s [:spar/send "First"])
        req (request-of r :spar/call)
        r2 (run (:state r) [:spar/send "Second"])]
    (testing "nothing is sent while the reply runs, and the message waits"
      (is (nil? (request-of r2 :spar/call)))
      (is (= "Second" (get-in r2 [:state :spar :session :queued]))))
    (testing "when the reply ends, the waiting message is sent"
      (let [r3 (run (:state r2) (reply-to req :ok {:value {:move "ask" :text "Ok." :suggestion nil}
                                                   :asked {:role :user :texts []} :answered {:role :assistant :text ""} :usage {} :stop-reason :end
                                                   :sent {}}))]
        (is (= "Second" (get-in (request-of r3 :spar/call) [:parts :text])))
        (is (nil? (get-in r3 [:state :spar :session :queued])))))))

(deftest a-call-that-fails
  (let [s (:state (started connected))
        r (run s [:spar/send "Hi"])
        req (request-of r :spar/call)
        a (get-in (run (:state r) (reply-to req :error {:message "The service is busy. Try again in a moment."}))
                  [:state :spar :session])]
    (is (nil? (talk/running a)))
    (is (= "The service is busy. Try again in a moment." (:error (last (:replies a)))))
    (is (= {:kind :error :message "The service is busy. Try again in a moment."} (dissoc (last (:notes a)) :t)))
    (testing "a call that runs when the connection closes ends as failed"
      (let [a2 (get-in (run (:state r) [:disconnected]) [:state :spar :session])]
        (is (nil? (talk/running a2)))
        (is (:error (last (:replies a2))))))))

(deftest a-reply-that-does-not-fit
  (let [s (:state (started connected))
        r (run s [:spar/send "Hi"])
        req (request-of r :spar/call)
        problem "The reply does not have the expected shape: {\"move\""
        a (get-in (run (:state r) (reply-to req :ok {:value nil :problem problem
                                                     :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                                     :usage {:input 10 :output 5} :stop-reason :end
                                                     :sent {}}))
                  [:state :spar :session])]
    (testing "the reply is a fact that keeps its problem and its usage, and the problem is noted"
      (is (nil? (talk/running a)))
      (is (= problem (:problem (last (:replies a)))))
      (is (= 5 (:output (talk/usage a))))
      (is (= {:kind :unusable :call (:call req) :recipe :talk} (dissoc (last (:notes a)) :t))))
    (testing "the next call does not send it again"
      (let [req2 (request-of (run (assoc-in s [:spar :session] a) [:spar/send "Again"]) :spar/call)]
        (is (= [] (get-in req2 [:parts :talk])))))))

(deftest a-suggestion-that-cannot-be-placed
  (let [s (:state (replied (:state (started connected)) "Hi"
                           {:section "The problem" :op "replace" :find "nowhere" :text "x"}))
        a (session-of s)]
    (is (nil? (:at (first (:suggestions a)))))
    (is (= {:kind :unplaced :section "The problem" :find "nowhere" :reason :not-found :count 0}
           (last-note s)))))

(deftest stopping-a-reply
  (let [r (run (:state (started connected)) [:spar/send "Hi"])
        id (:call (request-of r :spar/call))]
    (is (= {:call id} (select-keys (request-of (run (:state r) [:spar/stop]) :spar/stop) [:call])))
    (testing "with no reply running, nothing is sent"
      (is (empty? (requests (run (:state (started connected)) [:spar/stop])))))))

;; ── Answers ────────────────────────────────────────────────────────────

(deftest a-bare-yes-accepts-the-latest-suggestion
  (let [s (:state (replied (:state (started connected)) "Hi" idea))
        s2 (:state (run s [:spar/send "yes"]))
        a (session-of s2)]
    (testing "the edit is made in the document, as a change by the suggestion"
      (is (str/includes? (document s2) "## The idea as first stated\n\n\"Flashcards from my notes.\"\n"))
      (is (= [1] (:by (last (:changes a)))))
      (is (= 1 (count (:changes a)))))
    (testing "the decision is a fact, and a note says so"
      (is (= :accepted (:decision (talk/decision-of a 1))))
      (is (= {:kind :accepted :ids [1]} (last-note s2))))
    (testing "it also goes to the model as the next turn, which hears what became of it"
      (let [req (request-of (run s [:spar/send "yes"]) :spar/call)]
        (is (= "yes" (get-in req [:parts :text])))
        (is (= {:id 1 :status :accepted} (get-in req [:parts :result])))
        (is (= (document s2) (get-in req [:parts :document])) "with the document as the edit made it")))
    (testing "a bare yes with nothing pending is talk"
      (let [s3 (answered s "yes")]
        (is (= "yes" (get-in (request-of (run s3 [:spar/send "yes"]) :spar/call) [:parts :text])))
        (is (nil? (get-in (request-of (run s3 [:spar/send "yes"]) :spar/call) [:parts :result])))))))

(deftest an-edit-is-a-change-by-the-developer
  (let [accepted (answered (:state (replied (:state (started connected)) "Hi" idea)) "yes")
        s (:state (replied accepted "Shorter?"
                           {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}))
        id (document-tab s)
        old (get-in s [:buffers id :state])
        edited (editor/replaced old (str/replace (document s) "Flashcards" "Flashcardz"))
        s2 (:state (run s [:editor-state old edited]))
        a (session-of s2)]
    (is (= :developer (:by (last (:changes a)))))
    (is (= 2 (talk/version a)))
    (testing "the suggestion its edit touched is stale, and cannot be accepted"
      (is (= :stale (:status (talk/suggestion-status a (second (:suggestions a))))))
      (is (= {:kind :not-answered :id 2 :reason :stale :by :developer}
             (last-note (:state (run s2 [:spar/send "yes 2"])))))
      (is (= {:kind :rejected :ids [2]} (last-note (:state (run s2 [:spar/send "no stale"]))))))
    (testing "an editor state with the same text is no change"
      (let [same (.-state (.update ^js edited #js {:selection #js {:anchor 0}}))]
        (is (= 2 (talk/version (get-in (run s2 [:editor-state edited same]) [:state :spar :session]))))))))

(deftest answers-that-cannot-apply
  (let [s (:state (replied (:state (started connected)) "Hi" idea))]
    (is (= {:kind :not-answered :id 9 :reason :unknown} (last-note (:state (run s [:spar/send "yes 9"])))))
    (is (= {:kind :not-answered :id 1 :reason :rejected}
           (last-note (:state (run s [:spar/send "no"] [:spar/send "no 1"])))))
    (is (= {:kind :no-review} (last-note (:state (run s [:spar/send "yes all"])))))))

;; ── Controls ───────────────────────────────────────────────────────────

(deftest pointing-to-files
  (let [s (:state (started connected))
        s2 (:state (run s [:spar/send "read notes/idea.md"]))]
    (is (= ["notes/idea.md"] (talk/files-now (get-in s2 [:spar :session :reads]))))
    (is (= {:kind :reads :path "notes/idea.md"} (last-note s2)))
    (is (= {:kind :no-file :path "notes/idee.md"} (last-note (:state (run s [:spar/send "read notes/idee.md"])))))
    (is (= {:kind :files :paths ["notes/idea.md"]} (last-note (:state (run s2 [:spar/send "files"])))))
    (testing "a call sends the files pointed to"
      (is (= ["notes/idea.md"] (get-in (request-of (run s2 [:spar/send "Hi"]) :spar/call) [:parts :read :files]))))
    (let [s3 (:state (run s2 [:spar/send "forget notes/idea.md"]))]
      (is (= [] (talk/files-now (get-in s3 [:spar :session :reads]))))
      (is (= {:kind :forgets :path "notes/idea.md"} (last-note s3))))))

(deftest listing-the-pending-suggestions
  (let [s (:state (started connected))]
    (is (= {:kind :pending :ids []} (last-note (:state (run s [:spar/send "pending"])))))
    (is (= {:kind :pending :ids [1]} (last-note (:state (run (:state (replied s "Hi" idea)) [:spar/send "pending"])))))))

;; ── Exit ───────────────────────────────────────────────────────────────

(deftest exiting
  (let [s (:state (started connected))]
    (testing "a running reply keeps the session open"
      (is (session-of (:state (run (:state (run s [:spar/send "Hi"])) [:command {:id :spar/exit-exploration}])))))
    (testing "otherwise the session ends"
      (is (nil? (session-of (:state (run s [:command {:id :spar/exit-exploration}]))))))))

;; ── Next step, reviews and the exit check ──────────────────────────────

(defn- ended-ok
  "The `:message` event that ends the call of the request `req` well, with `value`."
  [req value]
  (reply-to req :ok {:value value :asked {:role :user :texts []}
                     :answered {:role :assistant :text "{}" :provider-data {:content [{:type "thinking" :thinking "" :signature "sig"} {:type "text" :text "{}"}]}}
                     :usage {:input 4 :output 10} :stop-reason :end :sent {}}))

(def ^:private accepted-idea
  "A session whose document holds the idea, accepted from the first reply."
  (delay (answered (:state (replied (:state (started connected)) "Hi" idea)) "yes")))

(def ^:private point-a
  "A review point that replaces the idea's first word."
  {:why "Decomplecting" :point "Two goals in one."
   :edit {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}})

(def ^:private point-b
  "A review point that overlaps [[point-a]]."
  {:why "Simplicity" :point "Shorter."
   :edit {:section "The idea as first stated" :op "replace" :find "Flashcards from" :text "From"}})

(deftest suggesting-a-next-step
  (let [r (run @accepted-idea [:command {:id :spar/suggest-next-step}])]
    (testing "the words are a visible turn, sent as talk"
      (is (= asteps/next-step-words (get-in (request-of r :spar/call) [:parts :text])))
      (is (= asteps/next-step-words (:text (last (get-in r [:state :spar :session :talk]))))))
    (testing "while a reply runs, the commands that call the model wait"
      (let [r2 (run (:state r) [:command {:id :spar/review-document}])]
        (is (nil? (request-of r2 :spar/call)))
        (is (= [:toast :info "A reply is still running. Wait for it, or stop it with Esc."] (last (:fx r2))))))))

(deftest a-review-of-the-whole-document
  (let [r (run @accepted-idea [:command {:id :spar/review-changes}])
        req (request-of r :spar/call)]
    (testing "with no review yet, a review of the changes reviews the whole document"
      (is (= :review (:recipe req)))
      (is (= "whole" (get-in req [:parts :scope])))
      (is (nil? (get-in req [:parts :diff]))))
    (let [s (:state (run (:state r)
                         (event (:call req) :spar/point {:point point-a})
                         (event (:call req) :spar/point {:point point-b})
                         (ended-ok req {:points [point-a point-b] :checks [{:check "The problem is stable" :holds false}]})))
          a (session-of s)
          [sa sb] (take-last 2 (:suggestions a))]
      (testing "each point is a suggestion of the review, and the review is a fact"
        (is (= [:review "Decomplecting" "Two goals in one."] ((juxt :source :why :point) sa)))
        (is (= {:call (:call req) :checks [{:check "The problem is stable" :holds false}]}
               (select-keys (talk/latest-review a) [:call :checks])))
        (is (= [(:id sa) (:id sb)] (talk/points-of a (:call req)))))
      (testing "a point that overlaps an earlier point of its review conflicts with it"
        (is (= {:status :conflicting :with (:id sa)} (talk/suggestion-status a sb))))
      (testing "yes all accepts the review's pending points"
        (is (= {:kind :accepted :ids [(:id sa)]} (last-note (:state (run s [:spar/send "yes all"])))))))))

(deftest a-review-of-the-changes
  (let [r (run @accepted-idea [:command {:id :spar/review-document}])
        req (request-of r :spar/call)
        s (:state (run (:state r) (ended-ok req {:points [] :checks []})))]
    (testing "with nothing changed since the last review, nothing is sent"
      (let [r2 (run s [:command {:id :spar/review-changes}])]
        (is (nil? (request-of r2 :spar/call)))
        (is (= {:kind :no-changes} (last-note (:state r2))))))
    (testing "after an edit, the diff since the last review is sent"
      (let [id (document-tab s)
            old (get-in s [:buffers id :state])
            edited (editor/replaced old (str (document s) "\nMore.\n"))
            req2 (request-of (run s [:editor-state old edited] [:command {:id :spar/review-changes}]) :spar/call)]
        (is (= "changes" (get-in req2 [:parts :scope])))
        (is (str/includes? (get-in req2 [:parts :diff]) "+ More."))))))

(deftest exiting-after-a-talk
  (let [s @accepted-idea
        r (run s [:command {:id :spar/exit-exploration}])
        req (request-of r :spar/call)
        check {:why "From the chat" :point "A decision."
               :edit {:section "Decisions" :op "add" :find "" :text "- Cards from marked parts."}}]
    (testing "exit first asks what the talk found, without the provider data of the talk"
      (is (= :exit-check (:recipe req)))
      (let [answers (filter #(= :assistant (:role %)) (get-in req [:parts :talk]))]
        (is (seq answers))
        (is (not-any? #(contains? % :provider-data) answers))))
    (let [s2 (:state (run (:state r) (ended-ok req {:points [check] :text "One thing."})))]
      (testing "a point found asks before the session closes"
        (is (= {:kind :exit-question :pending 1 :new 1} (last-note s2)))
        (is (= :exit-check (:source (last (get-in s2 [:spar :session :suggestions]))))))
      (testing "yes all answers the exit check's points, the latest block of points"
        (is (= {:kind :accepted :ids [2]} (last-note (:state (run s2 [:spar/send "yes all"]))))))
      (testing "discard rejects what is pending and closes"
        (is (nil? (session-of (:state (run s2 [:spar/send "discard"]))))))
      (testing "any other message goes on with the talk"
        (is (= "Wait" (get-in (request-of (run s2 [:spar/send "Wait"]) :spar/call) [:parts :text]))))
      (testing "accepting it, then exit again, finds nothing and closes"
        (let [s3 (:state (run s2 [:spar/send "yes 2"]))
              r4 (run s3 [:command {:id :spar/exit-exploration}])
              req4 (request-of r4 :spar/call)]
          (is (= {:kind :accepted :ids [2]} (last-note s3)))
          (is (= :exit-check (:recipe req4)))
          (is (nil? (session-of (:state (run (:state r4) (ended-ok req4 {:points [] :text "Nothing."})))))))))
    (testing "with nothing found, the session closes at once"
      (is (nil? (session-of (:state (run (:state r) (ended-ok req {:points [] :text "Nothing."})))))))
    (testing "a failed exit check does not keep the session open"
      (is (nil? (session-of (:state (run (:state r) (reply-to req :error {:message "The service is busy."})))))))))

(deftest the-commands-put-the-focus-in-the-pane
  (testing "after a command of the session, what is typed next goes to the pane"
    (is (= [:focus-assistant] (last (:fx (started connected)))))
    (is (= [:focus-assistant] (last (:fx (run @accepted-idea [:command {:id :spar/review-document}])))))
    (is (= [:focus-assistant] (last (:fx (run @accepted-idea [:command {:id :spar/exit-exploration}]))))))
  (testing "a refused command leaves the focus where it is"
    (is (not-any? #{[:focus-assistant]} (:fx (run connected [:command {:id :spar/review-document}]))))))

(deftest a-bare-answer-while-a-reply-runs
  (let [s (:state (replied (:state (started connected)) "Hi" idea))
        r (run s [:spar/send "Go on"] [:spar/send "yes"])]
    (testing "it answers the latest reply that ended, and is not queued for the next one"
      (is (= :accepted (:decision (talk/decision-of (get-in r [:state :spar :session]) 1))))
      (is (nil? (get-in r [:state :spar :session :queued]))))))

(deftest renaming-the-document
  (let [s0 (:state (replied (:state (started connected)) "Hi" idea))
        save (first (filter #(= :save (:op %)) (vals (:pending s0))))
        s (:state (run s0 (reply-to save :ok {:version "v1"})))
        r (run s [:command {:id :rename-file}] [:question-path "docs/idea-talk.md"] [:answer :rename])
        s2 (:state (run (:state r) (reply-to (request-of r :rename) :ok {:version "v1"})))]
    (testing "the session follows its document to the new path"
      (is (= "docs/idea-talk.md" (get-in s2 [:spar :session :path])))
      (is (some? (get-in s2 [:buffers (document-tab s2) :state]))))
    (testing "a suggestion is still accepted into it"
      (let [s3 (:state (run s2 [:spar/send "yes"]))]
        (is (= {:kind :accepted :ids [1]} (last (map #(dissoc % :t) (filter #(= :accepted (:kind %)) (get-in s3 [:spar :session :notes]))))))
        (is (str/includes? (document s3) "Flashcards from my notes."))))))

(deftest the-words-come-from-the-kind
  (let [s (:state (started connected))]
    (testing "starting while a session is open names it, and the command that ends it"
      (is (= [:toast :info "The exploration assistant is open. Run Exit exploration assistant first."]
             (last (:fx (run s [:command {:id :spar/start-exploration}]))))))
    (testing "a command of the session with nothing open names the commands that start one"
      (is (= [:toast :info "Nothing is open. Run Start exploration assistant, Start spec assistant, Start plan assistant or Start coding assistant first."]
             (last (:fx (run connected [:command {:id :spar/review-document}]))))))))

(deftest the-palette-names-the-kinds-commands-as-the-kind-does
  (let [label (fn [id] (:label (first (filter #(= id (:id %)) steps/commands))))]
    (testing "each assistant has its Start and Exit, made from its data"
      (doseq [a (keys assistants/assistants)]
        (is (= (assistants/start-title a) (label (keyword "spar" (str "start-" (name a))))))
        (is (= (assistants/exit-title a) (label (keyword "spar" (str "exit-" (name a))))))))
    (testing "there is no Continue command, since Start continues"
      (is (not-any? #(str/starts-with? (str (:label %)) "Continue") steps/commands)))))

;; ── The spec ───────────────────────────────────────────────────────────

(deftest starting-a-spec
  (let [r (run connected [:command {:id :spar/start-spec}])]
    (testing "the path is asked for, starting from the spec's default"
      (is (= {:kind :spar/new-document :assistant :spec :path "docs/spec.md" :language :markdown} (first (get-in r [:state :questions]))))))
  (let [{s :state} (run connected [:command {:id :spar/start-spec}] [:answer :start])
        req (request-of (run s [:spar/send "A tool for cards."]) :spar/call)]
    (testing "the spec's template is written, and the session is a spec"
      (is (= (documents/markdown :spec) (document s)))
      (is (= :spec (get-in s [:spar :session :kind])))
      (is (= [:privacy :spec-opening :starting-empty] (kinds s))))
    (testing "its calls name the spec"
      (is (= [:spec :talk] [(:assistant req) (:recipe req)])))))

(deftest one-session-at-a-time
  (let [exploring (:state (started connected))
        speccing (:state (run connected [:command {:id :spar/start-spec}] [:answer :start]))]
    (testing "a spec does not start while an exploration is open, and the toast says how to end it"
      (is (= [:toast :info "The exploration assistant is open. Run Exit exploration assistant first."]
             (last (:fx (run exploring [:command {:id :spar/start-spec}]))))))
    (testing "Exit spec does not end an exploration, nor Exit exploration a spec"
      (is (some? (session-of (:state (run exploring [:command {:id :spar/exit-spec}])))))
      (is (some #{[:toast :info "The spec assistant is open. Run Exit spec assistant first."]}
                (:fx (run speccing [:command {:id :spar/exit-exploration}]))))
      (is (nil? (session-of (:state (run speccing [:command {:id :spar/exit-spec}]))))))))

(deftest starting-from-a-spec-in-the-open-tab
  (let [s (with-open-file connected "docs/old.md" (documents/markdown :spec))
        r (run s [:command {:id :spar/start-spec}])]
    (testing "Start spec continues the open spec, as a spec, and Where were we? goes to the spec's talk"
      (is (= :spec (get-in r [:state :spar :session :kind])))
      (is (= [:spec :talk asteps/continue-words]
             ((juxt :assistant :recipe #(get-in % [:parts :text])) (request-of r :spar/call)))))
    (testing "Start exploration does not take a spec for an exploration"
      (is (nil? (get-in (run s [:command {:id :spar/start-exploration}]) [:state :spar :session]))))))

(deftest a-spec-from-an-exploration
  (let [;; an exploration with no talk exits at once, and its document stays in the open tab
        s (:state (run (:state (started connected)) [:command {:id :spar/exit-exploration}]))
        r (run s [:command {:id :spar/start-spec}])
        r2 (run (:state r) [:answer :start])
        req (request-of r2 :spar/call)
        a (get-in r2 [:state :spar :session])]
    (testing "the question remembers the exploration in the open tab"
      (is (= "docs/exploration.md" (:starts-from (first (get-in r [:state :questions]))))))
    (testing "the model reads it, and a note says what was decided"
      (is (= ["docs/exploration.md"] (talk/files-now (:reads a))))
      (is (= {:kind :starting-from :path "docs/exploration.md"} (dissoc (last (:notes a)) :t))))
    (testing "one call proposes the skeleton, with the exploration among the files"
      (is (= [:spec :skeleton] [(:assistant req) (:recipe req)]))
      (is (= ["docs/exploration.md"] (get-in req [:parts :read :files])))
      (is (= ["docs/exploration.md"] (:files (last (:calls a))))))
    (let [point {:why "From the exploration" :point "The purpose."
                 :edit {:section "Purpose" :op "add" :find "" :text "Cards from marks."}}
          s3 (:state (run (:state r2)
                          (event (:call req) :spar/point {:point point})
                          (ended-ok req {:points [point] :text "One section."})))
          a3 (session-of s3)]
      (testing "its points are suggestions of the skeleton, answered with yes all"
        (is (= :skeleton (:source (last (:suggestions a3)))))
        (is (= (:call req) (:id (talk/latest-points a3))))
        (let [s4 (:state (run s3 [:spar/send "yes all"]))]
          (is (str/includes? (document s4) "## Purpose\n\nCards from marks.\n")))))))

(deftest a-spec-from-nothing
  (let [r (run connected [:command {:id :spar/start-spec}] [:answer :start])]
    (testing "without an exploration in the open tab, the spec starts empty, and nothing is sent"
      (is (= {:kind :starting-empty :document :spec} (dissoc (last (get-in r [:state :spar :session :notes])) :t)))
      (is (nil? (request-of r :spar/call))))))

(deftest a-plan-from-a-spec
  (let [s (with-open-file connected "docs/old.md" (documents/markdown :spec))
        r (run s [:command {:id :spar/start-plan}])
        r2 (run (:state r) [:answer :start])
        req (request-of r2 :spar/call)
        a (get-in r2 [:state :spar :session])]
    (testing "Start plan assistant on a spec in the open tab begins a plan from it"
      (is (= {:kind :spar/new-document :assistant :plan :path "docs/plan.md" :language :markdown :starts-from "docs/old.md"}
             (first (get-in r [:state :questions]))))
      (is (= :plan (:kind a)))
      (is (= (documents/markdown :plan) (document (:state r2)))))
    (testing "the model reads the spec, and one call proposes the plan's skeleton"
      (is (= ["docs/old.md"] (talk/files-now (:reads a))))
      (is (= [:plan :skeleton] [(:assistant req) (:recipe req)])))))

