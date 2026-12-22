(ns bare-edit.spar.session-test
  "Tests of a session's start and end, its talk with the model, and the answers it takes."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.drive :as d]
            [bare-edit.spar.scenes :as s :refer [asked]]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.steps :as steps]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.test :refer [deftest is testing]]))

(def ^:private exit
  "The event of Exit assistant."
  (s/command :spar/exit))

(def ^:private template
  "The text of a new exploration."
  (documents/markdown :exploration))

(def ^:private thinking
  "The provider's own data of an answer with thinking, which only the model that wrote it reads."
  {:content [{:type "thinking" :thinking "" :signature "sig"} {:type "text" :text "{}"}]})

;; ── A. Starting and ending ─────────────────────────────────────────────

(deftest a-new-document-is-asked-for
  (testing "with no document of the kind open, its path is asked for, from the default, in Markdown"
    (is (= {:kind :spar/new-document :assistant :exploration :path "docs/exploration.md" :language :markdown}
           (asked (d/run s/nothing-open s/start-exploration)))))
  (testing "a document of another kind in the open tab is not continued, and is named, so the dialog can say why"
    (let [c (d/context (d/view {:open {"docs/spec.md" (documents/markdown :spec)} :active ["docs/spec.md" 0]}))]
      (is (= "docs/spec.md" (:passed-over (asked (d/run c s/start-exploration)))))))
  (testing "a document of the kind a new one starts from, in the open tab, is kept as where it starts"
    (let [c (d/context (d/view {:open {"docs/exploration.md" template} :active ["docs/exploration.md" 0]}))]
      (is (= "docs/exploration.md"
             (:starts-from (asked (d/run c (s/command :spar/start-spec {:start :spec})))))))))

(deftest starting-a-new-document
  (let [c (s/started)]
    (testing "Start creates the document from the template, and the session is on it"
      (is (= [[:create-document "docs/exploration.md" :markdown template]] (d/effects-of c :create-document)))
      (is (= {:kind :exploration :path "docs/exploration.md"} (select-keys (d/session c) [:kind :path]))))
    (testing "the privacy note comes first, then what to do, the focus goes to the pane, and nothing is sent"
      (is (= [:privacy :opening] (d/notes c)))
      (is (= [:focus] (last (:fx c))))
      (is (nil? (d/request-of c :spar/call)))))
  (testing "Cancel changes nothing"
    (let [c (d/run s/nothing-open s/start-exploration)
          c2 (d/run c [:spar/answered (asked c) :cancel])]
      (is (= (:spar c) (:spar c2)))
      (is (empty? (:fx c2))))))

(deftest continuing-a-document
  (let [c (d/context (d/view {:open {"docs/old.md" template} :active ["docs/old.md" 0]}))
        c2 (d/run c s/start-exploration)
        call (d/request-of c2 :spar/call)]
    (testing "a document of the kind in the open tab is continued at once, and asks nothing"
      (is (empty? (d/effects-of c2 :ask)))
      (is (= "docs/old.md" (:path (d/session c2))))
      (is (= {:kind :continuing :path "docs/old.md"} (d/last-note c2))))
    (testing "the words that continue go to the model as the first turn"
      (is (= steps/continue-words (get-in call [:parts :text])))
      (is (= steps/continue-words (:turn/text (first (:talk (d/session c2))))))))
  (testing "the privacy note is said once per page, not again for a later session"
    (let [ended (d/run (s/started) exit)
          again (d/run ended s/start-exploration)]
      (is (= [:continuing] (d/notes again))))))

(deftest continuing-a-document-of-any-form
  (doseq [[kind start] [[:exploration s/start-exploration]
                        [:spec (s/command :spar/start-spec {:start :spec})]
                        [:plan (s/command :spar/start-plan {:start :plan})]]]
    (let [text "# Notes\n\n## Ideas\n\nCards from notes.\n"
          c (d/context (d/view {:open {"notes/idea.md" text} :active ["notes/idea.md" 0]}))
          asked-c (d/run c start)
          c2 (d/run asked-c [:spar/answered (asked asked-c) :continue])]
      (testing (str "a Markdown file without the sections of " (name kind) " is continued when asked, as it is")
        (is (= "notes/idea.md" (:passed-over (asked asked-c))))
        (is (= {:kind kind :path "notes/idea.md"} (select-keys (d/session c2) [:kind :path])))
        (is (empty? (d/effects-of c2 :create-document)))
        (is (= {:kind :continuing :path "notes/idea.md"} (d/last-note c2)))
        (is (= steps/continue-words (get-in (d/request-of c2 :spar/call) [:parts :text]))))))
  (testing "a file closed before Continue is answered is not continued, and a toast says so"
    (let [c (d/context (d/view {:open {"notes/idea.md" "# Notes\n"} :active ["notes/idea.md" 0]}))
          asked-c (d/run c s/start-exploration)
          closed (assoc-in asked-c [:view :open] {})
          c2 (d/run closed [:spar/answered (asked asked-c) :continue])]
      (is (nil? (d/session c2)))
      (is (= [[:toast :info "notes/idea.md is no longer open, so it was not continued."]]
             (d/effects-of c2 :toast))))))

(deftest a-spec-starts-from-an-exploration
  (let [c (d/context (d/view {:open {"docs/exploration.md" template} :active ["docs/exploration.md" 0]}))
        asked-c (d/run c (s/command :spar/start-spec {:start :spec}))
        c2 (d/run asked-c [:spar/answered (asked asked-c) :start])
        req (d/request-of c2 :spar/call)]
    (testing "the model reads the exploration, and one call proposes the skeleton"
      (is (= ["docs/exploration.md"] (talk/files-now (:reads (d/session c2)))))
      (is (= {:kind :starting-from :path "docs/exploration.md"} (d/last-note c2)))
      (is (= [:spec :skeleton] [(:assistant req) (:recipe req)])))
    (testing "its points fill the new document, with yes all"
      (let [point {:why "From the exploration" :point "The purpose."
                   :edit {:section "Purpose" :op "add" :find "" :text "Cards from marks."}}
            c3 (d/run c2 (d/event (:call req) :spar/point {:point point})
                      (d/ended req {:points [point] :text "One section."}))
            c4 (d/run c3 [:spar/send "yes all"])]
        (is (= :skeleton (:suggestion/source (last (:suggestions (d/session c3))))))
        (is (d/includes? c4 "docs/spec.md" "## Purpose\n\nCards from marks.\n")))))
  (testing "from nothing, it starts empty, in the spec's own words, and sends nothing"
    (let [c (d/run s/nothing-open (s/command :spar/start-spec {:start :spec}))
          c2 (d/run c [:spar/answered (asked c) :start])]
      (is (= [[:create-document "docs/spec.md" :markdown (documents/markdown :spec)]] (d/effects-of c2 :create-document)))
      (is (= [:privacy :spec-opening :starting-empty] (d/notes c2)))
      (is (nil? (d/request-of c2 :spar/call))))))

(deftest a-plan-starts-from-a-spec-with-its-building-blocks
  (let [spec (documents/markdown :spec)
        c (d/context (d/view {:open {"docs/spec.md" spec} :active ["docs/spec.md" 0]}))
        asked-c (d/run c (s/command :spar/start-plan {:start :plan}))
        c2 (d/run asked-c [:spar/answered (asked asked-c) :start])
        req (d/request-of c2 :spar/call)
        words (documents/first-words :plan)]
    (testing "the model reads the spec, and the talk opens with the plan's first words"
      (is (= ["docs/spec.md"] (talk/files-now (:reads (d/session c2)))))
      (is (= [:plan :talk] [(:assistant req) (:recipe req)]))
      (is (= words (:text (:parts req))))
      (is (= {:turn/role :developer :turn/text words}
             (select-keys (first (:talk (d/session c2))) [:turn/role :turn/text]))))
    (testing "nothing proposes what fills the plan"
      (is (empty? (:suggestions (d/session c2)))))))

(deftest the-coding-assistant-starts-at-once
  (let [c (d/run (d/context (d/view {:open {"src/a.clj" "(def a 1)"} :active ["src/a.clj" 0]}))
                 (s/command :spar/start-coding {:start :coding}))]
    (is (empty? (d/effects-of c :ask)))
    (is (= {:kind :coding :path nil} (select-keys (d/session c) [:kind :path])))
    (is (= :coding-opening (:kind (d/last-note c))))))

(deftest one-session-at-a-time
  (let [c (s/started)]
    (testing "a start while a session is open is a toast that names how to end it"
      (let [c2 (d/run c (s/command :spar/start-spec {:start :spec}))]
        (is (= (:spar c) (:spar c2)))
        (is (= [[:toast :info "The exploration assistant is open. Run Exit assistant first."]]
               (d/effects-of c2 :toast)))))
    (testing "Exit ends whichever assistant is open"
      (doseq [open [(s/started) (s/coding)]]
        (is (nil? (d/session (d/run open exit))))))
    (testing "Exit with nothing open is a toast that names how to start one"
      (is (= [[:toast :info (assistants/nothing-open-text)]]
             (d/effects-of (d/run s/nothing-open exit) :toast))))))

(deftest exiting-with-nothing-open
  (let [c (d/run (s/started) exit)]
    (testing "the session ends, its document is saved, and its experiment questions are withdrawn"
      (is (nil? (d/session c)))
      (is (some #{[:save "docs/exploration.md"]} (:fx c)))
      (is (some #{[:withdraw :spar/experiment]} (:fx c)))
      (is (nil? (d/request-of c :spar/call)))))
  (testing "a reply that runs keeps the session open"
    (is (some? (d/session (d/run (s/started) [:spar/send "Hi"] exit))))))

(deftest a-talk-of-its-own-model-keeps-its-reasoning
  (let [entry-model (fn [c] (assoc-in c [:spar :settings :providers "anthropic" :model] "m0"))
        talk-model (fn [c] (assoc-in c [:spar :settings :providers "anthropic" :by-role] {:talk {:model "m"}}))
        answered-by-m (fn [c] (let [c (d/run c [:spar/send "Hi"])
                                    req (d/request-of c :spar/call)]
                                (d/run c (d/reply-to req :ok {:value {:move "ask" :text "Who?"} :model "m"
                                                              :asked {:role :user :texts []}
                                                              :answered {:role :assistant :text "{}" :provider-data thinking}
                                                              :usage d/reply-usage :stop-reason :end :sent d/reply-sent}))))
        sent-back (fn [c] (let [c (d/run c [:spar/send "Me."])]
                            (filter #(= :assistant (:role %)) (get-in (d/request-of c :spar/call) [:parts :talk]))))]
    (testing "the next talk sends back what the talk's own model wrote"
      (is (some :provider-data (sent-back (answered-by-m (talk-model (entry-model (s/started))))))))
    (testing "a talk of the entry's model leaves out what another model wrote"
      (is (seq (sent-back (answered-by-m (entry-model (s/started))))))
      (is (not-any? :provider-data (sent-back (answered-by-m (entry-model (s/started)))))))))

(deftest exiting-after-a-talk
  (let [c (d/run (d/talked (s/suggested) "yes" {:move "ask" :text "Who?"} thinking) exit)
        req (d/request-of c :spar/call)
        check {:why "From the chat" :point "A decision."
               :edit {:section "Decisions" :op "add" :find "" :text "- Cards from marked parts."}}]
    (testing "exit first asks what the talk found, without the provider's data of the talk"
      (is (= :exit-check (:recipe req)))
      (let [answers (filter #(= :assistant (:role %)) (get-in req [:parts :talk]))]
        (is (seq answers))
        (is (not-any? #(contains? % :provider-data) answers))))
    (let [c2 (d/run c (d/event (:call req) :spar/point {:point check})
                    (d/ended req {:points [check] :text "One thing."}))]
      (testing "a point found asks before the session closes"
        (is (= :exit-question (:kind (d/last-note c2))))
        (is (= :exit-check (:suggestion/source (last (:suggestions (d/session c2)))))))
      (testing "yes all answers the exit check's points, the latest block of points"
        (is (= :accepted (:kind (d/last-note (d/run c2 [:spar/send "yes all"]))))))
      (testing "discard rejects what is pending and closes"
        (is (nil? (d/session (d/run c2 [:spar/send "discard"])))))
      (testing "any other message goes on with the talk"
        (is (= "Wait" (get-in (d/request-of (d/run c2 [:spar/send "Wait"]) :spar/call) [:parts :text])))))
    (testing "with nothing found, the session closes at once"
      (is (nil? (d/session (d/run c (d/ended req {:points [] :text "Nothing."}))))))
    (testing "a failed exit check does not keep the session open"
      (is (nil? (d/session (d/run c (d/reply-to req :error {:message "The service is busy."}))))))))

(deftest exiting-the-coding-assistant
  (testing "it ends at once after a talk, with no check, since there is no document"
    (let [c (d/run (d/talked (s/coding) "How?" {:text "Which keys?"}) exit)]
      (is (nil? (d/session c)))
      (is (nil? (d/request-of c :spar/call))))))

;; ── B. Talk ────────────────────────────────────────────────────────────

(deftest a-message-sends-a-call
  (let [c (d/run (s/started) [:spar/send "I want flashcards."])
        req (d/request-of c :spar/call)
        a (d/session c)]
    (testing "the call names its assistant and role, and sends the talk and the document from the view"
      (is (= [:exploration :talk] [(:assistant req) (:recipe req)]))
      (is (= {:talk [] :result nil :pace nil :text "I want flashcards." :read {:files []} :document template :pending []}
             (:parts req))))
    (testing "the turn and the call are facts, the call runs, and the next call's key moves on"
      (is (= {:turn/role :developer :turn/call (:call req) :turn/text "I want flashcards."}
             (dissoc (last (:talk a)) :t)))
      (is (= (:call req) (:call/id (talk/running a))))
      (is (= (inc (:call req)) (get-in c [:spar :next-call])))))
  (testing "the files pointed to go with the call"
    (let [c (d/run (s/started) [:spar/send "read notes/idea.md"] [:spar/send "Hi"])]
      (is (= ["notes/idea.md"] (get-in (d/request-of c :spar/call) [:parts :read :files]))))))

(deftest a-reply-ends-a-call
  (let [c (s/suggested)
        a (d/session c)
        turn (last (:talk a))]
    (testing "its move, text and suggestion make the assistant's turn, and the call ends"
      (is (= {:turn/role :assistant :turn/call (:turn/call turn) :turn/move :restate
              :turn/text "So you want cards."}
             (dissoc turn :t)))
      (is (= 1 (talk/latest-pending a)))
      (is (nil? (talk/running a))))
    (testing "the suggestion is placed against the document the call sent"
      (is (= :pending (:status (talk/suggestion-status a (first (:suggestions a)))))))
    (testing "the scratch of the call is dropped, and the request as sent is kept"
      (is (empty? (:scratch a)))
      (is (= {:model "m"} (:body (:last-sent a)))))
    (testing "the next call sends the earlier turns and what became of the suggestion"
      (let [req (d/request-of (d/run c [:spar/send "Go on."]) :spar/call)]
        (is (= 2 (count (get-in req [:parts :talk]))))
        (is (= {:id 1 :status :pending} (get-in req [:parts :result])))))))

(deftest stepping-back-from-the-detail
  (let [asks (reduce (fn [c _] (d/talked c "More." {:move "ask" :text "Why?"}))
                     (s/started) (range talk/step-back-after))
        pace #(get-in (d/request-of (d/run % [:spar/send "And?"]) :spar/call) [:parts :pace])]
    (testing "after as many replies as allowed without stepping back, the next call says so"
      (is (= talk/step-back-after (pace asks))))
    (testing "until then, the call holds no pace"
      (is (nil? (pace (s/started))))
      (is (nil? (pace (d/talked (s/started) "Hi" {:move "ask" :text "Why?"})))))
    (testing "a reply that steps back starts the count over"
      (is (nil? (pace (d/talked asks "Where are we?" {:move "reflect" :text "So far ..."})))))))

(deftest what-arrives-while-a-reply-runs
  (let [c (d/run (s/started) [:spar/send "Hi"])
        call (:call (d/request-of c :spar/call))
        c2 (d/run c (d/event call :spar/move {:move "ask"})
                  (d/event call :spar/text {:text "Who "})
                  (d/event call :spar/text {:text "has it?"}))]
    (testing "the move and the text gather in the call's scratch"
      (is (= {:move :ask :text "Who has it?"} (get-in (d/session c2) [:scratch call]))))
    (testing "an event of another call changes nothing"
      (is (= (:spar c) (:spar (d/run c (d/event 999 :spar/text {:text "x"}))))))
    (testing "a suggestion that cannot be placed is kept, with a note that says why"
      (let [c3 (d/talked (s/started) "Hi" {:move "ask" :text "?" :suggestion {:section "The problem" :op "replace"
                                                                            :find "nowhere" :text "x"}})]
        (is (nil? (:suggestion/at (first (:suggestions (d/session c3))))))
        (is (= {:kind :unplaced :section "The problem" :find "nowhere" :reason :not-found :count 0}
               (d/last-note c3)))))))

(deftest a-message-waits-for-the-reply
  (let [c (d/run (s/started) [:spar/send "First"])
        req (d/request-of c :spar/call)
        c2 (d/run c [:spar/send "Second"])]
    (testing "nothing is sent while the reply runs, and the message waits"
      (is (nil? (d/request-of c2 :spar/call)))
      (is (= [{:message/text "Second" :message/line "Second"}] (:queued (d/session c2)))))
    (testing "when the reply ends, it is sent"
      (let [c3 (d/run c2 (d/ended req {:move "ask" :text "Ok."}))]
        (is (= "Second" (get-in (d/request-of c3 :spar/call) [:parts :text])))
        (is (empty? (:queued (d/session c3))))))
    (testing "when it cannot be sent then, it is given back, before what is typed since"
      (let [c3 (d/run (assoc-in c2 [:view :open] {}) [:spar/draft "Third"]
                      (d/ended req {:move "ask" :text "Ok."}))]
        (is (empty? (:queued (d/session c3))))
        (is (= "Second\n\nThird" (get-in c3 [:spar :pane :draft])))))))

(deftest a-message-typed-during-the-exit-check-keeps-the-session
  (let [c (d/run (s/accepted) (s/command :spar/exit))
        end (d/ended (d/request-of c :spar/call) {:points [] :text "Fine."})
        c2 (d/run c [:spar/submit "One more thing"] end)]
    (testing "the message is sent, and a note says why the session stays open"
      (is (some? (d/session c2)))
      (is (= "One more thing" (get-in (d/request-of c2 :spar/call) [:parts :text])))
      (is (some #{:exit-waits} (d/notes c2))))
    (testing "without one, the session closes"
      (is (nil? (d/session (d/run c end)))))))

(deftest a-waiting-advice-is-about-its-point
  (let [busy (d/run (s/reviewed) [:spar/submit "Hi"])
        waiting (d/run busy [:spar/submit "advice 1"])
        end (d/ended (d/request-of busy :spar/call) {:text "Ok."})
        asked #(:turn/scope (last (filter (comp #{:developer} :turn/role) (:talk (d/session %)))))
        about (asked (d/run (s/reviewed) [:spar/submit "advice 1"]))]
    (testing "it starts its thread when it is sent"
      (is (= [{:message/advice 1}] (:queued (d/session waiting))))
      (is (= (count (:threads (d/session busy))) (count (:threads (d/session waiting))))))
    (testing "also when the cursor moved while it waited"
      (is (= about (asked (d/run (assoc-in waiting [:view :active :selection] [0 0]) end)))))))

(deftest two-waiting-advices-are-two-turns
  (let [busy (d/run (s/reviewed) [:spar/submit "Hi"])
        waiting (d/run busy [:spar/submit "advice 1"] [:spar/submit "advice 2"] [:spar/submit "And this"])
        c (d/run waiting (d/ended (d/request-of busy :spar/call) {:text "Ok."}))
        req (d/request-of c :spar/call)]
    (testing "the first goes alone, in a thread on its point, and the others wait"
      (is (= "Help me with point 1: Two things in one." (get-in req [:parts :text])))
      (is (= 1 (:thread/point (threads/current (d/session c)))))
      (is (= [{:message/advice 2} "And this"]
             (map #(or (:message/line %) %) (:queued (d/session c))))))
    (let [c2 (d/run c (d/ended req {:text "Split it."}))
          req2 (d/request-of c2 :spar/call)]
      (testing "then the second, in a thread on its own point"
        (is (= "Help me with point 2: Says little." (get-in req2 [:parts :text])))
        (is (= 2 (:thread/point (threads/current (d/session c2))))))
      (testing "and then the message typed after it"
        (is (= "And this" (get-in (d/request-of (d/run c2 (d/ended req2 {:text "Rename."})) :spar/call)
                                  [:parts :text])))))))

(deftest a-number-given-twice-answers-once
  (let [c (d/run (s/suggested) [:spar/send "yes 1 1"])]
    (is (= {:kind :accepted :ids [1]} (d/last-note c)))
    (is (= 1 (count (re-seq #"Flashcards from my notes" (d/text-of c s/document-path)))))
    (is (= 1 (count (:decisions (d/session c)))))))

(deftest ending-with-a-message-that-waits
  (let [checking (d/run (s/accepted) exit)
        c (d/run checking [:spar/submit "Wait"])
        end (d/ended (d/request-of checking :spar/call) {:points [] :text "Fine."})]
    (testing "a message that cannot be sent then is given back, and the session stays open"
      (let [c2 (d/run (assoc-in c [:view :open] {}) end)]
        (is (some? (d/session c2)))
        (is (= "Wait" (get-in c2 [:spar :pane :draft])))
        (is (some #{:exit-waits} (d/notes c2))))))
  (let [check {:why "From the chat" :point "A decision."
               :edit {:section "Decisions" :op "add" :find "" :text "- Cards."}}
        c (d/run (s/accepted) exit)
        req (d/request-of c :spar/call)
        asking (d/run c (d/event (:call req) :spar/point {:point check}) (d/ended req {:points [check] :text "One."}))
        finding (d/run asking (s/command :spar/find-blind-spots {:label "Find blind spots"}))
        running (:call (d/request-of finding :spar/call))]
    (testing "discard with a message waiting keeps the session open for it"
      (let [c2 (d/run finding [:spar/submit "One more thing"] [:spar/send "discard"])]
        (is (some? (d/session c2)))
        (is (= :exit-waits (:kind (d/last-note c2))))))
    (testing "discard while a call runs stops the call and closes"
      (let [c2 (d/run finding [:spar/send "discard"])]
        (is (nil? (d/session c2)))
        (is (= running (:call (d/request-of c2 :spar/stop))))))
    (testing "discard still closes after an answer at the exit question"
      (is (nil? (d/session (d/run asking [:spar/send "no all"] [:spar/send "discard"])))))
    (testing "and is chat once a message went to the model after the question"
      (let [c2 (d/run asking [:spar/send "Hmm"])
            c3 (d/run c2 (d/ended (d/request-of c2 :spar/call) {:move "ask" :text "Yes?"}) [:spar/send "discard"])]
        (is (= "discard" (get-in (d/request-of c3 :spar/call) [:parts :text])))))))

(deftest a-waiting-message-nobody-typed-is-not-given-back
  (let [busy (d/run (s/reviewed) [:spar/submit "Hi"])
        waiting (d/run busy [:spar/submit "advice 1"])
        c (d/run (assoc-in waiting [:view :connected?] false)
                 (d/ended (d/request-of busy :spar/call) {:text "Ok."}))]
    (is (= 1 (count (:queued (d/session waiting)))))
    (is (empty? (:queued (d/session c))))
    (is (= :not-connected (:kind (d/last-note c))))
    (is (= "" (get-in c [:spar :pane :draft])))))

(deftest no-call-without-what-it-needs
  (let [c (s/started)]
    (testing "a typed message that cannot be sent is given back, and one that can is not"
      (is (= "Hi" (get-in (d/run (assoc-in c [:view :connected?] false) [:spar/submit "Hi"]) [:spar :pane :draft])))
      (is (= "Hi" (get-in (d/run (assoc-in c [:view :open] {}) [:spar/submit "Hi"]) [:spar :pane :draft])))
      (is (= "" (get-in (d/run c [:spar/submit "Hi"]) [:spar :pane :draft]))))
    (testing "with the document closed, a note says so"
      (is (= {:kind :closed :path "docs/exploration.md" :for :talk}
             (d/last-note (d/run (assoc-in c [:view :open] {}) [:spar/send "Hi"])))))
    (testing "without the connection, or before the settings arrive, a note says so"
      (is (= :not-connected (:kind (d/last-note (d/run (assoc-in c [:view :connected?] false) [:spar/send "Hi"])))))
      (is (= :not-connected (:kind (d/last-note (d/run (update c :spar dissoc :settings) [:spar/send "Hi"]))))))
    (testing "and nothing is sent"
      (is (nil? (d/request-of (d/run (assoc-in c [:view :open] {}) [:spar/send "Hi"]) :spar/call))))))

(deftest a-call-that-fails
  (let [c (d/run (s/started) [:spar/send "Hi"])
        req (d/request-of c :spar/call)]
    (testing "an error ends the call as a fact, with a note"
      (let [a (d/session (d/run c (d/reply-to req :error {:message "The service is busy."})))]
        (is (nil? (talk/running a)))
        (is (= "The service is busy." (:reply/error (last (:replies a)))))
        (is (= {:kind :error :message "The service is busy."} (dissoc (last (:notes a)) :t)))))
    (testing "a conflict also asks the server for the settings again"
      (is (= [:send :config {} nil]
             (last (:fx (d/run c (d/reply-to req :conflict {:message "That entry is gone."})))))))
    (testing "a reply that does not fit keeps its problem and usage, and is not sent again"
      (let [c2 (d/run c (d/reply-to req :ok {:value nil :problem "Not the shape." :asked {:role :user :texts []}
                                             :answered {:role :assistant :text ""} :usage {:input 10 :output 5}
                                             :stop-reason :end :sent {}}))
            a (d/session c2)]
        (is (= "Not the shape." (:reply/problem (last (:replies a)))))
        (is (= 5 (:output (talk/usage a))))
        (is (= {:kind :unusable :call (:call req) :recipe :talk} (d/last-note c2)))
        (is (= [] (get-in (d/request-of (d/run c2 [:spar/send "Again"]) :spar/call) [:parts :talk])))))
    (testing "a disconnect ends the running call as failed"
      (let [a (d/session (d/run c [:spar/disconnected]))]
        (is (nil? (talk/running a)))
        (is (:reply/error (last (:replies a))))))))

(deftest stopping-a-reply
  (let [c (d/run (s/started) [:spar/send "Hi"])
        call (:call (d/request-of c :spar/call))]
    (is (= {:op :spar/stop :call call} (d/request-of (d/run c [:spar/stop]) :spar/stop)))
    (testing "with no reply running, nothing is sent"
      (is (empty? (d/requests (d/run (s/started) [:spar/stop])))))))

(deftest settings-that-arrive-are-kept
  (is (= {:provider "x"} (get-in (d/run (d/context {} (d/view {})) [:spar/settings {:provider "x"}]) [:spar :settings]))))

;; ── B. Talk in a coding session ───────────────────────────────────────

(deftest a-question-is-about-the-form-at-the-cursor
  (let [c (d/run (s/coding) [:spar/send "How should this merge nested maps?"])
        req (d/request-of c :spar/call)
        a (d/session c)]
    (testing "a thread starts about the function, at Direction, and a note says so"
      (is (= "merge-settings" (get-in a [:threads 0 :thread/scope :name])))
      (is (some #(= {:kind :new-thread :name "merge-settings" :path s/settings-path} (dissoc % :t)) (:notes a))))
    (testing "the call sends the form with its lines, the level, and the file as the view holds it"
      (is (= [:coding :talk] [(:assistant req) (:recipe req)]))
      (is (= {:path s/settings-path :lines [3 5] :name "merge-settings"
              :text "(defn merge-settings\n  [defaults user]\n  (merge defaults user))"}
             (get-in req [:parts :focus])))
      (is (= "Direction" (get-in req [:parts :level])))
      (is (= {:source s/settings-path :files []} (get-in req [:parts :read])))
      (is (= s/code (get-in req [:parts :buffers s/settings-path]))))))

(deftest threads-and-levels
  (let [c (d/run (d/talked (s/coding) "How?" {:text "Which keys?"}) [:spar/send "more"] [:spar/send "more"])]
    (testing "more climbs one level, and the next call goes at it"
      (is (= {:kind :level :level :shape} (d/last-note c)))
      (is (= "Shape" (get-in (d/request-of (d/run c [:spar/send "And then?"]) :spar/call) [:parts :level]))))
    (testing "less goes back down, and past Direction a note says it is there"
      (is (= {:kind :level-end :level :direction}
             (d/last-note (d/run c [:spar/send "less"] [:spar/send "less"] [:spar/send "less"])))))
    (testing "a question about the same function goes on in its thread, at its level"
      (let [a (d/session (d/run (d/at c "[defaults user]") [:spar/send "Here?"]))]
        (is (= 1 (count (:threads a))))
        (is (= :shape (threads/level a 1)))))
    (testing "a question about another function starts a new thread, at Direction"
      (let [c2 (d/run (d/at c "(slurp path)") [:spar/send "And this one?"])]
        (is (= "load-settings" (:name (:thread/scope (threads/current (d/session c2))))))
        (is (= "Direction" (get-in (d/request-of c2 :spar/call) [:parts :level])))))
    (testing "new starts a new thread in the same place"
      (let [a (d/session (d/run c [:spar/send "new"]))]
        (is (= 2 (count (:threads a))))
        (is (= :direction (threads/level a 2))))))
  (testing "in a document's session, more is talk"
    (is (= "more" (get-in (d/request-of (d/run (s/started) [:spar/send "more"]) :spar/call) [:parts :text])))))

(deftest each-question-is-about-the-code-as-it-is-now
  (let [c (-> (d/talked (s/coding) "How?" {:text "Which keys?"})
              (d/edited s/settings-path "(merge defaults user)" "(merge-with merge defaults user)")
              (d/at "(merge-with")
              (d/run [:spar/send "And now?"]))
        a (d/session c)]
    (testing "the thread goes on, since it is still about merge-settings"
      (is (= 1 (count (:threads a)))))
    (testing "the call sends the function as it is now, and the turn keeps that scope"
      (is (= (get-in (d/request-of c :spar/call) [:parts :focus :text]) (get-in (last (:talk a)) [:turn/scope :text])))
      (is (re-find #"merge-with" (get-in (last (:talk a)) [:turn/scope :text]))))))

(deftest an-answer-at-code-is-a-suggestion-in-the-file
  (let [c (s/written)
        sugg (last (:suggestions (d/session c)))]
    (testing "the call goes at Code, and keeps a copy of the file, which a call below Code does not"
      (is (= :code (:call/level (last (:calls (d/session c))))))
      (is (some? (:call/code (last (:calls (d/session c))))))
      (is (nil? (:call/code (last (:calls (d/session (d/run (s/coding) [:spar/send "How?"]))))))))
    (testing "the edit is a suggestion in the file, placed within the form asked about, and nothing is written"
      (is (= {:suggestion/path s/settings-path :suggestion/op :replace}
             (select-keys sugg [:suggestion/path :suggestion/op])))
      (is (= "(merge defaults user)" (apply subs s/code (:suggestion/at sugg))))
      (is (= s/code (d/text-of c s/settings-path))))
    (testing "yes applies it, as a change of that file, and the next call says so"
      (let [c2 (d/run c [:spar/send "yes"])]
        (is (d/includes? c2 s/settings-path "(merge-with merge defaults user)"))
        (is (= s/settings-path (:change/path (last (:changes (d/session c2))))))
        (is (= {:id 1 :status :accepted} (get-in (d/request-of c2 :spar/call) [:parts :result]))))))
  (testing "an edit whose code is not in the form asked about is not placed"
    (let [c (d/talked (s/at-code) "Again." {:text "No." :suggestion {:op "replace" :find "(slurp path)" :text "x"}})]
      (is (= :unplaced (:kind (d/last-note c))))))
  (testing "an edit a reply below Code holds anyway is refused, so its code is never shown"
    (let [c (d/run (s/coding) [:spar/send "How?"])
          c2 (d/run c (d/event (:call (d/request-of c :spar/call)) :spar/suggestion {:suggestion s/merge-one-level-down}))]
      (is (empty? (:suggestions (d/session c2))))
      (is (= {:kind :edit-below-code :level :direction} (d/last-note c2)))))
  (testing "a reply below Code that ends with an edit keeps its text, and refuses the edit"
    (let [c (d/talked (s/coding) "How?" {:text "Merge one level down." :suggestion s/merge-one-level-down})
          a (d/session c)]
      (is (empty? (:suggestions a)))
      (is (= "Merge one level down." (:turn/text (last (:talk a)))))
      (is (= [:edit-below-code] (filterv #{:edit-below-code} (d/notes c)))))))

;; ── C. Answers ─────────────────────────────────────────────────────────

(deftest yes-accepts
  (let [c (s/suggested)
        c2 (d/run c [:spar/send "yes"])
        a (d/session c2)]
    (testing "the edit is made in the document, by an effect, and the view and the session see it"
      (let [[[_ path edits]] (d/effects-of c2 :edit)]
        (is (= "docs/exploration.md" path))
        (is (seq edits)))
      (is (d/includes? c2 "docs/exploration.md" "## The idea as first stated\n\n\"Flashcards from my notes.\"\n"))
      (is (= (d/text-of c2 "docs/exploration.md") (get-in a [:seen :document]))))
    (testing "the change and the decision are facts, and a note says so"
      (is (= [1] (:change/by (last (:changes a)))))
      (is (= :accepted (:decision/answer (talk/decision-of a 1))))
      (is (= {:kind :accepted :ids [1]} (d/last-note c2))))
    (testing "a bare yes goes to the model too, with the document as the edit made it"
      (let [req (d/request-of c2 :spar/call)]
        (is (= "yes" (get-in req [:parts :text])))
        (is (= {:id 1 :status :accepted} (get-in req [:parts :result])))
        (is (= (d/text-of c2 "docs/exploration.md") (get-in req [:parts :document])))))
    (testing "a bare yes while a reply runs answers the latest reply that ended, and does not wait"
      (let [c3 (d/run c [:spar/send "Go on"] [:spar/send "yes"])]
        (is (= :accepted (:decision/answer (talk/decision-of (d/session c3) 1))))
        (is (empty? (:queued (d/session c3))))))))

(deftest several-in-one-file-are-one-edit
  (let [two {:move "ask" :text "And?" :suggestion {:section "Assumptions" :op "add" :find "" :text "- Notes exist."}}
        c (d/run (d/talked (s/suggested) "Go on" two) [:spar/send "yes 1 2"])]
    (is (= 1 (count (d/effects-of c :edit))))
    (is (= {:kind :accepted :ids [1 2]} (d/last-note c)))
    (is (d/includes? c "docs/exploration.md" "- Notes exist."))))

(deftest no-rejects
  (let [c (d/run (s/suggested) [:spar/send "no 1"])]
    (is (= :rejected (:decision/answer (talk/decision-of (d/session c) 1))))
    (is (= {:kind :rejected :ids [1]} (d/last-note c)))
    (is (empty? (d/effects-of c :edit)))))

(deftest answers-that-cannot-apply
  (let [c (s/suggested)]
    (is (= {:kind :not-answered :id 9 :reason :unknown} (d/last-note (d/run c [:spar/send "yes 9"]))))
    (is (= {:kind :not-answered :id 1 :reason :rejected} (d/last-note (d/run c [:spar/send "no 1"] [:spar/send "yes 1"]))))
    (is (= {:kind :no-review} (d/last-note (d/run c [:spar/send "yes all"]))))))

;; ── C. Experiments and results ─────────────────────────────────────────

(def ^:private experiment
  "A reply that proposes an experiment on merge-settings."
  {:text "Try it." :suggestion {:code "(merge-settings {:ruler 100} {})" :why "Shows it."}})

(defn- proposed
  "A coding session on `path` whose reply proposes [[experiment]], and its suggestion's id.
  The file is [[bare-edit.spar.scenes/settings-path]] when not given."
  ([] (proposed s/settings-path))
  ([path]
   (let [c (d/talked (s/coding path) "Show me." experiment)]
     [c (:suggestion/id (last (:suggestions (d/session c))))])))

(def ^:private scratch
  "The server's reply with the scratch namespace of `src/app/settings`."
  {:ns "bareedit.scratch.app.settings" :form "(ns bareedit.scratch.app.settings)"})

(defn- running
  "A coding session on `path` whose experiment is running, in the REPL of its file, and its id."
  [path]
  (let [[c id] (proposed path)
        c2 (d/run c [:spar/send (str "yes " id)] [:spar/answered {:kind :spar/experiment :experiment id} :run])]
    [(d/run c2 (d/reply-to (d/request-of c2 :spar/scratch-ns) :ok scratch)) id]))

(defn- ran
  "A coding session on `path` whose experiment ran well, in the REPL of its file."
  [path]
  (let [[c id] (running path)]
    (d/run c [:spar/evaluated {:path path :repl (get-in c [:view :open path :repl]) :form (:code (:suggestion experiment))
                               :status :ok :value "{:ruler 100}" :experiment id}])))

(deftest an-experiment-runs-only-after-run
  (let [[c id] (proposed)
        c2 (d/run c [:spar/send (str "yes " id)])
        question (second (first (d/effects-of c2 :ask)))]
    (testing "it is a suggestion to run, about its file"
      (is (= {:suggestion/op :run :suggestion/path s/settings-path
              :suggestion/text "(merge-settings {:ruler 100} {})"}
             (select-keys (last (:suggestions (d/session c)))
                          [:suggestion/op :suggestion/path :suggestion/text]))))
    (testing "yes asks, and nothing runs yet"
      (is (= {:kind :spar/experiment :experiment id} question))
      (is (nil? (d/request-of c2 :spar/scratch-ns))))
    (testing "a bare yes asks too, and does not go to the model"
      (let [c3 (d/run c [:spar/send "yes"])]
        (is (= [question] (map second (d/effects-of c3 :ask))))
        (is (nil? (d/request-of c3 :spar/call)))))
    (testing "Cancel leaves it pending"
      (let [c3 (d/run c2 [:spar/answered question :cancel])]
        (is (empty? (:fx c3)))
        (is (= :pending (:status (talk/suggestion-status (d/session c3) (talk/suggestion (d/session c3) id)))))))
    (testing "with its file closed, yes says so and asks nothing"
      (let [c3 (d/run (assoc-in c [:view :open] {}) [:spar/send (str "yes " id)])]
        (is (empty? (d/effects-of c3 :ask)))
        (is (= {:kind :closed :path s/settings-path :for :run} (d/last-note c3)))))))

(deftest an-experiment-that-runs
  (let [[c id] (proposed)
        c2 (d/run c [:spar/send (str "yes " id)])
        c3 (d/run c2 [:spar/answered {:kind :spar/experiment :experiment id} :run])
        req (d/request-of c3 :spar/scratch-ns)]
    (testing "Run asks for its file's scratch namespace, keeping the REPL it runs in"
      (is (= {:op :spar/scratch-ns :path s/settings-path :text s/code :experiment id :repl :clj} req)))
    (testing "with the tab closed before the reply, the run keeps its REPL, so exit can remove it"
      (let [closed (d/run (assoc-in c3 [:view :open] {}) (d/reply-to req :ok scratch))]
        (is (= :clj (:run/repl (last (:runs (d/session closed))))))))
    (let [c4 (d/run c3 (d/reply-to req :ok scratch))
          [[_ run-args]] (d/effects-of c4 :run)]
      (testing "the reply makes the namespace with a plain request, then runs the experiment in it as a run, with limits and a timeout"
        (is (= "(ns bareedit.scratch.app.settings)" (:code (d/request-of c4 :eval))))
        (is (= {:path s/settings-path :ns "bareedit.scratch.app.settings" :code "(merge-settings {:ruler 100} {})"
                :limits {:length 50 :level 6} :timeout 30000 :experiment id}
               (dissoc run-args :text-hash)))
        (is (= {:run/suggestion id :run/ns "bareedit.scratch.app.settings" :run/repl :clj}
               (select-keys (last (:runs (d/session c4))) [:run/suggestion :run/ns :run/repl]))))))
  (let [c (ran s/settings-path)]
    (testing "its result is an evaluation of the thread, sent with the next call"
      (is (= {:evaluation/source :experiment :evaluation/status :ok :evaluation/value "{:ruler 100}"}
             (select-keys (last (:evaluations (d/session c))) [:evaluation/source :evaluation/status :evaluation/value])))
      (is (= :experiment-ran (:kind (d/last-note c))))
      (is (= "{:ruler 100}" (:value (first (get-in (d/request-of (d/run c [:spar/send "So?"]) :spar/call)
                                                   [:parts :evaluations]))))))
    (testing "its result removes its scratch namespace from the Clojure REPL, so exit has none left to remove"
      (is (= "(remove-ns 'bareedit.scratch.app.settings)" (:code (d/request-of c :eval))))
      (is (nil? (d/request-of (d/run c exit) :eval)))))
  (testing "exit removes the scratch namespace of a run still going"
    (is (= "(remove-ns 'bareedit.scratch.app.settings)"
           (:code (d/request-of (d/run (first (running s/settings-path)) exit) :eval)))))
  (testing "the ClojureScript REPL keeps it, as it cannot remove one"
    (let [c (ran "src/app/settings.cljs")]
      (is (= :cljs (:run/repl (last (:runs (d/session c))))))
      (is (empty? (d/requests c)))
      (is (empty? (d/requests (d/run c exit)))))))

(deftest experiments-that-are-refused
  (testing "below Code, one that defines something, with a note"
    (let [c (d/talked (s/coding) "Show me." {:text "Try it." :suggestion {:code "(defn merge2 [a b] (merge a b))" :why "w"}})]
      (is (empty? (:suggestions (d/session c))))
      (is (= {:kind :experiment-defines :name "merge2" :level :direction} (d/last-note c)))
      (is (= [:experiment-defines] (filterv #{:experiment-defines} (d/notes c)))
          "refused once, as it arrives, not again when the reply ends")))
  (testing "one that names a secret, since its result would go to the model"
    (let [c (d/talked (s/at-code) "Show me." {:text "Try it." :suggestion {:code "(count (slurp \".ENV\"))" :why "w"}})]
      (is (empty? (:suggestions (d/session c))))
      (is (= {:kind :experiment-never-send :name ".ENV" :pattern ".env"} (d/last-note c))))))

(deftest sending-a-result
  (let [failed {:path s/settings-path :repl :clj :form "(defn merge-settings …)" :status :error :text-hash (hash s/code)
                :err "ClassCastException" :message "The evaluation threw ClassCastException."}
        c (d/run (s/coding) [:spar/evaluated failed])]
    (testing "a failed evaluation gets an offer to send it, and no call"
      (is (= {:kind :offer-send} (d/last-note c)))
      (is (nil? (d/request-of c :spar/call))))
    (let [c2 (d/run (assoc-in c [:view :last-evaluation] failed) [:spar/send "send"])
          e (first (:evaluations (d/session c2)))]
      (testing "send makes the latest evaluation one of the thread, and says what went"
        (is (= {:evaluation/thread 1 :evaluation/source :sent :evaluation/repl :clj
                :evaluation/path s/settings-path :evaluation/status :error}
               (select-keys e [:evaluation/thread :evaluation/source :evaluation/repl :evaluation/path
                               :evaluation/status])))
        (is (= :sent-result (:kind (d/last-note c2)))))
      (let [sent-with (fn [c] (first (get-in (d/request-of (d/run c [:spar/send "Why?"]) :spar/call) [:parts :evaluations])))]
        (testing "the thread's next call sends it, as older once its file changed, and as unknown with the file closed"
          (is (= {:repl :clj :status :error :older false} (select-keys (sent-with c2) [:repl :status :older])))
          (is (true? (:older (sent-with (d/edited c2 s/settings-path "(merge defaults user)" "(into defaults user)")))))
          (is (= :unknown (:older (sent-with (assoc-in c2 [:view :open] {}))))))
        (testing "a new thread does not send it"
          (is (nil? (sent-with (d/at c2 "(slurp path)"))))))))
  (testing "with nothing evaluated, send says so"
    (is (= {:kind :nothing-to-send} (d/last-note (d/run (s/coding) [:spar/send "send"]))))))

(deftest the-line-of-a-position
  (let [text "ab\ncd\n\nef"]
    (testing "a position counts the line breaks before it, from line 1"
      (is (= 1 (session/line-of text 0)))
      (is (= 1 (session/line-of text 2)))
      (is (= 2 (session/line-of text 3)))
      (is (= 4 (session/line-of text 7))))
    (testing "a position past the end is on the last line"
      (is (= 4 (session/line-of text 99))))
    (testing "an empty text has one line"
      (is (= 1 (session/line-of "" 0))))))
