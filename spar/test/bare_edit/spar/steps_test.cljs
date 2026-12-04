(ns bare-edit.spar.steps-test
  "Tests the assistant's steps as values in and values out.
  The model's events and replies are written here, as the server sends them."
  (:require [bare-edit.editor :as editor]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host :as host]
            [bare-edit.spar.assistants :as assistants]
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

;; ── Changes by the developer ───────────────────────────────────────────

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

;; ── Next step and reviews ──────────────────────────────────────────────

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

(deftest the-commands-put-the-focus-in-the-pane
  (testing "after a command of the session, what is typed next goes to the pane"
    (is (= [:focus-assistant] (last (:fx (started connected)))))
    (is (= [:focus-assistant] (last (:fx (run @accepted-idea [:command {:id :spar/review-document}])))))
    (is (= [:focus-assistant] (last (:fx (run @accepted-idea [:command {:id :spar/exit-exploration}]))))))
  (testing "a refused command leaves the focus where it is"
    (is (not-any? #{[:focus-assistant]} (:fx (run connected [:command {:id :spar/review-document}]))))))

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
