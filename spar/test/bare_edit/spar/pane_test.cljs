(ns bare-edit.spar.pane-test
  "Tests BareSpar's pane as a value, with no browser.
  It checks the transcript rows, the views and their events, and the pane's own steps."
  (:require [bare-edit.editor :as editor]
            [bare-edit.page :as page]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host :as host]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.steps]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]))

(defn- session-of
  "BareSpar's session in the page state `s`, or `nil` when none is open."
  [s]
  (get-in s [:spar :session]))

(defn- document-tab
  "The id of the tab that holds the document of the session in the state `s`, or `nil`."
  [s]
  (host/tab-of s (:path (session-of s))))

(defn- run
  "The result of running `events` in order, starting from the state `s`."
  [s & events]
  (reduce (fn [r e] (steps/advance (assoc r :fx []) e)) (steps/result s) events))

(defn- request-of
  "The request for the operation `op` that the result `r` sends, or `nil`."
  [r op]
  (last (filter #(= op (:op %)) (keep #(when (= :send (first %)) (second %)) (:fx r)))))

(defn- message
  "The `:message` event that carries `msg`, as the server sends it."
  [msg]
  [:message (p/encode msg)])

(defn- elements
  "Every element in the hiccup `h` whose tag is `tag`, as `[tag props & children]` vectors."
  [h tag]
  (filter #(and (vector? %) (= tag (first %)))
          (tree-seq #(or (vector? %) (seq? %)) #(if (vector? %) (rest %) (seq %)) h)))

(defn- with-class
  "The elements of `tag` in the hiccup `h` whose class is `cls`."
  [h tag cls]
  (filter #(= cls (:class (second %))) (elements h tag)))

(defn- text
  "All the text inside the hiccup `h`, joined."
  [h]
  (apply str (filter string? (tree-seq #(or (vector? %) (seq? %)) seq h))))

(def ^:private started
  "A connected state with an exploration just started."
  (:state (run (assoc steps/initial-state :spar {:settings fixtures/settings} :paths ["notes/idea.md"])
               [:connected] [:command {:id :spar/start-exploration}] [:answer :start])))

(def ^:private suggestion
  "A suggestion that adds the idea to its section, as the model writes it."
  {:section "The idea as first stated" :op "add" :find "" :text "\"Cards.\"" :principle "Simplicity"})

(defn- streaming
  "The result of sending `text` from the state `s`, with a move and some text arrived."
  [s text]
  (let [r (run s [:spar/send text])
        id (:call (request-of r :spar/call))]
    (assoc (run (:state r)
                (message (p/event :spar/move {:call id :move "restate"}))
                (message (p/event :spar/text {:call id :text "So you want cards."})))
           :call id :req (request-of r :spar/call))))

(defn- replied
  "The state after a whole turn from the state `s`, whose reply makes a suggestion."
  [s]
  (let [{:keys [state call req]} (streaming s "Hi")]
    (:state (run state
                 (message (p/event :spar/suggestion {:call call :suggestion suggestion}))
                 (message (p/reply (:id req) :ok {:value {:move "restate" :text "So you want cards."
                                                          :suggestion suggestion}
                                                  :asked {:role :user :texts []} :answered {:role :assistant :text ""} :usage {}
                                                  :stop-reason :end :sent {}}))))))

(defn- answered
  "The state after a bare `yes` from the state `s`, which also goes to the model, and its reply."
  [s]
  (let [r (run s [:spar/send "yes"])
        req (request-of r :spar/call)]
    (:state (run (:state r) (message (p/reply (:id req) :ok {:value {:move "ask" :text "Who?" :suggestion nil}
                                                             :asked {:role :user :texts []} :answered {:role :assistant :text ""} :usage {}
                                                             :stop-reason :end :sent {}}))))))

;; ── The transcript ─────────────────────────────────────────────────────

(deftest the-rows-of-the-transcript
  (testing "a new session shows its two notes"
    (is (= [:note :note] (map :row (pane/transcript (session-of started))))))
  (testing "the reply that arrives shows after the message, from what arrived"
    (let [rows (pane/transcript (get-in (streaming started "Hi") [:state :spar :session]))]
      (is (= [:note :note :said :reply] (map :row rows)))
      (is (= {:row :reply :move :restate :text "So you want cards." :streaming? true :follows? false}
             (select-keys (last rows) [:row :move :text :streaming? :follows?])))))
  (testing "a reply that ended holds its suggestion, and is no longer streaming"
    (let [rows (pane/transcript (session-of (replied started)))]
      (is (= [:note :note :said :reply] (map :row rows)))
      (is (= [1] (:suggestions (last rows))))
      (is (nil? (:streaming? (last rows))))))
  (testing "a note made while the reply arrived comes after the reply, not before it"
    (let [{:keys [state call req]} (streaming started "Hi")
          unplaceable {:section "The problem" :op "replace" :find "nowhere" :text "x"}
          rows (pane/transcript
                (session-of (:state (run state
                                         (message (p/event :spar/suggestion {:call call :suggestion unplaceable}))
                                         (message (p/reply (:id req) :ok {:value {:move "ask" :text "Why?" :suggestion unplaceable}
                                                                          :asked {:role :user :texts []} :answered {:role :assistant :text ""} :usage {}
                                                                          :stop-reason :end :sent {}}))))))]
      (is (= [:note :note :said :reply :note] (map :row rows)))
      (is (= :unplaced (get-in (last rows) [:note :kind])))))
  (testing "a bare yes is noted after the reply, then goes on as the next turn"
    (let [rows (pane/transcript (session-of (:state (run (replied started) [:spar/send "yes"]))))]
      (is (= [:said :reply :note :said :reply] (take-last 5 (map :row rows))))
      (is (= {:kind :accepted :ids [1]} (dissoc (:note (nth rows (- (count rows) 3))) :t)))
      (is (:streaming? (last rows))))))

(deftest the-cut-line
  (let [a {:talk [{:t 1 :role :developer :call 1 :text "a"} {:t 4 :role :developer :call 2 :text "b"}]
           :calls [{:t 2 :id 1 :recipe :talk :from 1} {:t 5 :id 2 :recipe :talk :from 2}]
           :replies [{:t 3 :call 1} {:t 6 :call 2}]
           :notes [] :suggestions [] :changes [] :decisions [] :reviews [] :reads []}]
    (testing "the line sits just before the first message still sent"
      (is (= [:said :cut :said] (map :row (pane/transcript a)))))
    (testing "while the first call is still sent, there is no line"
      (is (not-any? #(= :cut (:row %)) (pane/transcript (assoc-in a [:calls 1 :from] 1)))))))

;; ── The views ──────────────────────────────────────────────────────────

(deftest the-pane-and-its-bar
  (let [s (replied started)
        h (page/page s (fn [_]))]
    (testing "the split under the editor is open, with the pane in it and the bar below"
      (let [split (first (elements h :x-split-pane))]
        (is (some #(= "vertical" (:orientation (second %))) (elements h :x-split-pane)))
        (is split))
      (is (seq (with-class h :div "spar")))
      (is (str/includes? (text (with-class h :div "spar-bar")) "1 pending")))
    (testing "a suggestion line shows its id, its operation and section, and the new text"
      (let [line (first (with-class h :div "suggestion pending"))]
        (is (str/includes? (text line) "#1"))
        (is (str/includes? (text line) "Add to The idea as first stated"))
        (is (str/includes? (text line) "(yes/no)"))
        (is (str/includes? (text line) "\"Cards.\""))
        (is (= [:spar/goto 1] (:on-click (second (first (with-class line :span "id"))))))))
    (testing "the move shows as a label in capitals, then the model, the options and where the call went"
      (is (= "RESTATE" (first (filter string? (first (with-class h :div "move"))))))
      (is (= "m · 1h · high · api.anthropic.com" (text (with-class h :span "via")))))
    (testing "the bar's controls are the events they send"
      (is (= [:spar/do {:control :pending}] (:on-click (second (first (with-class h :span "pending"))))))
      (is (= [:spar/minimize] (:on-click (second (first (elements (with-class h :div "spar-bar") :x-button)))))))))

(deftest a-minimized-pane
  (let [h (page/page (:state (run started [:spar/minimize])) (fn [_]))]
    (testing "the pane takes no room and its split cannot be dragged, but the bar stays"
      (let [split (second (first (filter #(= "vertical" (:orientation (second %))) (elements h :x-split-pane))))]
        (is (= "100" (:position split)))
        (is (:disabled split)))
      (is (empty? (with-class h :div "spar")))
      (is (seq (with-class h :div "spar-bar"))))))

(deftest without-a-session
  (let [h (page/page steps/initial-state (fn [_]))]
    (is (empty? (with-class h :div "spar-bar")))
    (is (= "100" (:position (second (first (filter #(= "vertical" (:orientation (second %))) (elements h :x-split-pane))))))))
  (testing "a read-only project lists no exploration commands"
    (let [labels #(set (map :label (page/palette-items (assoc % :palette {:kind :commands :query ""}))))]
      (is (contains? (labels steps/initial-state) "Start exploration assistant"))
      (is (not (contains? (labels (assoc steps/initial-state :read-only? true)) "Start exploration assistant"))))))

(deftest the-input-box
  (let [h (page/page (:state (run started [:spar/draft "one\ntwo"])) (fn [_]))
        box (second (first (elements h :x-text-area)))]
    (testing "it grows with its lines"
      (is (= 2 (:rows box))))
    (testing "what is typed is the draft"
      (is (= {:event [:spar/draft] :value? true} (:on-x-text-area-input box))))
    (testing "its keys are the pane's bindings"
      (is (= {:keys (pane/input-keys (session-of started))} (:on-keydown box))))))

(deftest the-input-keys
  (testing "Enter sends the box's text, Shift-Enter is left to the box, and up in an empty box recalls"
    (is (= [{:key "Enter" :shift? false :event [:spar/submit] :value? true}
            {:key "ArrowUp" :empty? true :event [:spar/recall]}]
           (pane/input-keys (session-of started)))))
  (testing "Escape stops a reply, and is bound only while one runs"
    (let [running (session-of (:state (run started [:spar/send "Hi"])))]
      (is (some #{{:key "Escape" :event [:spar/stop]}} (pane/input-keys running))))))

;; ── The pane's steps ───────────────────────────────────────────────────

(deftest the-pane-steps
  (testing "submitting empties the box and handles its text"
    (let [r (run started [:spar/draft "read notes/idea.md"] [:spar/submit "read notes/idea.md"])]
      (is (= "" (get-in r [:state :spar :pane :draft])))
      (is (= :reads (:kind (last (get-in r [:state :spar :session :notes])))))))
  (testing "a control with its meaning does what the typed word does"
    (is (= {:kind :pending :ids []}
           (dissoc (last (get-in (run started [:spar/do {:control :pending}]) [:state :spar :session :notes])) :t))))
  (testing "exit ends the pane with the session"
    (is (nil? (get-in (run started [:command {:id :spar/exit-exploration}]) [:state :spar :pane]))))
  (testing "a line sent from elsewhere leaves the draft alone"
    (is (= "half" (get-in (run started [:spar/draft "half"] [:spar/send "pending"])
                          [:state :spar :pane :draft]))))
  (testing "the up arrow in an empty box brings back the last message"
    (let [s (replied started)]
      (is (= "Hi" (get-in (run s [:spar/recall]) [:state :spar :pane :draft])))))
  (testing "minimizing and restoring keep the height the pane was dragged to"
    (let [s (:state (run started [:spar/position 40] [:spar/minimize] [:spar/minimize]))]
      (is (= 40 (get-in s [:spar :pane :position])))
      (is (false? (get-in s [:spar :pane :minimized?])))))
  (testing "a suggestion's change unfolds and folds"
    (is (= #{3} (get-in (run started [:spar/unfold 3]) [:state :spar :pane :unfolded])))
    (is (= #{} (get-in (run started [:spar/unfold 3] [:spar/unfold 3]) [:state :spar :pane :unfolded]))))
  (testing "going to a suggestion shows the document at its line"
    (let [s (:state (run (replied started) [:open-file "notes/idea.md"]))
          r (run s [:spar/goto 1])]
      (is (= "docs/exploration.md" (get-in r [:state :buffers (get-in r [:state :active]) :path])))
      (is (= [:goto 4] (last (:fx r)))))))

;; ── The suggestions in the document ────────────────────────────────────

(deftest the-marks-in-the-document
  (let [s (replied started)
        [m] (session/marks (session-of s) :document)]
    (testing "a pending suggestion shows where it would go"
      (is (= {:id 1 :op :add :status :pending} (select-keys m [:id :op :status])))
      (is (= (:from m) (:to m)))
      (is (= "\"Cards.\"" (:text m))))
    (testing "a tab of the document shows the document's marks, and any other tab none"
      (let [path (:path (session-of s))]
        (is (= [m] (pane/marks (:spar s) path)))
        (is (empty? (pane/marks (:spar s) "notes/idea.md")))
        (is (empty? (pane/marks {} path)) "without a session")))
    (testing "once accepted, it shows nothing"
      (is (empty? (session/marks (session-of (:state (run s [:spar/send "yes"]))) :document))))
    (testing "an edit that touches it makes it stale, at the point it moved to, with the reason"
      (let [id (document-tab s)
            old (get-in s [:buffers id :state])
            doc (editor/text old)
            at (:from m)
            edited (editor/with-edits old [[(dec at) (inc at) "X"]])
            [stale] (session/marks (session-of (:state (run s [:editor-state old edited]))) :document)]
        (is (str/includes? doc "stated\n\n"))
        (is (= :stale (:status stale)))
        (is (= "#1 is stale: your edit changed this text." (:why stale)))))))

(deftest going-to-a-stale-suggestion
  (let [s (replied started)
        id (document-tab s)
        old (get-in s [:buffers id :state])
        at (:from (first (session/marks (session-of s) :document)))
        ;; many lines above it, then an edit across it
        edited (editor/with-edits old [[0 0 (apply str (repeat 30 "\n"))] [(dec at) (inc at) "Z"]])
        s2 (:state (run s [:editor-state old edited]))
        [stale] (session/marks (session-of s2) :document)
        r (run s2 [:spar/goto 1])]
    (is (= :stale (:status stale)))
    (is (= [:goto (inc (count (filter #{"\n"} (subs (editor/text edited) 0 (:from stale)))))]
           (last (:fx r))))))

(deftest showing-the-last-request
  (let [s (replied started)
        call (get-in s [:spar :session :last-sent :call])
        events (atom [])
        h (page/page (:state (run s [:spar/send "request"])) #(swap! events conj %))]
    (testing "the note names the call whose request was sent last, and the pane shows it"
      (is (= {:kind :request :call call}
             (dissoc (last (get-in (run s [:spar/send "request"]) [:state :spar :session :notes])) :t)))
      (is (str/includes? (text (with-class h :div "request")) "{}")))
    (testing "before any call has ended, there is nothing to show"
      (is (= :no-request (:kind (last (get-in (run started [:spar/send "request"]) [:state :spar :session :notes]))))))
    (testing "an earlier call's request is no longer kept"
      (is (str/includes? (text (page/page (assoc-in (:state (run s [:spar/send "request"]))
                                                    [:spar :session :last-sent :call] 999)
                                          (fn [_])))
                         "no longer kept")))))

(deftest a-reply-that-could-not-be-used
  (let [{:keys [state req]} (streaming started "Hi")
        why "The reply does not have the expected shape: {\"move\""
        s (:state (run state (message (p/reply (:id req) :ok {:value nil :problem why
                                                              :asked {:role :user :texts []} :answered {:role :assistant :text ""} :usage {}
                                                              :stop-reason :end :sent {}}))))
        h (page/page s (fn [_]))]
    (testing "the note says what happens next, and why is folded under it"
      (is (str/includes? (text h) "The reply could not be used, so it is left out of our chat. Try again."))
      (is (not (str/includes? (text h) why)))
      (is (str/includes? (text h) "Show why")))
    (testing "a click on the fold unfolds why, and the whole message shows"
      (let [fold (first (filter #(= "Show why" (text %)) (with-class h :span "fold")))
            e (:on-click (second fold))
            h2 (page/page (:state (run s e)) (fn [_]))]
        (is (= [:spar/unfold [:why (:call req)]] e))
        (is (str/includes? (text (with-class h2 :div "detail")) why))
        (is (str/includes? (text h2) "Show less"))))))

(deftest the-cost-line
  (are [usage spent words] (= words (pane/cost-text usage spent))
    {:input 0 :output 0}                                           {:dollars 0 :partial? false}     "0 in, 0 out · ~$0.00"
    {:input 4 :cache-read 38000 :cache-write-1h 9900 :output 6200} {:dollars 0.21 :partial? false}  "48k in, 6k out · ~$0.21"
    {:input 940 :output 12}                                        {:dollars 0.004 :partial? true}  "940 in, 12 out · ~$0.00 (partial)"
    {:input 1200}                                                  nil                              "1k in, 0 out"))

(deftest who-answered
  (testing "a call to this machine went to local, any other to its host"
    (is (= "local" (pane/where-text "http://localhost:11434/v1/chat/completions")))
    (is (= "local" (pane/where-text "http://127.0.0.1:1234/v1")))
    (is (= "local" (pane/where-text "http://[::1]:8080/v1")))
    (is (= "openrouter.ai" (pane/where-text "https://openrouter.ai/api/v1/chat/completions"))))
  (testing "the model that answered comes first, then the options as they are, then where"
    (is (= "m2 · 1h · high · api.anthropic.com" (pane/via-text {:provider fixtures/entry} {:model "m2"})))
    (is (= "m · 1h · high · api.anthropic.com" (pane/via-text {:provider fixtures/entry} nil)))
    (is (nil? (pane/via-text {} nil)))))

;; ── Reviews, the exit check and the cost line ──────────────────────────

(defn- point
  "A review point with the label `why` that adds `text` to the end of the section `section`."
  [why section text]
  {:why why :point (str why " point.") :edit {:section section :op "add" :find "" :text text}})

(defn- reviewed
  "The state after a whole-document review of the state `s`, which made `points`.
  When `end?` is false, the review is still running."
  [s points end?]
  (let [r (run s [:command {:id :spar/review-document}])
        req (request-of r :spar/call)
        events (for [pt points] (message (p/event :spar/point {:call (:call req) :point pt})))]
    (:state (apply run (:state r)
                   (concat events
                           (when end?
                             [(message (p/reply (:id req) :ok {:value {:points points :checks [{:check (first (documents/checks :exploration)) :holds false}
                                                                                                {:check (second (documents/checks :exploration)) :holds true}]
                                                                       :principles [{:principle "Simplicity" :state "holds" :note ""}
                                                                                    {:principle "Values not places" :state "concern" :note "Cards are updated in place."}
                                                                                    {:principle "Epochal time" :state "bent" :note "Decisions: one reader only."}]}
                                                                :asked {:role :user :texts []} :answered {:role :assistant :text ""} :model "m" :usage {:input 1000 :output 200}
                                                                :stop-reason :end :sent {}}))]))))))

(deftest a-review-in-the-pane
  (let [points [(point "Simplicity" "Assumptions" "- A.") (point "Decomplecting" "Unknowns" "- B.")]
        h (fn [s] (page/page s (fn [_])))]
    (testing "while it runs, its points show as they come, and the answers wait"
      (let [running (h (reviewed (replied started) (take 1 points) false))]
        (is (str/includes? (text (with-class running :div "points")) "REVIEW · whole document"))
        (is (str/includes? (text (with-class running :div "points")) "Reviewing …"))
        (is (empty? (with-class running :div "points-foot")))))
    (let [done (h (reviewed (replied started) points true))
          block (with-class done :div "points")]
      (testing "once it has ended, every point shows its label, its sentence and its suggestion"
        (is (str/includes? (text block) "2 points"))
        (is (= ["SIMPLICITY" "DECOMPLECTING" "READY?"] (map text (with-class block :div "move"))))
        (is (= ["PRINCIPLES"] (map text (with-class block :div "move scorecard"))))
        (is (= 2 (count (with-class block :div "suggestion pending")))))
      (testing "the footer names the answers, and the readiness checks end it, with their verdict"
        (is (= "yes all · no all · or by number, such as yes 2 3" (text (with-class block :div "points-foot"))))
        (let [[a b c d] (documents/checks :exploration)]
          (testing "every check of the kind shows, and one the model left out is open"
            (is (= [(str "○ " a) (str "✓ " b) (str "○ " c) (str "○ " d)]
                   (take 4 (map text (with-class (with-class block :div "readiness") :div "text"))))))
          (testing "then every principle, in order: a bent one with its reason, and one left out is a concern"
            (is (= ["✓ Simplicity" "○ Decomplecting" "○ Values not places: Cards are updated in place."
                    "○ Composition over inheritance" "○ Transparency" "◇ Epochal time: Decisions: one reader only."
                    "○ Data over functions over macros"]
                   (drop 4 (map text (with-class (with-class block :div "readiness") :div "text")))))))
        (is (= "Not done yet: 3 checks and 5 principles are open." (text (with-class block :div "verdict"))))))))

(deftest the-verdict
  (are [checks scores words] (= words (pane/verdict-text checks scores))
    [{:check "a" :holds true}]  [{:state :holds} {:state :bent}]       "Done: every check holds, and every principle holds or is bent on purpose."
    [{:check "a" :holds false}] [{:state :holds}]                      "Not done yet: 1 check is open."
    [{:check "a" :holds false} {:check "b" :holds false}] []           "Not done yet: 2 checks are open."
    [{:check "a" :holds true}]  [{:state :concern}]                    "Not done yet: 1 principle is open."
    [{:check "a" :holds false}] [{:state :concern} {:state :concern}]  "Not done yet: 1 check and 2 principles are open."))

(deftest every-warning-has-its-words
  (doseq [[kind] bare-edit.spar.steps/warning-kinds]
    (is (string? (get pane/warning-words kind)) (str kind))))

(deftest the-design-principles-of-an-exploration
  (let [shown (text (page/page (:state (run started [:spar/send "principles"])) (fn [_])))]
    (testing "each with what to watch for in an exploration, and the practices of an exploration"
      (is (str/includes? shown "and what to watch for in an exploration:"))
      (is (str/includes? shown "Watch for an assumption left unsaid."))
      (is (str/includes? shown "Practices: Problem before solution, Trade-offs, Hammock")))))

(deftest a-suggestion-names-its-principle
  (let [block (with-class (page/page (replied started) (fn [_])) :div "suggestion-head")]
    (is (= ["Simplicity"] (map text (mapcat #(with-class % :span "principle") block))))))

(deftest a-review-of-the-changes-names-the-one-before
  (let [s (reviewed (replied started) [] true)
        id (document-tab s)
        old (get-in s [:buffers id :state])
        s2 (:state (run s [:editor-state old (editor/replaced old (str (editor/text old) "More.\n"))]
                        [:command {:id :spar/review-changes}]))]
    (is (str/includes? (text (with-class (page/page s2 (fn [_])) :div "points")) "REVIEW · changes since review 1"))))

(deftest the-cost-line-in-the-bar
  (let [s (-> (reviewed (replied started) [] true)
              )]
    (is (= "1k in, 200 out · ~$0.01"
           (text (with-class (page/page s (fn [_])) :span "cost"))))))

(deftest only-the-latest-block-names-the-answers
  (let [points [(point "Simplicity" "Assumptions" "- A.")]
        s (reviewed (reviewed (replied started) points true) [(point "Tension" "Tensions" "- T.")] true)
        blocks (with-class (page/page s (fn [_])) :div "points")]
    (is (= 2 (count blocks)))
    (is (empty? (with-class (first blocks) :div "points-foot")))
    (is (seq (with-class (second blocks) :div "points-foot")))))

;; ── Whose turn it is ───────────────────────────────────────────────────

(deftest what-the-pane-waits-for
  (let [s (replied started)]
    (testing "nothing, before anything was suggested"
      (is (nil? (pane/awaiting (session-of started)))))
    (testing "an answer to the suggestion of the latest reply"
      (is (= {:kind :suggestion :id 1 :op :add :section "The idea as first stated" :file :document} (pane/awaiting (session-of s))))
      (is (= "#1 Add to The idea as first stated: type yes or no" (pane/awaiting-text (pane/awaiting (session-of s))))))
    (testing "nothing, once it is answered"
      (is (nil? (pane/awaiting (session-of (:state (run s [:spar/send "yes"])))))))
    (testing "the open points of a review that has ended"
      (let [a (session-of (reviewed (answered s)
                                    [(point "Simplicity" "Assumptions" "- A.") (point "Tension" "Tensions" "- T.")]
                                    true))]
        (is (= {:kind :points :ids [2 3]} (pane/awaiting a)))
        (is (str/starts-with? (pane/awaiting-text (pane/awaiting a)) "2 points are open: type yes all"))))
    (testing "the question at exit, with the number of open suggestions"
      (is (= "3 suggestions are open: type discard to exit anyway, or answer them first"
             (pane/awaiting-text {:kind :exit :count 3}))))
    (testing "the line sits right above the input box, and the placeholder follows it"
      (let [h (page/page s (fn [_]))]
        (is (= "#1 Add to The idea as first stated: type yes or no" (text (with-class h :div "awaiting"))))
        (is (= "yes or no, or type to talk" (:placeholder (second (first (elements h :x-text-area))))))))))

(deftest a-call-that-waits
  (let [r (run started [:spar/send "Hi"])
        h (page/page (:state r) (fn [_]))]
    (testing "before anything arrives, the transcript says the model is thinking"
      (is (= "Thinking …" (text (with-class h :div "waiting"))))
      (is (seq (elements (with-class h :div "waiting") :x-spinner))))
    (testing "the bar shows it too, also when the pane is minimized"
      (let [hm (page/page (:state (run (:state r) [:spar/minimize])) (fn [_]))]
        (is (seq (elements (with-class hm :span "busy") :x-spinner)))
        (is (= "thinking" (text (with-class hm :span "busy"))))))
    (testing "once text arrives, the text shows instead"
      (let [id (:call (request-of r :spar/call))
            h2 (page/page (:state (run (:state r) (message (p/event :spar/text {:call id :text "So"})))) (fn [_]))]
        (is (empty? (with-class h2 :div "waiting")))))))

(deftest a-start-that-did-not-continue-says-why
  (let [s (assoc steps/initial-state :questions [{:kind :spar/new-document :assistant :spec :path "docs/spec.md" :language :markdown
                                                  :passed-over "notes/idea.md"}])
        h (page/page s (fn [_]))]
    (is (str/includes? (text (first (elements h :x-modal)))
                       "notes/idea.md is not a spec. Its sections differ, so a new one starts."))))
