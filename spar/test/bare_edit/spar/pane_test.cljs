(ns bare-edit.spar.pane-test
  "Tests BareSpar's pane and its bar as values, from BareSpar's value, with no browser.
  A view is checked by the exact text of the element its words belong to, found by its class."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.drive :as d]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.steps :as steps]
            [bare-edit.spar.talk :as talk]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]))

;; ── Reading hiccup ─────────────────────────────────────────────────────

(defn- elements
  [h tag]
  (filter #(and (vector? %) (= tag (first %)))
          (tree-seq #(or (vector? %) (seq? %)) #(if (vector? %) (rest %) (seq %)) h)))

(defn- with-class
  [h tag cls]
  (filter #(= cls (:class (second %))) (elements h tag)))

(defn- text
  [h]
  (apply str (filter string? (tree-seq #(or (vector? %) (seq? %)) seq h))))

(defn- texts
  [h tag cls]
  (map text (with-class h tag cls)))

(defn- highlight
  "A highlighter that gives the whole `text` one piece, marked with its `language`."
  [text language]
  [[text (str "hl-" (name language))]])

(defn- view
  [ctx]
  (pane/pane-view (:spar ctx) nil highlight))

(defn- bar
  [ctx]
  (pane/bar-view (:spar ctx)))

(defn- rows
  "The kinds of the rows of the transcript of the session in the context `ctx`."
  [ctx]
  (map :row (pane/transcript (d/session ctx))))

;; ── Sessions ───────────────────────────────────────────────────────────

(def ^:private cards
  "A suggestion that adds the idea to its section, and names the principle it serves."
  {:section "The idea as first stated" :op "add" :find "" :text "\"Cards.\"" :principle "Simplicity"})

(defn- replied
  "An exploration whose first reply restates the idea and suggests [[cards]]."
  []
  (d/talked (s/started) "Hi" {:move "restate" :text "So you want cards." :suggestion cards}))

(defn- point
  "A review point labelled `why` that adds `text` to the end of the section `section`."
  [why section text]
  {:why why :point (str why " point.") :edit {:section section :op "add" :find "" :text text}})

(def ^:private two-points
  "Two points of a review of the document."
  [(point "Simplicity" "Assumptions" "- A.") (point "Decomplecting" "Unknowns" "- B.")])

(defn- review
  "The context `ctx` after a review of the document streams `points`.
  When `answer` is given, the call ends with it, and else it still runs."
  ([ctx points] (review ctx points nil))
  ([ctx points answer]
   (let [c (d/run ctx (s/command :spar/review-document))
         req (d/request-of c :spar/call)]
     (apply d/run c (concat (for [p points] (d/event (:call req) :spar/point {:point p}))
                            (when answer [(d/ended req answer)]))))))

(defn- reviewed
  "The context `ctx` after a review of the document found `points`, with checks and principles.
  It starts from [[replied]] when `ctx` is not given."
  ([points] (reviewed (replied) points))
  ([ctx points]
   (let [[a b] (documents/checks :exploration)]
     (review ctx points {:points points
                         :checks [{:check a :holds false} {:check b :holds true}]
                         :principles [{:principle "Simplicity" :state "holds" :note ""}
                                      {:principle "Values not places" :state "concern" :note "Cards are updated in place."}
                                      {:principle "Epochal time" :state "bent" :note "Decisions: one reader only."}]}))))

;; ── The transcript ─────────────────────────────────────────────────────

(deftest the-rows-of-the-transcript
  (testing "a new session shows its two notes"
    (is (= [:note :note] (rows (s/started)))))
  (testing "the reply that arrives shows after the message, from what arrived"
    (let [c (d/run (s/started) [:spar/send "Hi"])
          call (:call (d/request-of c :spar/call))
          c2 (d/run c (d/event call :spar/move {:move "restate"}) (d/event call :spar/text {:text "So you want cards."}))]
      (is (= [:note :note :said :reply] (rows c2)))
      (is (= {:move :restate :text "So you want cards." :streaming? true :follows? false}
             (select-keys (last (pane/transcript (d/session c2))) [:move :text :streaming? :follows?])))))
  (testing "a reply that ended holds its suggestion, and is no longer streaming"
    (let [r (last (pane/transcript (d/session (replied))))]
      (is (= [1] (:suggestions r)))
      (is (nil? (:streaming? r)))))
  (testing "a note made while the reply arrived comes after the reply"
    (let [c (d/talked (s/started) "Hi" {:text "Why?" :suggestion {:section "The problem" :op "replace" :find "nowhere" :text "x"}})]
      (is (= [:note :note :said :reply :note] (rows c)))
      (is (= :unplaced (get-in (last (pane/transcript (d/session c))) [:note :kind])))))
  (testing "a bare yes is noted after the reply, then goes on as the next turn"
    (let [c (d/run (replied) [:spar/send "yes"])]
      (is (= [:said :reply :note :said :reply] (take-last 5 (rows c))))
      (is (:streaming? (last (pane/transcript (d/session c))))))))

(deftest the-cut-line
  (let [a {:talk [{:t 1 :turn/role :developer :turn/call 1 :turn/text "a"} {:t 4 :turn/role :developer :turn/call 2 :turn/text "b"}]
           :calls [{:t 2 :call/id 1 :call/recipe :talk :call/from 1} {:t 5 :call/id 2 :call/recipe :talk :call/from 2}]
           :replies [{:t 3 :reply/call 1} {:t 6 :reply/call 2}]
           :notes [] :suggestions [] :changes [] :decisions [] :reviews [] :reads []}]
    (testing "the line sits just before the first message still sent"
      (is (= [:said :cut :said] (map :row (pane/transcript a)))))
    (testing "while the first call is still sent, there is no line"
      (is (not-any? #(= :cut (:row %)) (pane/transcript (assoc-in a [:calls 1 :call/from] 1)))))))

;; ── A reply and its suggestion ─────────────────────────────────────────

(deftest a-reply-in-the-pane
  (let [reply (first (with-class (view (replied)) :div "reply"))]
    (testing "its move shows in capitals, with who answered"
      (is (= "RESTATE" (first (filter string? (first (with-class reply :div "move"))))))
      (is (= [(str (:model d/reply-sent) " · 1h · high · api.anthropic.com")] (texts reply :span "via"))))
    (testing "its text is coloured as Markdown"
      (is (= ["So you want cards."] (texts reply :span "hl-markdown"))))
    (testing "its suggestion shows its id, which goes to it, what it does where, its principle and its answers"
      (let [line (first (with-class reply :div "suggestion pending"))
            [id what] (elements (first (with-class line :div "suggestion-head")) :span)]
        (is (= "#1" (text id)))
        (is (= [:spar/goto 1] (:on-click (second id))))
        (is (= "Add to The idea as first stated" (text what)))
        (is (= ["Simplicity"] (texts line :span "principle")))
        (is (= ["(yes/no)"] (texts line :span "answer")))
        (is (= ["\"Cards.\""] (texts line :div "new")))))))

(deftest where-a-point-in-a-file-is
  (let [place #(texts (pane/pane-view (:spar %) (get-in % [:view :open]) highlight) :span "place")
        c (s/reviewed)]
    (testing "it names its file and the line it is on, and goes to it"
      (is (= ["src/app/settings.clj:5" "src/app/settings.clj:4"] (place c)))
      (is (= [[:spar/goto 1] [:spar/goto 2]]
             (map (comp :on-click second) (with-class (view c) :span "place")))))
    (testing "the line follows an edit above it"
      (is (= ["src/app/settings.clj:7" "src/app/settings.clj:6"]
             (place (d/edited c s/settings-path "(ns app.settings)" "(ns app.settings)\n\n")))))
    (testing "in a file in no tab, its line in the text its call saw"
      (is (= ["src/app/settings.clj:5" "src/app/settings.clj:4"] (place (assoc-in c [:view :open] {})))))))

(deftest a-reply-that-could-not-be-used
  (let [c (d/run (s/started) [:spar/send "Hi"])
        req (d/request-of c :spar/call)
        why "The reply does not have the expected shape."
        c2 (d/run c (d/reply-to req :ok {:value nil :problem why :asked {:role :user :texts []}
                                         :answered {:role :assistant :text ""} :usage {} :stop-reason :end :sent {}}))
        fold (first (with-class (view c2) :span "fold"))]
    (testing "why is folded under its note"
      (is (empty? (with-class (view c2) :div "detail")))
      (is (= "Show why" (text fold)))
      (is (= [:spar/unfold [:why (:call req)]] (:on-click (second fold)))))
    (testing "unfolded, it shows why"
      (let [h (view (assoc-in c2 [:spar :pane :unfolded] #{[:why (:call req)]}))]
        (is (= [why] (texts h :div "detail")))
        (is (= ["Show less"] (texts h :span "fold")))))))

(deftest the-last-request
  (let [c (d/run (replied) [:spar/send "request"])]
    (testing "it shows the body of the request sent last, as JSON"
      (is (= [(str "{\n  \"model\": \"" (:model d/reply-sent) "\"\n}")] (texts (view c) :div "request"))))
    (testing "an earlier call's request is no longer kept"
      (is (= ["The request of that call is no longer kept."]
             (texts (view (assoc-in c [:spar :session :last-sent :call] 999)) :div "request"))))))

;; ── Reviews ────────────────────────────────────────────────────────────

(defn- head
  "The words that name the block of points `block`."
  [block]
  (text (first (elements (first (with-class block :div "points-head")) :span))))

(deftest a-review-of-the-document-in-the-pane
  (testing "while it runs, its points show as they come, and the answers wait"
    (let [block (first (with-class (view (review (replied) (take 1 two-points))) :div "points"))]
      (is (= "REVIEW · whole document" (head block)))
      (is (seq (with-class block :div "waiting")))
      (is (empty? (with-class block :div "points-foot")))))
  (let [block (first (with-class (view (reviewed two-points)) :div "points"))
        readiness (texts (first (with-class block :div "readiness")) :div "text")
        [a b c dd] (documents/checks :exploration)]
    (testing "once it has ended, every point shows its label, its sentence, coloured, and its suggestion"
      (is (= ["SIMPLICITY" "DECOMPLECTING" "READY?"] (texts block :div "move")))
      (is (= ["Simplicity point." "Decomplecting point."] (texts block :span "hl-markdown")))
      (is (= 2 (count (with-class block :div "suggestion pending")))))
    (testing "the footer names the answers"
      (is (= ["yes all · no all · or by number, such as yes 2 3"] (texts block :div "points-foot"))))
    (testing "every check of the kind shows, and one the model left out is open"
      (is (= [(str "○ " a) (str "✓ " b) (str "○ " c) (str "○ " dd)] (take 4 readiness))))
    (testing "then every principle in order, a bent one with its reason, and one left out a concern"
      (is (= ["✓ Simplicity" "○ Decomplecting" "○ Values not places: Cards are updated in place."
              "○ Composition over inheritance" "○ Transparency" "◇ Epochal time: Decisions: one reader only."
              "○ Data over functions over macros"]
             (drop 4 readiness))))
    (testing "and the verdict"
      (is (= ["Not done yet: 3 checks and 5 principles are open."] (texts block :div "verdict"))))))

(deftest the-map-of-the-document
  (let [doc (-> (documents/markdown :exploration)
                (str/replace "## The problem\n" "## The problem\nCards get lost.\n")
                (str/replace "## Parked\n" (str "## Parked\n" documents/not-needed "\n")))
        progress #(first (with-class (pane/pane-view (:spar %1) (when %2 {(:path (d/session %1)) {:text %2}}) highlight) :div "progress"))
        sections (texts (progress (replied) doc) :span "section section-filled")]
    (testing "each section shows with its state, and a filled one stands out"
      (is (= ["✓ The problem"] sections))
      (is (= (str "○ The idea as first stated" "✓ The problem" "○ Who has it, and when" "○ Assumptions"
                  "○ Alternatives" "○ Unknowns" "○ Tensions" "○ Decisions" "– Parked" "○ Open questions")
             (text (progress (replied) doc)))))
    (testing "after a review of the whole document, the checks that held then"
      (is (= ["1/4 checks"] (texts (progress (reviewed two-points) doc) :span "checks"))))
    (testing "no map without the document, or with none of its sections, or for code"
      (is (nil? (progress (replied) nil)))
      (is (nil? (progress (replied) "# Notes\n")))
      (is (nil? (progress (s/coding) s/code))))))

(deftest only-the-latest-block-names-the-answers
  (let [blocks (with-class (view (reviewed (reviewed [(first two-points)]) [(point "Tension" "Tensions" "- T.")])) :div "points")]
    (is (= 2 (count blocks)))
    (is (empty? (with-class (first blocks) :div "points-foot")))
    (is (seq (with-class (second blocks) :div "points-foot")))))

(deftest what-a-review-is-of
  (testing "a review of code names its lens and the form, and its footer the answers of points"
    (let [block (first (with-class (view (s/reviewed)) :div "points"))]
      (is (= "REVIEW · Clojure principles · merge-settings in src/app/settings.clj" (head block)))
      (is (= ["advice and a number, such as advice 1 · no all · or no and numbers"] (texts block :div "points-foot")))))
  (testing "a review of the changes since the last commit says so"
    (let [c (d/run (s/coding) [:spar/send "review changes bugs"])
          c2 (d/run c (d/reply-to (d/request-of c :git/changes) :ok {:paths [s/settings-path] :diff "+x" :texts {s/settings-path s/code}}))
          c3 (d/run c2 (d/ended (d/request-of c2 :spar/call) {:points [] :text "None."}))]
      (is (= (str "REVIEW · " (:title (lenses/lens :bugs)) " · changes since the last commit")
             (head (first (with-class (view c3) :div "points")))))))
  (testing "a review of the document's changes names the review before"
    (let [c (-> (reviewed [])
                (d/edited s/document-path "## The problem" "More.\n\n## The problem")
                (d/run (s/command :spar/review-changes)))]
      (is (= "REVIEW · changes since review 1" (head (second (with-class (view c) :div "points"))))))))

(deftest what-a-review-looks-through
  (let [c (d/run (s/coding) [:spar/send "review"])
        t (:t (first (filter #(= :reviewing (:kind %)) (:notes (d/session c)))))
        fold (first (with-class (view c) :span "fold"))]
    (testing "under the note, a fold opens what each entry of the lens asks"
      (is (= "Show what each asks" (text fold)))
      (is (= [:spar/unfold [:asks t]] (:on-click (second fold))))
      (is (= (map :name (:asks (lenses/lens :principles)))
             (texts (view (assoc-in c [:spar :pane :unfolded] #{[:asks t]})) :span "ask-name")))))
  (testing "lenses lists each lens with what is typed for it, then what the lens asks"
    (let [h (view (d/run (s/coding) [:spar/send "lenses bugs"]))]
      (is (some #{(str "review bugs · " (:title (lenses/lens :bugs)))} (texts h :div "lens")))
      (is (= (map :name (:asks (lenses/lens :bugs))) (texts h :span "ask-name"))))))

(deftest the-principles-in-the-pane
  (let [h (view (d/run (s/started) [:spar/send "principles"]))
        {:keys [means signs]} (first principles/principles)]
    (testing "each principle shows what it means and what to watch for at the stage"
      (is (= (map :name principles/principles) (texts h :span "ask-name")))
      (is (= (str " " means ". Watch for " (get signs :exploration) ".") (first (texts h :span "ask-text")))))
    (testing "then the practices of the stage"
      (is (= [(str "Practices: " (str/join ", " (lenses/practices :exploration)) ".")]
             (texts (first (with-class h :div "asks")) :div "muted"))))))

;; ── The input and what the pane waits for ──────────────────────────────

(deftest the-input-box
  (let [box (second (first (elements (view (d/run (s/started) [:spar/draft "one\ntwo"])) :x-text-area)))]
    (testing "it holds the draft and grows with its lines"
      (is (= "one\ntwo" (:value box)))
      (is (= 2 (:rows box))))
    (testing "what is typed is the draft, and its keys are the pane's bindings"
      (is (= {:event [:spar/draft] :value? true} (:on-x-text-area-input box)))
      (is (= {:keys (pane/input-keys (d/session (s/started)))} (:on-keydown box))))))

(deftest the-input-keys
  (testing "Enter sends the box's text, Shift-Enter is left to the box, and up in an empty box recalls"
    (is (= [{:key "Enter" :shift? false :event [:spar/submit] :value? true}
            {:key "ArrowUp" :empty? true :event [:spar/recall]}]
           (pane/input-keys (d/session (s/started))))))
  (testing "Escape stops a reply, and is bound only while one runs"
    (is (some #{{:key "Escape" :event [:spar/stop]}} (pane/input-keys (d/session (d/run (s/started) [:spar/send "Hi"])))))))

(deftest what-the-pane-waits-for
  (testing "nothing before anything is suggested, and nothing once it is answered"
    (is (nil? (pane/awaiting (d/session (s/started)))))
    (is (nil? (pane/awaiting (d/session (d/run (replied) [:spar/send "yes"]))))))
  (testing "the suggestion of the latest reply, or in code its file"
    (is (= {:kind :suggestion :id 1 :op :add :section "The idea as first stated" :file :document} (pane/awaiting (d/session (replied)))))
    (is (= {:kind :suggestion :id 1 :op :replace :file s/settings-path} (pane/awaiting (d/session (s/written))))))
  (testing "the open points of a review, or of a review of code"
    (is (= :points (:kind (pane/awaiting (d/session (reviewed (d/run (replied) [:spar/send "no 1"]) two-points))))))
    (is (= {:kind :code-points :ids [1 2]} (pane/awaiting (d/session (s/reviewed))))))
  (testing "its line sits right above the input box, and the placeholder follows it"
    (let [h (view (replied))]
      (is (= ["#1 Add to The idea as first stated: type yes or no"] (texts h :div "awaiting")))
      (is (= "yes or no, or type to talk" (:placeholder (second (first (elements h :x-text-area)))))))
    (is (= "Type to talk" (:placeholder (second (first (elements (view (s/started)) :x-text-area))))))))

(deftest a-blind-spot-shows-what-became-of-it
  (let [spot (fn [area] {:area area :missing "Not touched." :question "Does it matter?"})
        asked (d/run (s/accepted) (s/command :spar/find-blind-spots {:label "Find blind spots"}))
        c (d/run asked (d/ended (d/request-of asked :spar/call)
                                {:blind-spots [(spot "Time") (spot "Cost")] :text ""}))
        [one two] (map :suggestion/id (talk/open-blind-spots (d/session c)))
        c2 (d/run c [:spar/send (str "dismiss " two)] [:spar/send (str "talk " one)])]
    (is (= ["(dismiss or talk)" "(dismiss or talk)"] (take-last 2 (texts (view c) :span "answer"))))
    (is (= ["discussed" "dismissed"] (take-last 2 (texts (view c2) :span "answer"))))))

(deftest the-words-of-what-the-pane-waits-for
  (are [waiting words] (= words (pane/awaiting-text waiting))
    {:kind :suggestion :id 1 :op :add :section "Assumptions"}  "#1 Add to Assumptions: type yes or no"
    {:kind :suggestion :id 1 :op :replace :file "src/a.clj"}   "#1 Replace in src/a.clj: type yes or no"
    {:kind :suggestion :id 2 :op :run :file "src/a.clj"}       "#2 Experiment on src/a.clj: yes to see it, no to skip it"
    {:kind :points :ids [2 3]}                                 "2 points are open: type yes all, no all, or yes and their numbers, such as yes 2 3"
    {:kind :code-points :ids [1]}                              "1 point is open: type advice and a number for help, such as advice 1, or no all to dismiss them"
    {:kind :blind-spots :ids [4 5]}                            "2 blind spots are open: type dismiss all, dismiss and numbers, or talk and a number, such as talk 4 or talk 4: your answer"
    {:kind :exit :count 3}                                     "3 suggestions are open: type discard to exit anyway, or answer them first"))

(deftest a-call-that-waits
  (let [c (d/run (s/started) [:spar/send "Hi"])]
    (testing "before anything arrives, the transcript says the model is thinking"
      (let [waiting (first (with-class (view c) :div "waiting"))]
        (is (= "Thinking …" (text waiting)))
        (is (seq (elements waiting :x-spinner)))))
    (testing "the bar shows it too, also when the pane is minimized"
      (let [busy (first (with-class (bar (d/run c [:spar/minimize])) :span "busy"))]
        (is (= "thinking" (text busy)))
        (is (seq (elements busy :x-spinner)))))
    (testing "once text arrives, the text shows instead"
      (is (empty? (with-class (view (d/run c (d/event (:call (d/request-of c :spar/call)) :spar/text {:text "So"}))) :div "waiting"))))))

;; ── The bar and the layout ─────────────────────────────────────────────

(deftest the-bar
  (testing "it names the assistant and its document, which opens it"
    (let [h (bar (replied))
          path (first (with-class h :span "path"))]
      (is (= [(get-in assistants/assistants [:exploration :title])] (texts h :span "title")))
      (is (= s/document-path (text path)))
      (is (= [:spar/document] (:on-click (second path))))))
  (testing "for the coding assistant, the level of the thread and its file"
    (let [h (bar (d/talked (s/coding) "How?" {:text "Which keys?"}))]
      (is (= ["Coding assistant · Direction"] (texts h :span "title")))
      (is (= [s/settings-path] (texts h :span "path")))))
  (testing "the pending count lists them"
    (let [pending (first (with-class (bar (replied)) :span "pending"))]
      (is (= "1 pending" (text pending)))
      (is (= [:spar/do {:control :pending}] (:on-click (second pending))))))
  (testing "the cost line says what the session used"
    (is (= [(str (:input d/reply-usage) " in, " (:output d/reply-usage) " out")] (texts (bar (replied)) :span "cost"))))
  (testing "its button minimizes the pane, and restores it"
    (let [button #(second (first (elements (bar %) :x-button)))]
      (is (= [:spar/minimize] (:on-click (button (replied)))))
      (is (= "Restore the pane" (:title (button (d/run (replied) [:spar/minimize]))))))))

(deftest the-layout
  (are [spar layout] (= layout (pane/layout spar))
    {}                                                  {:bar? false :open? false :position nil}
    {:session {} :pane {:position 40}}                  {:bar? true :open? true :position 40}
    {:session {} :pane {:minimized? true :position 40}} {:bar? true :open? false :position 40}))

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
    (is (= "m2 · 1h · high · api.anthropic.com" (pane/via-text :exploration {:call/provider fixtures/entry} {:reply/model "m2"})))
    (is (= "m · 1h · high · api.anthropic.com" (pane/via-text :exploration {:call/provider fixtures/entry} nil)))
    (is (nil? (pane/via-text :exploration {} nil))))
  (testing "the options are those of the call's role"
    (let [entry (assoc fixtures/entry :by-role {:talk {:options {:effort "low"}}})]
      (is (= "m · 1h · low · api.anthropic.com" (pane/via-text :exploration {:call/provider entry :call/recipe :talk} nil)))
      (is (= "m · 1h · high · api.anthropic.com" (pane/via-text :exploration {:call/provider entry :call/recipe :review} nil)))))
  (testing "the model is the one the call's assistant has for its role"
    (let [entry (assoc fixtures/entry :by-assistant {:coding {:talk {:model "s"}}})]
      (is (= "s · 1h · high · api.anthropic.com" (pane/via-text :coding {:call/provider entry :call/recipe :talk} nil)))
      (is (= "m · 1h · high · api.anthropic.com" (pane/via-text :spec {:call/provider entry :call/recipe :talk} nil))))))

(deftest the-verdict
  (are [checks scores words] (= words (pane/verdict-text checks scores))
    [{:check "a" :holds true}]  [{:state :holds} {:state :bent}]       "Done: every check holds, and every principle holds or is bent on purpose."
    [{:check "a" :holds false}] [{:state :holds}]                      "Not done yet: 1 check is open."
    [{:check "a" :holds false} {:check "b" :holds false}] []           "Not done yet: 2 checks are open."
    [{:check "a" :holds true}]  [{:state :concern}]                    "Not done yet: 1 principle is open."
    [{:check "a" :holds false}] [{:state :concern} {:state :concern}]  "Not done yet: 1 check and 2 principles are open."))

;; ── The marks in a file ────────────────────────────────────────────────

(deftest the-marks-in-the-document
  (let [c (replied)
        [m] (pane/marks (:spar c) s/document-path)]
    (testing "a pending suggestion shows where it would go, in the document's tab and no other"
      (is (= {:id 1 :op :add :status :pending :text "\"Cards.\""} (select-keys m [:id :op :status :text])))
      (is (= (:from m) (:to m)))
      (is (empty? (pane/marks (:spar c) "notes/idea.md")))
      (is (empty? (pane/marks {} s/document-path))))
    (testing "once accepted, it shows nothing"
      (is (empty? (pane/marks (:spar (d/run c [:spar/send "yes"])) s/document-path))))
    (testing "an edit that touches it makes it stale, with the reason"
      (let [[stale] (pane/marks (:spar (d/edited c s/document-path "stated\n\n## The problem" "statedX## The problem")) s/document-path)]
        (is (= :stale (:status stale)))
        (is (= "#1 is stale: your edit changed this text." (:why stale)))))))

(deftest the-marks-in-code
  (testing "a suggestion in a file shows there"
    (is (= [:pending] (map :status (pane/marks (:spar (s/written)) s/settings-path)))))
  (testing "the points of a review show in the code, until no all, and an edit to their code changes them"
    (let [c (s/reviewed)]
      (is (= [:pending :pending] (map :status (pane/marks (:spar c) s/settings-path))))
      (is (empty? (pane/marks (:spar (d/run c [:spar/send "no all"])) s/settings-path)))
      (is (= :stale (:status (first (pane/marks (:spar (d/edited c s/settings-path "(merge defaults user)" "(into defaults user)")) s/settings-path))))))))

;; ── An experiment ──────────────────────────────────────────────────────

(def ^:private experiment
  "A reply that proposes an experiment on merge-settings that calls a function with side effects."
  {:text "Try it." :suggestion {:code "(merge-settings {:ruler (swap! a inc)} {})" :why "Shows it."}})

(deftest an-experiment-in-the-pane
  (let [c (d/talked (s/coding) "Show me." experiment)
        line (first (with-class (view c) :div "suggestion pending"))]
    (testing "it has no mark in its file"
      (is (empty? (pane/marks (:spar c) s/settings-path))))
    (testing "its line shows what it finds out, not its code, and asks to see it"
      (is (= ["Shows it."] (texts line :div "why")))
      (is (not (str/includes? (text (view c)) "(swap! a inc)")))
      (is (= ["(see it? yes / skip? no)"] (texts line :span "answer"))))
    (testing "no skips it"
      (is (= ["skipped"] (texts (view (d/run c [:spar/send "no 1"])) :span "answer"))))))

(deftest the-experiment-dialog
  (let [dialog (pane/experiment-dialog (:spar (d/talked (s/coding) "Show me." experiment)) 1 [:answer])
        paragraphs (set (map text (elements dialog :p)))]
    (testing "it shows the whole code, what it finds out, its file, its warnings and the rights it runs with"
      (is (= "(merge-settings {:ruler (swap! a inc)} {})" (:code (second (first (elements dialog :x-code))))))
      (is (contains? paragraphs "Shows it."))
      (is (contains? paragraphs (str "It runs in a scratch namespace made from " s/settings-path ", its own in Clojure. "
                                     "Read it before you run it.")))
      (is (= [(str "It may " (get pane/warning-words :bang) ".")] (texts dialog :p "warnings")))
      (is (= ["It runs with your rights on this machine. Its result goes to the model with your next message."]
             (texts dialog :p "muted"))))
    (testing "its buttons answer the question, Run with :run and Cancel with :cancel, as a dismissal does"
      (is (= [[:answer :cancel] [:answer :run]] (map (comp :on-click second) (elements dialog :x-button))))
      (is (= [:answer :cancel] (:on-x-modal-dismiss (second dialog)))))))

(deftest every-warning-has-its-words
  (doseq [[kind] steps/warning-kinds]
    (is (string? (get pane/warning-words kind)) (str kind))))
