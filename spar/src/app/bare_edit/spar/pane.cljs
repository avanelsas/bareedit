(ns bare-edit.spar.pane
  "BareSpar's pane and its bar, as hiccup, from the session and how the pane shows.
  The transcript is a pure function of the session's facts: [[transcript]] merges them by
  `:t` into rows, and each row has a view. The pane holds no state of its own. How it
  shows, the draft and the folds are in `:pane` of BareSpar's value, which the page state
  holds under `:spar`, see [[layout]]."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.string :as str]))

;; ── The rows of the transcript ─────────────────────────────────────────

(defn- move-suggestions
  "The ids of the suggestions that the move of the call `call-id` made in the session `a`."
  [a call-id]
  (vec (for [s (:suggestions a) :when (and (= call-id (:call s)) (= :move (:source s)))] (:id s))))

(defn- cut-row
  "The row of the cut line in the session `a`, or `nil` when every turn is still sent.
  The line goes just before the developer's turn of the first talk call that is sent."
  [a]
  (let [talk-calls (filter #(= :talk (:recipe %)) (:calls a))
        from (:from (last talk-calls))]
    (when (and from (not= from (:id (first talk-calls))))
      (when-let [turn (first (filter #(and (= :developer (:role %)) (= from (:call %))) (:talk a)))]
        {:row :cut :t (:t turn) :order -1}))))

(defn where-text
  "Where a call to the address `url` went: `local` when its host is this machine, else the host."
  [url]
  (let [host (second (re-find #"^[a-zA-Z][a-zA-Z0-9+.-]*://(\[[^\]]*\]|[^/:?#]+)" (str url)))]
    (if (#{"localhost" "127.0.0.1" "[::1]"} host) "local" host)))

(defn via-text
  "Who answered the call `call`, as words: the model, the call's options and where it went.
  The model is the one that answered, from `reply`, or the one the call asked for while it
  runs. The options show as their values, as they are, in the order of their keys, so the
  same entry always reads the same. Returns `nil` for a call with no provider entry."
  [call reply]
  (when-let [{:keys [model options url]} (:provider call)]
    (str/join " · " (concat [(or (:model reply) model)] (map (comp str val) (sort-by key options)) [(where-text url)]))))

(defn transcript
  "The rows of the transcript of the session `a`, in the order of their `:t`. A row is:

  - `{:row :said :text}`, the developer's message
  - `{:row :reply :call :move :text :suggestions :stopped? :via}`, a reply that ended, with
    the ids of the suggestions its move made, and who answered it, see [[via-text]]
  - `{:row :reply :call :move :text :suggestions :streaming? true :follows?}`, the reply
    that arrives now, from the call's scratch, where `:follows?` says a suggestion is
    on its way
  - `{:row :points :call :recipe :scope :files :since :ids :checks :principles :running? :stopped?}`,
    a call that answers with points, with the ids of its points so far, and `:via`. `:checks` is the
    readiness of a review of the whole document, every check of the kind, see
    [[bare-edit.spar.documents/readiness]], and `:principles` how it stands against every
    design principle, see [[bare-edit.spar.principles/scorecard]]. `:since` is the id of the review a review of the
    changes follows, and `:latest?` says it is the one `yes all` answers. A call that failed shows only its note.
  - `{:row :note :note}`, a note of BareSpar
  - `{:row :cut}`, the line above which turns are no longer sent

  Every row holds the `:t` it is placed by. A reply, running or ended, is placed by its
  call, with `:order` 1, so it comes right after the message that started it, and what
  arrived while it ran comes after it. The cut line is placed by the turn it comes before,
  with `:order` -1 to come first. The rows are
  sorted by `[t order]`, where `order` is 0 unless a row says otherwise."
  [a]
  (let [running (talk/running a)
        stopped? #(:stopped (talk/reply-of a %))
        call-t (into {} (map (juxt :id :t)) (:calls a))
        call-of (into {} (map (juxt :id identity)) (:calls a))]
    (sort-by (juxt :t #(:order % 0))
             (concat
              (for [{:keys [role call text move t]} (:talk a)]
                (if (= :developer role)
                  {:row :said :t t :text text}
                  {:row :reply :t (get call-t call t) :order 1 :call call :move move :text text
                   :suggestions (move-suggestions a call) :stopped? (boolean (stopped? call))
                   :via (via-text (call-of call) (talk/reply-of a call))}))
              (when (and running (= :talk (:recipe running)))
                (let [{:keys [move text follows?]} (get-in a [:scratch (:id running)])]
                  [{:row :reply :t (:t running) :order 1 :call (:id running) :move move :text (or text "")
                    :suggestions (move-suggestions a (:id running))
                    :streaming? true :follows? (boolean follows?) :via (via-text running nil)}]))
              (for [call (:calls a)
                    :when (talk/points? (:recipe call))
                    :let [reply (talk/reply-of a (:id call))
                          review (first (filter #(= (:id call) (:call %)) (:reviews a)))
                          whole (when (not= :changes (:scope call)) review)]
                    :when (not (:error reply))]
                {:row :points :t (:t call) :order 1 :call (:id call) :recipe (:recipe call)
                 :scope (:scope call) :files (:files call) :lens (:lens call) :about (let [so (:scope-of call)]
                                             (if (:changes so) "changes since the last commit" (threads/about-text so)))
                 :since (count (filter #(< (call-t (:call %)) (:t call)) (:reviews a)))
                 :ids (talk/points-of a (:id call))
                 :checks (when whole (documents/readiness (assistants/document (:kind a)) (:checks whole)))
                 :principles (when whole (principles/scorecard (:principles whole)))
                 :running? (nil? reply) :stopped? (boolean (:stopped reply)) :via (via-text call reply)
                 :latest? (= (:id call) (:id (talk/latest-points a)))})
              (for [n (:notes a)]
                {:row :note :t (:t n) :note n})
              (some-> (cut-row a) vector)))))

;; ── Views ──────────────────────────────────────────────────────────────

(def input-class
  "The class of the pane's input box, by which the page finds it to give it the focus."
  "input-box")

(def transcript-class
  "The class of the pane's transcript, by which the page finds it to keep it following."
  "transcript")

(defn- waiting-view
  "The spinner and the words that say a call of `recipe` waits for the model."
  [recipe]
  [:div {:class "waiting"}
   [:x-spinner {:size "xs" :label "Waiting for the model"}]
   [:span (get-in talk/roles [recipe :waiting :pane])]])

(def fold-lines
  "How many lines of a suggestion's text show before it is unfolded."
  4)

(def ^:private op-words
  "The words before the section's name, or the file's, in a suggestion line, by operation."
  {:add "Add to" :replace "Replace in" :delete "Delete in" :point "At" :run "Experiment on"})

(def warning-words
  "How an experiment's warning reads, by its keyword.
  See [[bare-edit.spar.steps/warnings]]."
  {:bang "call a function with side effects (!)" :write "write a file" :read "read a file"
   :network "reach the network" :env "read the environment" :shell "run a program"
   :eval "evaluate code it builds" :delete "delete something" :def "define something"})

(def ^:private answer-words
  "What a suggestion line shows on its right, by its operation and its status.
  A pending suggestion not listed here shows `(yes/no)`, and any other its status, see
  [[status-words]]."
  {[:point :pending]  "(advice or no)"
   [:point :stale]    "changed"
   [:point :rejected] "dismissed"
   [:run :pending]    "(see it? yes / skip? no)"
   [:run :accepted]   "ran"
   [:run :rejected]   "skipped"})

(def ^:private status-words
  "What a suggestion line shows on its right for each status other than pending."
  {:accepted "accepted" :rejected "rejected" :stale "stale" :conflicting "conflict" :unplaced "not placed"})

(defn- markdown-view
  "The Markdown text `text`, coloured by `highlight`, in an element of `tag` and `class`.
  `highlight` is the editor's highlighter, see [[pane-view]]. `more` are children that
  follow the text."
  [highlight tag class text & more]
  (into [tag {:class class}
         (for [[piece cls] (highlight text :markdown)]
           (if cls [:span {:class cls} piece] piece))]
        more))

(defn- folded-text
  "The text `text` in a `div` of `class`, cut to [[fold-lines]] lines unless `unfolded?`.
  Returns the view and whether lines were left out, as `[view cut?]`."
  [class text unfolded?]
  (let [lines (str/split-lines (str text))
        cut? (and (not unfolded?) (> (count lines) fold-lines))]
    [[:div {:class class} (if cut? (str (str/join "\n" (take fold-lines lines)) " …") text)]
     cut?]))

(defn suggestion-view
  "The line of the suggestion `s` in the session `a`, with the whole change under it.
  It names the section the change is in, or in code the file, and the design principle it
  serves when it names one.
  An add shows its new text, a replace the old text struck through and then the new text,
  and a delete the old text struck through. An experiment shows what it finds out, its
  `:why`: its code shows in the dialog that opens on yes, see [[experiment-dialog]]. Long
  text is folded unless `unfolded?`. A click on the id sends `[:spar/goto id]`, and on the
  fold `[:spar/unfold id]`."
  [a {:keys [id op section file find text why] :as s} unfolded?]
  (let [status (:status (talk/suggestion-status a s))
        [old old-cut?] (when (#{:replace :delete} op) (folded-text "old" find unfolded?))
        [new new-cut?] (when (#{:add :replace} op) (folded-text "new" text unfolded?))]
    [:div {:class (str "suggestion " (name status))}
     [:div {:class "suggestion-head"}
      [:span {:class "id" :title "Show it in the document" :on-click [:spar/goto id]}
       (str "#" id)]
      [:span (str (op-words op) " " (or section file))]
      (when-let [p (:principle s)] [:span {:class "principle"} p])
      [:span {:class "fill"}]
      [:span {:class "answer"} (get answer-words [op status]
                                    (if (= :pending status) "(yes/no)" (status-words status)))]]
     old
     new
     (when (= :run op) [:div {:class "why"} why])
     (when (or old-cut? new-cut? unfolded?)
       [:span {:class "fold" :on-click [:spar/unfold id]}
        (if unfolded? "Show less" "Show all")])]))

(defn marks
  "What the file `path` shows of each open suggestion in it, from BareSpar's value `spar`, as data.
  The session's document shows the marks of `:document`, so they follow it when it is
  renamed, see [[bare-edit.spar.session/marks]]. Without a session there are none."
  [spar path]
  (if-let [a (:session spar)]
    (session/marks a (if (= path (:path a)) :document path))
    []))

(defn experiment-dialog
  "The dialog that shows the whole code of the experiment `id`, before it runs.
  The experiment is a suggestion of the session in BareSpar's value `spar`. The dialog
  says what the experiment finds out, names its file and its warnings, and says that it
  runs with the developer's rights. `answer` is the event that carries the choice, which
  is added to it last: Run sends `:run`, and Cancel, Escape and a click outside send
  `:cancel`, and the experiment stays pending."
  [spar id answer]
  (let [{:keys [file text why warnings]} (talk/suggestion (:session spar) id)]
    [:x-modal {:open true :label (str "Run experiment #" id) :size "xl" :on-x-modal-dismiss (conj answer :cancel)}
     [:div {:slot "header"} (str "Run experiment #" id)]
     [:p why]
     [:p (str "It runs in a scratch namespace of " file ". Read it before you run it.")]
     [:x-code {:language "clojure" :line-numbers true :wrap true :code (str text)}]
     (when (seq warnings)
       [:p {:class "warnings"} (str "It may " (str/join ", " (map warning-words warnings)) ".")])
     [:p {:class "muted"} "It runs with your rights on this machine. Its result goes to the model with your next message."]
     [:div {:slot "footer" :class "actions"}
      [:x-button {:variant "secondary" :on-click (conj answer :cancel)} "Cancel"]
      [:x-button {:variant "primary" :on-click (conj answer :run)} "Run"]]]))

(defn- request-view
  "The request body of the call `call`, as indented JSON, from `last-sent`, `{:call :body}`.
  It is folded to [[fold-lines]] lines unless `unfolded?`, and a click on the fold sends
  `[:spar/unfold [:request call]]`. Only the latest request is kept, so for an earlier
  call it says so instead."
  [last-sent call unfolded?]
  (if (= call (:call last-sent))
    (let [[view cut?] (folded-text "request" (js/JSON.stringify (clj->js (:body last-sent)) nil 2) unfolded?)]
      [:div
       view
       (when (or cut? unfolded?)
         [:span {:class "fold" :on-click [:spar/unfold [:request call]]}
          (if unfolded? "Show less" "Show all")])])
    [:div {:class "request"} "The request of that call is no longer kept."]))

(defn- points-head
  "The header words of the points row `r`: what it is, on the left, and how many, on the right."
  [{:keys [recipe scope since ids files lens about]}]
  (let [n (count ids)]
    (case (if lens :code-review recipe)
      :code-review [(str "REVIEW · " (:title (lenses/lens lens)) " · " about)
                    (str n (if (= 1 n) " point" " points"))]
      :exit-check ["BEFORE YOU GO" (str n (if (= 1 n) " thing" " things") " from the chat")]
      :skeleton   [(str "SKELETON · from " (str/join ", " files)) (str n (if (= 1 n) " section" " sections"))]
      :what-next  ["WHAT NEXT" (if (zero? n) "no step to mark done" "a step to mark done")]
      [(str "REVIEW · " (if (= :changes scope) (str "changes since review " since) "whole document"))
       (str n (if (= 1 n) " point" " points"))])))

(defn verdict-text
  "The verdict over the readiness `checks` and the [[principles/scorecard]] `scores`, as a sentence.
  A check that does not hold and a principle with a concern are open. A principle bent
  on purpose, with its reason in the document, is the developer's decision and is not.
  The verdict is computed from them, so it cannot disagree with them."
  [checks scores]
  (let [checks-open (count (remove :holds checks))
        principles-open (count (filter principles/open? scores))
        counted (fn [n one many] (when (pos? n) (str n " " (if (= 1 n) one many))))
        open (remove nil? [(counted checks-open "check" "checks")
                           (counted principles-open "principle" "principles")])]
    (if (empty? open)
      "Done: every check holds, and every principle holds or is bent on purpose."
      (str "Not done yet: " (str/join " and " open) (if (= 1 (+ checks-open principles-open)) " is" " are") " open."))))

(def ^:private state-marks
  "The mark of each state of a principle in a scorecard."
  {:holds "✓ " :bent "◇ " :concern "○ "})

(defn- readiness-view
  "The readiness of a review of the whole document, then its verdict.
  It shows the `checks`, each with ✓ or ○, and the `scores` of the principles, each with
  ✓, ◇ when bent on purpose, or ○, followed by its note."
  [checks scores]
  [:div {:class "readiness"}
   [:div {:class "move"} "READY?"]
   (for [{:keys [check holds]} checks]
     [:div {:class "text"} (str (if holds "✓ " "○ ") check)])
   (when (seq scores)
     [:div {:class "move scorecard"} "PRINCIPLES"])
   (for [{:keys [principle state note]} scores]
     [:div {:class "text"} (str (state-marks state) principle (when (seq note) (str ": " note)))])
   [:div {:class "verdict"} (verdict-text checks scores)]])

(defn points-view
  "The view of the points row `r` of the session `a`: a review or an exit check, all at once.
  A header names it and counts its points. Each point shows its label, its sentence and
  its suggestion line. When it is the latest such row and has ended with points still
  pending, a footer names the answers. A review of the whole document ends with its
  readiness checks, its principles and their verdict, see [[readiness-view]]. The suggestions use the
  pane's `unfolded` ids, and the points' text is coloured by `highlight`, see [[pane-view]]."
  [a unfolded highlight {:keys [ids checks principles running? stopped? latest?] :as r}]
  (let [[title count-words] (points-head r)
        by-id (into {} (map (juxt :id identity)) (:suggestions a))
        pending (filter #(= :pending (:status (talk/suggestion-status a (by-id %)))) ids)]
    [:div {:class "points"}
     [:div {:class "points-head"} [:span title] [:span {:class "fill"}]
      [:span {:class "muted"} (str count-words (when (:via r) (str " · " (:via r))))]]
     (for [id ids
           :let [s (by-id id)]]
       [:div {:class "point"}
        [:div {:class "move"} (str/upper-case (str (:why s)))]
        (markdown-view highlight :div "text" (str (:point s)))
        (suggestion-view a s (contains? unfolded id))])
     (cond
       running? (waiting-view (:recipe r))
       stopped? [:div {:class "muted"} "(stopped)"])
     (when (seq checks)
       (readiness-view checks principles))
     (when (and latest? (not running?) (seq pending))
       [:div {:class "points-foot"}
        (if (:lens r)
          (str "advice and a number, such as advice " (first pending) " · no all · or no and numbers")
          (str "yes all · no all · or by number, such as yes " (str/join " " (take 2 pending))))])]))

(defn- asks-view
  "The entries of the lens with the key `k`, each its name and what it asks of the code.
  They are the entries the prompt lists, see [[bare-edit.spar.lenses/lenses]]."
  [k]
  [:div {:class "asks"}
   (for [{:keys [name asks]} (:asks (lenses/lens k))]
     [:div {:class "ask"} [:span {:class "ask-name"} name] [:span {:class "ask-text"} (str " " asks ".")]])])

(defn- principles-view
  "The design principles as they read at the stage `stage`, then the practices of that stage.
  Each principle shows its name, what it means, and the sign to watch for at that stage,
  from the same data the prompts open with, see [[bare-edit.spar.principles/block]].
  The practices are those of [[bare-edit.spar.lenses/practices]]."
  [stage]
  (let [practices (lenses/practices stage)]
    [:div {:class "asks"}
     (for [{:keys [name means signs]} principles/principles]
       [:div {:class "ask"}
        [:span {:class "ask-name"} name]
        [:span {:class "ask-text"} (str " " means "."
                                        (when-let [sign (get signs stage)] (str " Watch for " sign ".")))]])
     (when (seq practices)
       [:div {:class "muted"} (str "Practices: " (str/join ", " practices) ".")])]))

(defn- lenses-view
  "The lenses, each with what is typed to review through it, then what the lens `k` asks."
  [k]
  [:div {:class "lenses"}
   (for [{:keys [lens word title]} lenses/lenses]
     [:div {:class "lens"}
      (str (if (= lens lenses/default-lens) "review" (str "review " word)) " · " title)])
   [:div {:class "muted"} (str (:title (lenses/lens k)) ":")]
   (asks-view k)])

(defn- row-view
  "The view of the transcript row `r` of the session `a`, with the pane's `unfolded` ids.
  Its text is coloured by `highlight`, see [[pane-view]]."
  [a unfolded highlight {:keys [row] :as r}]
  (case row
    :said  [:div {:class "said"} [:span {:class "prompt"} "> "] (:text r)]
    :reply (if (and (:streaming? r) (nil? (:move r)) (= "" (:text r)))
             (waiting-view :talk)
             [:div {:class "reply"}
              (when-let [move (:move r)]
                [:div {:class "move"} (str/upper-case (name move)) (when (:via r) [:span {:class "via"} (:via r)])])
              (markdown-view highlight :div "text" (:text r)
                             (when (:streaming? r) [:span {:class "cursor"} "▌"])
                             (when (:stopped? r) [:span {:class "muted"} " (stopped)"]))
              (when (and (:follows? r) (empty? (:suggestions r)))
                [:div {:class "follows"} "suggestion follows …"])
              (for [id (:suggestions r)
                    :let [s (talk/suggestion a id)]]
                (suggestion-view a s (contains? unfolded id)))])
    :note  (let [n (:note r)]
             [:div {:class (str "note " (name (notes/tone n)))}
              (when (= :accepted (:kind n)) "✓ ")
              (notes/text n)
              (when (= :request (:kind n))
                (request-view (:last-sent a) (:call n) (contains? unfolded [:request (:call n)])))
              (when (= :unusable (:kind n))
                (let [open? (contains? unfolded [:why (:call n)])]
                  [:div
                   (when open? [:div {:class "detail"} (:problem (talk/reply-of a (:call n)))])
                   [:span {:class "fold" :on-click [:spar/unfold [:why (:call n)]]}
                    (if open? "Show less" "Show why")]]))
              (when (= :reviewing (:kind n))
                (let [open? (contains? unfolded [:asks (:t n)])]
                  [:div
                   (when open? (asks-view (:lens n)))
                   [:span {:class "fold" :on-click [:spar/unfold [:asks (:t n)]]}
                    (if open? "Show less" "Show what each asks")]]))
              (when (= :lenses (:kind n))
                (lenses-view (:lens n)))
              (when (= :principles (:kind n))
                (principles-view (:stage n)))])
    :points (points-view a unfolded highlight r)
    :cut   [:div {:class "cut"} "Turns above this line are no longer sent to the LLM."]))

(def max-rows
  "The most lines the input box grows to before it scrolls."
  5)

(defn input-keys
  "The keys of the input box while the session `a` is open, as bindings, data.
  `Enter` sends the box's text, and `Shift-Enter` adds a line. `Esc` stops a running
  reply, and is bound only while one runs. `↑` in an empty box brings back the last
  message. Each binding is `{:key :event}`, with `:shift?` when the Shift key must be
  down or up, `:empty?` when the box must be empty, and `:value?` when the box's text
  goes with the event, added last. BareEdit's page matches them in the keydown, see
  [[pane-view]]."
  [a]
  (cond-> [{:key "Enter" :shift? false :event [:spar/submit] :value? true}
           {:key "ArrowUp" :empty? true :event [:spar/recall]}]
    (talk/running a) (conj {:key "Escape" :event [:spar/stop]})))

(defn awaiting
  "What the session `a` waits for the developer to answer, as data, or `nil`.
  In this order: the question at exit, `{:kind :exit :count n}` with the number of open
  suggestions; the suggestion of the latest reply, `{:kind :suggestion :id :op :section}`,
  or in code its `:file` in place of `:section`;
  or the open points of the latest review or exit check that has ended,
  `{:kind :points :ids}`, or `{:kind :code-points :ids}` when they are points of a review of
  code, which have no edit. It is what a typed answer would answer now, see
  [[bare-edit.spar.talk/input-context]]."
  [a]
  (let [{:keys [latest exit-question?]} (talk/input-context a)
        pending (talk/pending a)
        points-call (talk/latest-points a)
        open-points (when (and points-call (talk/reply-of a (:id points-call)))
                      (for [{s :suggestion} pending :when (= (:id points-call) (:call s))] (:id s)))]
    (cond
      exit-question?     {:kind :exit :count (count pending)}
      latest             (merge {:kind :suggestion}
                                (select-keys (talk/suggestion a latest)
                                             [:id :op :section :file]))
      (seq open-points)  {:kind (if (every? #(= :point (:op (talk/suggestion a %)))
                                           open-points)
                                   :code-points
                                   :points)
                          :ids (vec open-points)})))

(defn awaiting-text
  "The words of what the pane waits for, `waiting`, see [[awaiting]]."
  [{:keys [kind id op section file ids] n :count}]
  (case kind
    :suggestion (str "#" id " " (op-words op) " " (or section file)
                     (if (= :run op) ": yes to see it, no to skip it" ": type yes or no"))
    :points     (str (count ids) (if (= 1 (count ids)) " point is" " points are")
                     " open: type yes all, no all, or yes and their numbers, such as yes "
                     (str/join " " (take 2 ids)))
    :code-points (str (count ids) (if (= 1 (count ids)) " point is" " points are")
                      " open: type advice and a number for help, such as advice " (first ids)
                      ", or no all to dismiss them")
    :exit       (str n (if (= 1 n) " suggestion is" " suggestions are")
                     " open: type discard to exit anyway, or answer them first")))

(def ^:private placeholders
  "The input box's placeholder, by what the pane waits for, see [[awaiting]]."
  {nil         "Type to talk"
   :suggestion "yes or no, or type to talk"
   :points     "yes all, no all, or yes and numbers"
   :code-points "advice and a number, or no all"
   :exit       "discard, or an answer"})

(defn layout
  "Where BareSpar's value `spar` puts the pane and its bar on the page, as data.
  Returns `{:bar? :open? :position}`. The bar shows while a session is open, the pane
  while a session is open and not minimized, and `:position` is the height it was
  dragged to."
  [{:keys [session pane]}]
  {:bar?     (some? session)
   :open?    (boolean (and session (not (:minimized? pane))))
   :position (:position pane)})

(defn pane-view
  "The pane for BareSpar's value: the transcript, a waiting message, and the input box.
  It reads the session `:session` and, of `:pane`, the draft `:draft` and the folds
  `:unfolded`.
  Right above the input box, a line says what the pane waits for you to answer, see
  [[awaiting]], and the placeholder follows it.
  Its controls are the events they send, data, and BareEdit's page dispatches them. The
  input box sends its text as `[:spar/draft text]`, and its keys are [[input-keys]]. Its
  text is coloured by `highlight`, the editor's highlighter, which takes a text and a
  language and gives `[piece class]` pairs, so the pane needs no function of the editor."
  [{a :session {:keys [draft unfolded]} :pane} highlight]
  (let [waiting (awaiting a)]
    [:div {:class "spar"}
     [:div {:class transcript-class}
      (for [r (transcript a)] (row-view a (or unfolded #{}) highlight r))
      (when-let [queued (:queued a)]
        [:div {:class "said queued"} [:span {:class "prompt"} "> "] queued
         [:span {:class "muted"} "  sends when the reply ends"]])]
     [:div {:class "slot"} (when waiting [:div {:class "awaiting"} (awaiting-text waiting)])]
     [:div {:class "input"}
      [:span {:class "prompt"} ">"]
      [:x-text-area {:class input-class :value (or draft "") :resize "none"
                     :rows (max 1 (min max-rows (count (str/split (or draft "") #"\n" -1))))
                     :placeholder (placeholders (:kind waiting))
                     :on-x-text-area-input {:event [:spar/draft] :value? true}
                     :on-keydown {:keys (input-keys a)}}]]]))

(defn- tokens-text
  "The number of tokens `n` in few characters, such as `940` or `48k`."
  [n]
  (if (< n 1000)
    (str n)
    (str (Math/round (/ n 1000.0)) "k")))

(defn- dollars-text
  "The amount `amount` in dollars, rounded to cents, such as `~$0.41`."
  [amount]
  (let [cents (Math/round (* amount 100.0))
        rest-cents (rem cents 100)]
    (str "~$" (quot cents 100) "." (when (< rest-cents 10) "0") rest-cents)))

(defn cost-text
  "The cost line of the bar for `usage`, the session's usage, and `spent`, what it cost.
  It names the tokens read and written, such as `48k in, 6k out`, and the cost, such as
  `~$0.41`, followed by `(partial)` when some usage had no prices. Every kind of token
  other than `:output` counts as in, see [[bare-edit.spar.talk/input-tokens]].
  Without `spent`, when no reply had prices, it names the tokens only. See
  [[bare-edit.spar.talk/spent]]."
  [usage spent]
  (let [in (talk/input-tokens usage)
        out (get usage :output 0)]
    (str (tokens-text in) " in, " (tokens-text out) " out"
         (when spent
           (str " · " (dollars-text (:dollars spent)) (when (:partial? spent) " (partial)"))))))

(defn bar-view
  "The bar under the pane for BareSpar's value, the same when the pane is open or minimized.
  It reads the session `:session` and whether `:pane` is `:minimized?`.
  On the left the assistant's name, with the level of the current thread for an assistant
  whose chat climbs levels, and the document's path, or the file of the current thread,
  which opens its tab. A spinner shows while a call runs.
  On the right the pending count lists the
  pending suggestions, the cost line says what the session used, see [[cost-text]], and
  the button minimizes or restores the pane. Its controls are the events they send."
  [{a :session {:keys [minimized?]} :pane}]
  (let [n (count (talk/pending a))]
    [:div {:class "spar-bar"}
     [:span {:class "title"}
      (str (get-in assistants/assistants [(:kind a) :title])
           (when (assistants/levels? (:kind a))
             (str " · " (:title (threads/level-info (threads/level a (:id (threads/current a))))))))]
     (when-let [path (or (:path a) (:path (:scope (threads/current a))))]
       [:span {:class "path" :title "Show the file" :on-click [:spar/document]}
        path])
     (when-let [call (talk/running a)]
       [:span {:class "busy"} [:x-spinner {:size "xs" :label "Waiting for the model"}]
        (get-in talk/roles [(:recipe call) :waiting :bar])])
     [:span {:class "fill"}]
     (when (pos? n)
       [:span {:class "pending" :title "List them in the pane"
               :on-click [:spar/do {:control :pending}]}
        (str n " pending")])
     [:span {:class "cost"} (cost-text (talk/usage a) (talk/spent a))]
     [:x-button {:variant "ghost" :size "sm" :title (if minimized? "Restore the pane" "Minimize the pane")
                 :on-click [:spar/minimize]}
      (if minimized? "+" "–")]]))
