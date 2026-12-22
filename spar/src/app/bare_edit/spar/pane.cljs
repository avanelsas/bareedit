(ns bare-edit.spar.pane
  "BareSpar's pane and its bar, as hiccup made from BareSpar's value.
  The pane holds no state: its draft, folds and place are in the value's `:pane`. Its
  controls are the events they send, as data, which BareEdit's page dispatches."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.set :as set]
            [clojure.string :as str]))

;; ── The rows of the transcript ─────────────────────────────────────────

(defn- readiness-of
  "The readiness of the document of the session `a` at its review `review`.
  See [[bare-edit.spar.documents/readiness]]."
  [a review]
  (documents/readiness (assistants/document (:kind a)) (:review/checks review)))

(defn- cut-row
  "The row of the cut line in the session `a`, or `nil` when every turn is still sent."
  [a]
  (let [talk-calls (filter #(= :talk (:call/recipe %)) (:calls a))
        from (:call/from (last talk-calls))]
    (when (and from (not= from (:call/id (first talk-calls))))
      (when-let [turn (first (filter #(and (= :developer (:turn/role %)) (= from (:turn/call %))) (:talk a)))]
        {:row :cut :t (:t turn) :order -1}))))

(defn where-text
  "Where a call to the address `url` went: `local` when its host is this machine, else the host."
  [url]
  (let [host (second (re-find #"^[a-zA-Z][a-zA-Z0-9+.-]*://(\[[^\]]*\]|[^/:?#]+)" (str url)))]
    (if (#{"localhost" "127.0.0.1" "[::1]"} host) "local" host)))

(defn via-text
  "Who answered the call `call` of the assistant `assistant`, as words: model, options, place.
  The options are those of the call's role, see [[bare-edit.spar.talk/call-entry]]. The
  model is the one in `reply`, or the one asked for while it runs. Returns `nil` for a call
  with no provider entry."
  [assistant call reply]
  (when-let [{:keys [model options url]} (talk/call-entry assistant call)]
    (str/join " · " (concat [(or (:reply/model reply) model)] (map (comp str val) (sort-by key options)) [(where-text url)]))))

(defn transcript
  "The rows of the transcript of the session `a`, in order. Each row holds its `:t` and its kind:

  - `{:row :said :text}`, the developer's message
  - `{:row :reply :call :move :text :suggestions :stopped? :via}`, with `:streaming?` and
    `:follows?` while it arrives
  - `{:row :points :call :recipe :scope :lens :about :since :ids :checks :principles
    :running? :stopped? :via :latest?}`, a call that answers with points
  - `{:row :note :note}`, and `{:row :cut}`, the line above which turns are no longer sent"
  [a]
  (let [running (talk/running a)
        stopped? #(:reply/stopped (talk/reply-of a %))
        calls-by-id (into {} (map (juxt :call/id identity)) (:calls a))]
    (sort-by (juxt :t #(:order % 0))
             (concat
              (for [{:turn/keys [role call text move] :keys [t]} (:talk a)]
                (if (= :developer role)
                  {:row :said :t t :text text}
                  {:row :reply :t (get-in calls-by-id [call :t] t) :order 1 :call call :move move :text text
                   :suggestions (talk/move-suggestions a call) :stopped? (boolean (stopped? call))
                   :via (via-text (:kind a) (calls-by-id call) (talk/reply-of a call))}))
              (when (and running (= :talk (:call/recipe running)))
                (let [{:keys [move text follows?]} (get-in a [:scratch (:call/id running)])]
                  [{:row :reply :t (:t running) :order 1 :call (:call/id running) :move move :text (or text "")
                    :suggestions (talk/move-suggestions a (:call/id running))
                    :streaming? true :follows? (boolean follows?) :via (via-text (:kind a) running nil)}]))
              (for [call (:calls a)
                    :when (talk/points? (:call/recipe call))
                    :let [reply (talk/reply-of a (:call/id call))
                          review (talk/review-of a (:call/id call))
                          whole (when (talk/whole? call) review)]
                    :when (not (:reply/error reply))]
                {:row :points :t (:t call) :order 1 :call (:call/id call) :recipe (:call/recipe call)
                 :scope (:call/scope call) :files (:call/files call) :lens (:call/lens call)
                 :about (let [so (:call/scope-of call)]
                          (if (:changes so) "changes since the last commit" (threads/about-text so)))
                 :since (count (filter #(< (get-in calls-by-id [(:review/call %) :t]) (:t call)) (:reviews a)))
                 :ids (talk/points-of a (:call/id call))
                 :checks (when whole (readiness-of a whole))
                 :principles (when whole (principles/scorecard (:review/principles whole)))
                 :running? (nil? reply) :stopped? (boolean (:reply/stopped reply)) :via (via-text (:kind a) call reply)
                 :latest? (= (:call/id call) (:call/id (talk/latest-points a)))})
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
  {:add "Add to" :replace "Replace in" :delete "Delete in" :point "At" :run "Experiment on"})

(def warning-words
  "How an experiment's warning reads, by its keyword, see [[bare-edit.spar.steps/warnings]]."
  {:bang "call a function with side effects (!)" :write "write a file" :read "read a file"
   :network "reach the network" :env "read the environment" :shell "run a program"
   :eval "evaluate code it builds" :delete "delete something" :def "define something"})

(def ^:private answer-words
  "What a suggestion line shows on its right, by its operation and status, where it differs."
  {[:point :pending]  "(advice or no)"
   [:point :stale]    "changed"
   [:run :pending]    "(see it? yes / skip? no)"
   [:run :accepted]   "ran"
   [:run :rejected]   "skipped"})

(def ^:private blind-spot-words
  "What the line of a blind spot shows on its right, by its status, where it differs."
  {:pending "(dismiss or talk)"})

(def ^:private status-words
  {:accepted "accepted" :rejected "rejected" :dismissed "dismissed" :discussed "discussed"
   :stale "stale" :conflicting "conflict" :unplaced "not placed"})

(defn- markdown-view
  "The Markdown text `text`, coloured by `highlight`, in a `tag` of `class`, then `more`."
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
  "The line of the suggestion `s` in the session `a`, with its change under it.
  Its place links to it and, in a file, names its line in the text of the open files
  `open`. Long text is folded unless `unfolded?`. An experiment shows what it finds out,
  and its code only in the [[experiment-dialog]]."
  [a open {:suggestion/keys [id op section path find text why principle] :as s} unfolded?]
  (let [status (:status (talk/suggestion-status a s))
        [old old-cut?] (when (#{:replace :delete} op) (folded-text "old" find unfolded?))
        [new new-cut?] (when (#{:add :replace} op) (folded-text "new" text unfolded?))]
    [:div {:class (str "suggestion " (name status))}
     [:div {:class "suggestion-head"}
      [:span {:class "id" :title "Show it in the document" :on-click [:spar/goto id]}
       (str "#" id)]
      [:span (str (op-words op) " ")
       [:span {:class "place" :title "Show where it is" :on-click [:spar/goto id]}
        (or section (str path (some->> (session/suggestion-line a open s) (str ":"))))]]
      (when principle [:span {:class "principle"} principle])
      [:span {:class "fill"}]
      [:span {:class "answer"} (or (when (talk/blind-spot? s) (blind-spot-words status))
                                   (answer-words [op status])
                                   (if (= :pending status) "(yes/no)" (status-words status)))]]
     old
     new
     (when (= :run op) [:div {:class "why"} why])
     (when (or old-cut? new-cut? unfolded?)
       [:span {:class "fold" :on-click [:spar/unfold id]}
        (if unfolded? "Show less" "Show all")])]))

(defn marks
  "The marks of the open suggestions in the file `path`, from BareSpar's value `spar`.
  See [[bare-edit.spar.session/marks]]."
  [spar path]
  (if-let [a (:session spar)]
    (session/marks a (if (= path (:path a)) :document path))
    []))

(defn experiment-dialog
  "The dialog that shows the whole code of the experiment `id`, before it runs.
  The experiment is a suggestion of the session in BareSpar's value `spar`. `answer` is
  the event its choice is added to: `:run`, or `:cancel`, also on Escape or a click outside."
  [spar id answer]
  (let [{:suggestion/keys [path text why warnings]} (talk/suggestion (:session spar) id)]
    [:x-modal {:open true :label (str "Run experiment #" id) :size "xl" :on-x-modal-dismiss (conj answer :cancel)}
     [:div {:slot "header"} (str "Run experiment #" id)]
     [:p why]
     [:p (str "It runs in a scratch namespace made from " path ", its own in Clojure. "
              "Read it before you run it.")]
     [:x-code {:language "clojure" :line-numbers true :wrap true :code (str text)}]
     (when (seq warnings)
       [:p {:class "warnings"} (str "It may " (str/join ", " (map warning-words warnings)) ".")])
     [:p {:class "muted"} "It runs with your rights on this machine. Its result goes to the model with your next message."]
     [:div {:slot "footer" :class "actions"}
      [:x-button {:variant "secondary" :on-click (conj answer :cancel)} "Cancel"]
      [:x-button {:variant "primary" :on-click (conj answer :run)} "Run"]]]))

(defn- request-view
  "The request body of the call `call`, as indented JSON, from `last-sent`, `{:call :body}`.
  It is folded unless `unfolded?`. Only the latest request is kept."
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
      :blind-spots ["BLIND SPOTS" (if (zero? n) "none worth naming" (str n (if (= 1 n) " blind spot" " blind spots")))]
      :what-next  ["WHAT NEXT" (if (zero? n) "no step to mark done" "a step to mark done")]
      [(str "REVIEW · " (if (= :changes scope) (str "changes since review " since) "whole document"))
       (str n (if (= 1 n) " point" " points"))])))

(defn verdict-text
  "The verdict over the readiness `checks` and the principles' `scores`, as a sentence.
  A check that does not hold and a principle with a concern are open. One bent on purpose is not."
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
  {:holds "✓ " :bent "◇ " :concern "○ "})

(defn- readiness-view
  "The readiness `checks` and the principles' `scores` of a review, then its verdict."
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

(def ^:private progress-marks
  {:filled "✓" :not-needed "–" :empty "○"})

(defn progress
  "The map of the document `text` of the session `a`, as `{:sections :checks}`, or `nil`.
  `:sections` is [[bare-edit.spar.documents/progress]], and `:checks` is `{:held :all}`,
  the counts of the readiness checks at the latest review of the whole document, or `nil`
  before one. It is `nil` for an assistant without a document, or a `text` with none of
  its sections."
  [a text]
  (when-let [kind (assistants/document (:kind a))]
    (let [sections (documents/progress kind text)]
      (when (seq sections)
        {:sections sections
         :checks   (when-let [review (talk/latest-whole-review a)]
                     (let [checks (readiness-of a review)]
                       {:held (count (filter :holds checks)) :all (count checks)}))}))))

(defn- progress-view
  "The line that shows the `progress` of a document, see [[progress]]."
  [{:keys [sections checks]}]
  [:div {:class "progress"}
   (for [{:section/keys [heading state]} sections]
     [:span {:class (str "section section-" (name state))} (str (progress-marks state) " " heading)])
   (when-let [{:keys [held all]} checks]
     [:span {:class "checks" :title "The readiness checks that held at the last review"}
      (str held "/" all " checks")])])

(defn points-view
  "The view of the points row `r` of the session `a`: its header, its points, and its answers.
  `open` are the open files, `unfolded` the pane's open folds, and `highlight` colours the
  points' text."
  [a open unfolded highlight {:keys [ids checks principles running? stopped? latest?] :as r}]
  (let [[title count-words] (points-head r)
        by-id (into {} (map (juxt :suggestion/id identity)) (:suggestions a))
        pending (filter #(= :pending (:status (talk/suggestion-status a (by-id %)))) ids)]
    [:div {:class "points"}
     [:div {:class "points-head"} [:span title] [:span {:class "fill"}]
      [:span {:class "muted"} (str count-words (when (:via r) (str " · " (:via r))))]]
     (for [id ids
           :let [s (by-id id)]]
       [:div {:class "point"}
        [:div {:class "move"} (str/upper-case (str (:suggestion/why s)))]
        (markdown-view highlight :div "text" (str (:suggestion/point s)))
        (suggestion-view a open s (contains? unfolded id))])
     (cond
       running? (waiting-view (:recipe r))
       stopped? [:div {:class "muted"} "(stopped)"])
     (when (seq checks)
       (readiness-view checks principles))
     (when (and latest? (not running?) (seq pending))
       [:div {:class "points-foot"}
        (cond
          (:lens r)
          (str "advice and a number, such as advice " (first pending) " · no all · or no and numbers")
          (= :blind-spots (:recipe r))
          (str "dismiss all · dismiss and numbers, such as dismiss " (first pending)
               " · or talk and a number, such as talk " (first pending)
               " or talk " (first pending) ": your answer")
          :else
          (str "yes all · no all · or by number, such as yes " (str/join " " (take 2 pending))))])]))

(defn- asks-view
  "The entries of the lens `k`, each its name and what it asks of the code."
  [k]
  [:div {:class "asks"}
   (for [{:keys [name asks]} (:asks (lenses/lens k))]
     [:div {:class "ask"} [:span {:class "ask-name"} name] [:span {:class "ask-text"} (str " " asks ".")]])])

(defn- principles-view
  "The design principles as they read at the stage `stage`, then the practices of that stage."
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
  "The lenses, each with what is typed to choose it, then what the lens `k` asks."
  [k]
  [:div {:class "lenses"}
   (for [{:keys [lens word title]} lenses/lenses]
     [:div {:class "lens"}
      (str (if (= lens lenses/default-lens) "review" (str "review " word)) " · " title)])
   [:div {:class "muted"} (str (:title (lenses/lens k)) ":")]
   (asks-view k)])

(defn- row-view
  "The view of the transcript row `r` of the session `a`, with the pane's `unfolded` folds.
  `open` are the open files, and `highlight` colours its text."
  [a open unfolded highlight {:keys [row] :as r}]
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
                (suggestion-view a open s (contains? unfolded id)))])
    :note  (let [n (:note r)]
             [:div {:class (str "note " (name (notes/tone n)))}
              (when (= :accepted (:kind n)) "✓ ")
              (notes/text n)
              (when (= :request (:kind n))
                (request-view (:last-sent a) (:call n) (contains? unfolded [:request (:call n)])))
              (when (= :unusable (:kind n))
                (let [open? (contains? unfolded [:why (:call n)])]
                  [:div
                   (when open? [:div {:class "detail"} (:reply/problem (talk/reply-of a (:call n)))])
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
    :points (points-view a open unfolded highlight r)
    :cut   [:div {:class "cut"} "Turns above this line are no longer sent to the LLM."]))

(def max-rows
  "The most lines the input box grows to before it scrolls."
  5)

(defn input-keys
  "The keys of the input box while the session `a` is open, as bindings.
  `Enter` sends, `↑` in an empty box recalls, and `Esc` stops a running reply. Each binding
  is as [[bare-edit.handlers]] reads it."
  [a]
  (cond-> [{:key "Enter" :shift? false :event [:spar/submit] :value? true}
           {:key "ArrowUp" :empty? true :event [:spar/recall]}]
    (talk/running a) (conj {:key "Escape" :event [:spar/stop]})))

(def ^:private awaited-keys
  "The keys of the suggestion the pane waits for an answer to, each with its key there."
  {:suggestion/id :id :suggestion/op :op :suggestion/section :section :suggestion/path :file})

(defn awaiting
  "What the session `a` waits for the developer to answer, or `nil`.
  In this order: `{:kind :exit :count n}`, the question at exit, `{:kind :suggestion :id
  :op :section :file}`, the latest reply's suggestion, or `{:kind :points :ids}`, or
  `:code-points`, the open points of the latest review or exit check, or `:blind-spots`,
  every open blind spot when the latest call with points looked for them."
  [a]
  (let [{:keys [latest exit-question?]} (talk/input-context a)
        pending (talk/pending a)
        points-call (talk/latest-points a)
        open-blind-spots (talk/open-blind-spots a)
        open-points (when (and points-call (talk/reply-of a (:call/id points-call)))
                      (for [{s :suggestion} pending :when (= (:call/id points-call) (:suggestion/call s))] (:suggestion/id s)))]
    (cond
      exit-question?     {:kind :exit :count (count pending)}
      (and (nil? latest) (= :blind-spots (:call/recipe points-call)) (seq open-blind-spots))
      {:kind :blind-spots :ids (mapv :suggestion/id open-blind-spots)}
      latest             (let [s (talk/suggestion a latest)]
                           (assoc (set/rename-keys (select-keys s (keys awaited-keys)) awaited-keys)
                                  :kind :suggestion))
      (seq open-points)  {:kind (if (every? #(= :point (:suggestion/op (talk/suggestion a %)))
                                           open-points)
                                   :code-points
                                   :points)
                          :ids (vec open-points)})))

(defn awaiting-text
  "The words of what the pane waits for, as [[awaiting]] gives it."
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
    :blind-spots (str (count ids) (if (= 1 (count ids)) " blind spot is" " blind spots are")
                      " open: type dismiss all, dismiss and numbers, or talk and a number, such as talk "
                      (first ids) " or talk " (first ids) ": your answer")
    :exit       (str n (if (= 1 n) " suggestion is" " suggestions are")
                     " open: type discard to exit anyway, or answer them first")))

(def ^:private placeholders
  "The input box's placeholder, by the kind of what the pane waits for."
  {nil         "Type to talk"
   :suggestion "yes or no, or type to talk"
   :points     "yes all, no all, or yes and numbers"
   :code-points "advice and a number, or no all"
   :blind-spots "dismiss all, dismiss and numbers, or talk and a number"
   :exit       "discard, or an answer"})

(defn layout
  "Where BareSpar's value puts the pane and its bar, as `{:bar? :open? :position}`.
  It reads the `:session` and the `:pane`."
  [{:keys [session pane]}]
  {:bar?     (some? session)
   :open?    (boolean (and session (not (:minimized? pane))))
   :position (:position pane)})

(defn pane-view
  "The pane for BareSpar's value: the transcript, what it waits for, and the input box.
  Above them is the [[progress]] of the document. It reads the `:session` and the
  `:pane`'s `:draft` and `:unfolded`. `open` are the open files as the editor holds them,
  `{path {:text}}`. `highlight` takes a text and a language and gives `[piece class]` pairs."
  [{a :session {:keys [draft unfolded]} :pane} open highlight]
  (let [waiting (awaiting a)
        document (when a (session/text-in a open :document))]
    [:div {:class "spar"}
     [:div {:class "slot"} (some-> (progress a document) progress-view)]
     [:div {:class transcript-class}
      (for [r (transcript a)] (row-view a open (or unfolded #{}) highlight r))
      (when-let [queued (seq (:queued a))]
        [:div {:class "said queued"} [:span {:class "prompt"} "> "] (talk/messages-text queued)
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
  "The cost line for the session's `usage` and what it cost, `spent`.
  It reads such as `48k in, 6k out · ~$0.41`, or names the tokens only without `spent`."
  [usage spent]
  (let [in (talk/input-tokens usage)
        out (get usage :output 0)]
    (str (tokens-text in) " in, " (tokens-text out) " out"
         (when spent
           (str " · " (dollars-text (:dollars spent)) (when (:partial? spent) " (partial)"))))))

(defn bar-view
  "The bar under the pane for BareSpar's value, open or minimized.
  It names the assistant, its level and its file, shows a running call, the pending count
  and the cost, and minimizes or restores the pane. It reads the `:session` and the `:pane`."
  [{a :session {:keys [minimized?]} :pane}]
  (let [n (count (talk/pending a))]
    [:div {:class "spar-bar"}
     [:span {:class "title"}
      (str (get-in assistants/assistants [(:kind a) :title])
           (when (assistants/levels? (:kind a))
             (str " · " (:title (threads/level-info (threads/current-level a))))))]
     (when-let [path (or (:path a) (:path (:thread/scope (threads/current a))))]
       [:span {:class "path" :title "Show the file" :on-click [:spar/document]}
        path])
     (when-let [call (talk/running a)]
       [:span {:class "busy"} [:x-spinner {:size "xs" :label "Waiting for the model"}]
        (get-in talk/roles [(:call/recipe call) :waiting :bar])])
     [:span {:class "fill"}]
     (when (pos? n)
       [:span {:class "pending" :title "List them in the pane"
               :on-click [:spar/do {:control :pending}]}
        (str n " pending")])
     [:span {:class "cost"} (cost-text (talk/usage a) (talk/spent a))]
     [:x-button {:variant "ghost" :size "sm" :title (if minimized? "Restore the pane" "Minimize the pane")
                 :on-click [:spar/minimize]}
      (if minimized? "+" "–")]]))
