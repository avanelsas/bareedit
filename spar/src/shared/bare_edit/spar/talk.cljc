(ns bare-edit.spar.talk
  "What follows from the facts of a session, as pure functions.
  A session is one map of facts, each added once, never changed, and holding `:t`, its
  place in the session. A session starts as [[empty-session]]. Its lists:

  - `:changes`, see [[bare-edit.spar.anchors]], and `:reads`, `{:t :read/op :read/path}`, where
    `:read/op` is `:read`, `:forget`, or `:callers` with no path
  - `:talk`, the turns, `{:t :turn/role :turn/call :turn/text}`, with `:turn/move` for the
    assistant, and `:turn/scope` for the developer in a session about code
  - `:notes`, `{:t :kind}` and the values the kind names, with plain keys: a note is a
    message to the developer, and its keys are the arguments of its sentence in
    [[bare-edit.spar.notes/text]], as an event's are
  - `:calls`, `{:t :call/id :call/recipe :call/version :call/document :call/files :call/from
    :call/provider}`, where `:call/from` is the first talk call whose turns it sent, and the
    keys its kind adds, such as a review's `:call/scope`
  - `:replies`, `{:t :reply/call :reply/asked :reply/answered :reply/model :reply/usage
    :reply/stop-reason :reply/stopped}`, with `:reply/problem` when it could not be used, or
    `{:t :reply/call :reply/error}` for a failed call
  - `:suggestions`, `{:t :suggestion/id :suggestion/call :suggestion/source :suggestion/op
    :suggestion/path :suggestion/version :suggestion/at}`, with the keys of what was suggested,
    such as `:suggestion/section`, `:suggestion/find` and `:suggestion/text`, and no
    `:suggestion/at` when it could not be placed
  - `:decisions`, `{:t :decision/suggestion :decision/answer :decision/version}`, and `:lost`,
    `{:t :lost/suggestion :lost/version}` for a suggestion whose file changed on disk
  - `:reviews`, `{:t :review/call :review/checks :review/principles}`, where the checks and
    principles are as the model gave them
  - `:runs`, `{:t :run/suggestion :run/ns :run/path :run/repl :run/thread}`, an experiment
    that runs, and `:evaluations`, see [[evaluation]]
  - `:threads` and `:levels`, see [[bare-edit.spar.threads]]

  The running call, the cut, the files read, the usage and the latest review are computed,
  never stored."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.protocol :as sp]
            [clojure.set :as set]
            [clojure.string :as str]))

(def empty-session
  "A session with no facts yet, each of its lists empty."
  {:changes [] :reads [] :talk [] :notes [] :calls [] :replies []
   :suggestions [] :decisions [] :reviews [] :threads [] :levels [] :lost [] :evaluations [] :runs []})

(def ^:private fact-keys
  (vec (keys empty-session)))

(defn next-t
  "The `:t` of the next fact in `session`: the number of facts recorded so far."
  [session]
  (reduce + (map #(count (get session %)) fact-keys)))

(defn version
  "The version of `session`: that of its latest change to any file, or 0."
  [session]
  (or (:change/version (peek (:changes session))) 0))

(defn next-version
  "The version the next change in `session` makes, one after [[version]]."
  [session]
  (inc (version session)))

(def ^:private changes-by-file
  "The changes of a session grouped by file, kept for each list of changes."
  #?(:cljs (js/WeakMap.) :clj (java.util.WeakHashMap.)))

(def result-limit
  "How many characters of a result's value, output and error are sent, each at most."
  4000)

(defn cut
  "The text `text`, cut to [[result-limit]] characters, with a mark where it was cut."
  [text]
  (let [t (str text)]
    (if (> (count t) result-limit)
      (str (subs t 0 result-limit) " … (cut)")
      t)))

(def ^:private evaluated-keys
  "The keys of the editor's evaluation that an evaluation fact keeps, each with its key there."
  {:repl :evaluation/repl :path :evaluation/path :text-hash :evaluation/text-hash
   :form :evaluation/form :status :evaluation/status :value :evaluation/value
   :out :evaluation/out :err :evaluation/err :message :evaluation/message})

(defn evaluation
  "The evaluation fact of the editor's evaluation `e`, in the thread `thread-id`, from `source`.
  `e` is `{:repl :path :text-hash :form :status :value :out :err :message}`, and `source` is
  `:experiment` or `:sent`. Its value, out and err are [[cut]]."
  [e thread-id source]
  (let [fact (set/rename-keys (select-keys e (keys evaluated-keys)) evaluated-keys)]
    (-> (reduce (fn [fact k] (cond-> fact (some? (get fact k)) (update k cut)))
                fact
                [:evaluation/value :evaluation/out :evaluation/err])
        (assoc :evaluation/thread thread-id :evaluation/source source))))

(defn changes-of
  "The changes of the file `file` in `session`, in order.
  The session's document is `:document`."
  [session file]
  (let [changes (:changes session)
        by-file (or (.get ^java.util.Map changes-by-file changes)
                    (let [g (group-by :change/path changes)]
                      #?(:cljs (.set changes-by-file changes g)
                         :clj  (.put ^java.util.Map changes-by-file changes g))
                      g))]
    (or (get by-file file) [])))

(defn call-entry
  "The provider entry the call `call` of the assistant `assistant` went to, as its role used it.
  See [[bare-edit.spar.protocol/for-role]]. Returns `nil` for a call with no provider entry."
  [assistant call]
  (some-> (:call/provider call) (sp/for-role assistant (:call/recipe call))))

(defn reply-of
  "The reply of the call with the id `call-id` in `session`, or `nil` while it runs.
  A failed call has a reply with `:reply/error`."
  [session call-id]
  (first (filter #(= call-id (:reply/call %)) (:replies session))))

(defn call-of
  "The call with the id `call-id` in `session`, or `nil` when there is none."
  [session call-id]
  (first (filter #(= call-id (:call/id %)) (:calls session))))

(defn failed-reply
  "The reply to the call `call` that failed with `message`, the fact that ends it."
  [call message]
  {:reply/call (:call/id call) :reply/error message})

(defn running
  "The call in `session` that has no reply yet, or `nil`."
  [session]
  (let [call (last (:calls session))]
    (when (and call (nil? (reply-of session (:call/id call))))
      call)))

(defn files-now
  "The paths the model reads now, from the `:read` and `:forget` facts in `reads`, by latest read."
  [reads]
  (reduce (fn [paths {:read/keys [op path]}]
            (cond-> (filterv #(not= path %) paths)
              (= op :read) (conj path)))
          []
          reads))

(defn callers-asked?
  "Whether `callers` was typed in `session` since its last talk call."
  [session]
  (let [since (or (:t (last (filter #(= :talk (:call/recipe %)) (:calls session)))) -1)]
    (boolean (some #(and (= :callers (:read/op %)) (> (:t %) since)) (:reads session)))))

(defn latest-review
  "The latest review in `session`, or `nil`."
  [session]
  (last (:reviews session)))

(defn whole?
  "Whether the review call `call` reviewed the whole document, not only its changes."
  [call]
  (not= :changes (:call/scope call)))

(defn latest-whole-review
  "The latest review in `session` of the whole document, see [[whole?]], or `nil`."
  [session]
  (last (filter #(whole? (call-of session (:review/call %))) (:reviews session))))

(defn review-of
  "The review that the call `call-id` made in `session`, or `nil`."
  [session call-id]
  (first (filter #(= call-id (:review/call %)) (:reviews session))))

(defn points-of
  "The ids of the suggestions that the call `call-id` made in `session`, in order."
  [session call-id]
  (vec (for [s (:suggestions session) :when (= call-id (:suggestion/call s))] (:suggestion/id s))))

(def roles
  "What each role of a call is, by role.
  `:sends-talk?` says whether its calls send the earlier talk, `:cache-turns?` whether the
  next call goes on from its turns, so they are cached, `:source` is the source of
  its suggestions, `:points?` whether it answers with points, and `:waiting` the words
  that say it runs, in the `:pane` and the `:bar`."
  {:talk       {:sends-talk? true  :cache-turns? true :source :move :points? false
                :waiting {:pane "Thinking …"                        :bar "thinking"}}
   :review     {:sends-talk? false :source :review     :points? true
                :waiting {:pane "Reviewing …"                       :bar "reviewing"}}
   :exit-check {:sends-talk? true  :source :exit-check :points? true
                :waiting {:pane "Checking the chat before you go …" :bar "checking"}}
   :skeleton   {:sends-talk? false :source :skeleton   :points? true
                :waiting {:pane "Reading the files …"               :bar "reading"}}
   :blind-spots {:sends-talk? false :source :blind-spots :points? true
                 :waiting {:pane "Looking for blind spots …"        :bar "looking"}}
   :review-changes {:sends-talk? false :source :review :points? true
                    :waiting {:pane "Reviewing the changes …"       :bar "reviewing"}}
   :what-next  {:sends-talk? false :source :what-next :points? true
                :waiting {:pane "Checking the plan …"               :bar "checking"}}})

(defn points?
  "Whether a call of the role `role` answers with points, see [[roles]]."
  [role]
  (get-in roles [role :points?] false))

(defn latest-points
  "The latest call in `session` that answers with points and did not fail, or `nil`."
  [session]
  (last (filter #(and (points? (:call/recipe %))
                      (not (:reply/error (reply-of session (:call/id %)))))
                (:calls session))))

;; ── Suggestions ────────────────────────────────────────────────────────

(defn next-suggestion-id
  "The id of the next suggestion in `session`, one after the number made so far."
  [session]
  (inc (count (:suggestions session))))

(defn move-suggestions
  "The ids of the suggestions that the move of the call `call-id` made in `session`, in order."
  [session call-id]
  (vec (for [s (:suggestions session)
             :when (and (= call-id (:suggestion/call s)) (= :move (:suggestion/source s)))]
         (:suggestion/id s))))

(def answers
  "The answers a decision can hold.
  A blind spot is `:dismissed`, or `:discussed` in the talk, and a point of a review of code
  is `:dismissed`."
  #{:accepted :rejected :dismissed :discussed})

(defn declined
  "The answer that `no` gives the suggestion `s`.
  A point of a review of code has no edit to reject, so it is `:dismissed`, and any other
  suggestion is `:rejected`."
  [s]
  (if (= :point (:suggestion/op s)) :dismissed :rejected))

(defn decision
  "The decision `answer`, one of [[answers]], on the suggestion `id`, at the `version`."
  [id answer version]
  {:decision/suggestion id :decision/answer answer :decision/version version})

(defn decision-of
  "The latest decision on the suggestion with the id `id` in `session`, or `nil`."
  [session id]
  (last (filter #(= id (:decision/suggestion %)) (:decisions session))))

(def ^:private anchors-seen
  "The last anchor found for each suggestion, as `[n last-change answer]`.
  `n` is the number of changes it followed, and `last-change` the last of them."
  #?(:cljs (js/WeakMap.) :clj (java.util.WeakHashMap.)))

(defn anchor-of
  "Where the suggestion `s` is in its file now, in `session`.
  It is what [[bare-edit.spar.anchors/anchor-now]] gives, following only new changes."
  [session s]
  (let [changes (changes-of session (:suggestion/path s))
        n (count changes)
        [seen-n seen-last answer] (.get ^java.util.Map anchors-seen s)
        known? (and seen-n (pos? seen-n) (<= seen-n n) (identical? seen-last (nth changes (dec seen-n))))
        answer (cond
                 (nil? (:suggestion/at s)) {:unplaced true}
                 known?         (anchors/follow-changes answer (anchors/changes-after s (subvec changes seen-n)))
                 :else          (anchors/anchor-now s changes))]
    (when (pos? n)
      #?(:cljs (.set anchors-seen s [n (peek changes) answer])
         :clj  (.put ^java.util.Map anchors-seen s [n (peek changes) answer])))
    answer))

(defn suggestion-status
  "The status of the suggestion `s` in `session`, see [[bare-edit.spar.anchors/status-at]].
  A suggestion in `:lost` is `{:status :stale :lost l}`, with its lost fact, an experiment
  is pending until it is answered, and a blind spot that a waiting message talks about is
  `:discussed` already."
  [session s]
  (let [id (:suggestion/id s)
        earlier (filter #(and (= (:suggestion/call s) (:suggestion/call %)) (< (:t %) (:t s)))
                        (:suggestions session))
        decision (decision-of session id)
        lost (first (filter #(= id (:lost/suggestion %)) (:lost session)))]
    (cond
      (= :run (:suggestion/op s)) (if decision {:status (:decision/answer decision)} {:status :pending})
      (and (not decision) (some #(= id (:message/blind-spot %)) (:queued session))) {:status :discussed}
      (and lost (not decision)) {:status :stale :lost lost}
      :else                 (anchors/status-at s decision (when-not decision (anchor-of session s)) earlier))))

(defn pending
  "The pending suggestions of `session`, each as `{:suggestion s :range r}`.
  `r` is where it is now."
  [session]
  (for [s (:suggestions session)
        :let [st (suggestion-status session s)]
        :when (= :pending (:status st))]
    {:suggestion s :range (:range st)}))

(defn messages-text
  "The `:message/text` of each of `messages`, as the one text the model reads."
  [messages]
  (str/join "\n\n" (map :message/text messages)))

(defn blind-spot?
  "Whether the suggestion `s` is a blind spot, made by Find blind spots."
  [s]
  (= :blind-spots (:suggestion/source s)))

(defn open-blind-spots
  "The blind spots of `session` that are still pending, as suggestions, in order."
  [session]
  (for [{s :suggestion} (pending session)
        :when (blind-spot? s)]
    s))

(defn- latest-assistant
  [session]
  (last (filter #(= :assistant (:turn/role %)) (:talk session))))

(defn suggestion
  "The suggestion with the id `id` in `session`, or `nil`."
  [session id]
  (first (filter #(= id (:suggestion/id %)) (:suggestions session))))

(defn- latest-suggestion
  "The suggestion made by the latest reply in `session`, or `nil` when it made none."
  [session]
  (some->> (latest-assistant session) :turn/call (move-suggestions session) first (suggestion session)))

(defn latest-pending
  "The id of the pending suggestion made by the latest reply in `session`, or `nil`."
  [session]
  (when-let [s (latest-suggestion session)]
    (when (= :pending (:status (suggestion-status session s)))
      (:suggestion/id s))))

(defn- exit-question-open?
  "Whether the question at exit in `session` is open: asked, and no message sent since."
  [session]
  (let [latest (fn [facts] (last (sort-by :t facts)))
        asked (latest (filter #(= :exit-question (:kind %)) (:notes session)))
        said (latest (filter #(= :developer (:turn/role %)) (:talk session)))]
    (boolean (and asked (or (nil? said) (> (:t asked) (:t said)))))))

(defn input-context
  "The moment of `session`, as [[bare-edit.spar.input/interpret]] takes it."
  [session]
  {:latest (latest-pending session)
   :exit-question? (exit-question-open? session)})

(def step-back-moves
  "The moves that step back from the detail to the whole document."
  #{:reflect :next-step})

(def step-back-after
  "How many replies in a row may go without a move of [[step-back-moves]]."
  4)

(defn pace
  "The number of assistant replies in `session` since its latest move of [[step-back-moves]].
  It is `nil` until there are [[step-back-after]] of them, when the next reply must step back."
  [session]
  (let [n (->> (:talk session)
               (filter #(= :assistant (:turn/role %)))
               reverse
               (take-while #(not (contains? step-back-moves (:turn/move %))))
               count)]
    (when (>= n step-back-after) n)))

(defn last-result
  "What became of the suggestion of the latest reply in `session`, as `{:id :status}`, or `nil`."
  [session]
  (when-let [s (latest-suggestion session)]
    {:id (:suggestion/id s) :status (:status (suggestion-status session s))}))

(defn- stale-by
  "Who made the stale status `st` stale: its change's `:change/by`, or `:disk` when lost."
  [st]
  (if (:lost st) :disk (:change/by (:change st))))

(defn why-not-pending
  "The keys that say why the status `st` is not pending, as a `:not-answered` note takes them.
  They are `{:by}` when it is stale, `{:with}` when it conflicts, and none otherwise."
  [st]
  (case (:status st)
    :stale       {:by (stale-by st)}
    :conflicting (select-keys st [:with])
    {}))

;; ── The talk sent to the model ─────────────────────────────────────────

(defn usable?
  "Whether the reply `reply` can be used: it is there, did not fail, and has no `:reply/problem`."
  [reply]
  (and (some? reply) (nil? (:reply/error reply)) (nil? (:reply/problem reply))))

(defn talk-calls
  "The talk calls in `session` whose reply is [[usable?]], in order."
  [session]
  (filter (fn [call]
            (and (= :talk (:call/recipe call)) (usable? (reply-of session (:call/id call)))))
          (:calls session)))

(defn- index-of
  "The index in `calls` of the call `id`, or 0 when it is not there."
  [calls id]
  (or (first (keep-indexed #(when (= id (:call/id %2)) %1) calls)) 0))

(defn input-tokens
  "All input tokens of `usage`: every kind of token other than `:output`."
  [usage]
  (reduce + (vals (dissoc usage :output))))

(defn next-from
  "The cut for the new talk call `id` in `session`: the first talk call whose turns it sends.
  It is `id` with no earlier call. It stays while the last call's input was at most
  `talk-limit` tokens, and else moves on by the share `talk-drop` of the calls after it, at
  least one, keeping the last. Both come from the provider entry the call goes to."
  [session {:keys [talk-limit talk-drop]} id]
  (let [calls (vec (talk-calls session))
        last-call (peek calls)]
    (if-not last-call
      id
      (let [k (count calls)
            from (index-of calls (:call/from last-call))]
        (:call/id (nth calls (if (<= (input-tokens (:reply/usage (reply-of session (:call/id last-call)))) talk-limit)
                          from
                          (min (dec k) (+ from (max 1 (int (* talk-drop (- k from)))))))))))))

(defn same-past?
  "Whether a reply's past is the same in a request: the same system prompt and first call.
  `made` is `{:prompt :from}` of the call that made the reply, and `request` the same of
  the new request."
  [made request]
  (and (= (:prompt made) (:prompt request))
       (= (:from made) (:from request))))

(defn same-model?
  "Whether a reply's provider data was made by the model a request asks for.
  `made` and `request` each hold a `:provider` name and a `:model`. A reply whose model is
  not known never matches."
  [made request]
  (and (= (:provider made) (:provider request))
       (some? (:model made))
       (= (:model made) (:model request))))

(defn finished?
  "Whether the reply `reply` ended by itself, not stopped and not cut off at the limit."
  [reply]
  (and (not (:reply/stopped reply))
       (not= :limit (:reply/stop-reason reply))))

(defn earlier-turns
  "The earlier turns of a request in `session`, as they were sent and returned.
  `request` is `{:prompt :from :provider :model}`, and `prompt-of` gives a recipe's system
  prompt. Each talk call from `:from` on gives its reply's `:reply/asked` and `:reply/answered`. The
  provider data is kept only when the reply [[finished?]], with [[same-past?]] and
  [[same-model?]]. An answer with no provider data and no text, such as that of a call
  stopped before it wrote, is left out, because an API refuses an empty turn."
  [session request prompt-of]
  (mapcat (fn [call]
            (let [reply (reply-of session (:call/id call))
                  made {:prompt   (prompt-of (:call/recipe call)) :from (:call/from call)
                        :provider (get-in call [:call/provider :name]) :model (:reply/model reply)}
                  keep? (and (finished? reply) (same-past? made request) (same-model? made request))
                  answered (cond-> (:reply/answered reply)
                             (not keep?) (dissoc :provider-data))]
              (if (and (nil? (:provider-data answered)) (str/blank? (:text answered)))
                [(:reply/asked reply)]
                [(:reply/asked reply) answered])))
          (drop-while #(not= (:from request) (:call/id %)) (talk-calls session))))

;; ── Usage and cost ─────────────────────────────────────────────────────

(defn usage
  "The usage of `session`, the sum of every reply's: each kind of token to its count."
  [session]
  (apply merge-with + {} (map :reply/usage (:replies session))))

(defn cost
  "The cost in dollars of `usage` at `prices`, or `nil` without prices.
  `prices` maps kinds of token to dollars per million tokens."
  [usage prices]
  (when prices
    (/ (reduce + (map (fn [[kind n]] (* n (get prices kind 0))) usage))
       1e6)))

(defn prices-for
  "The prices among `prices`, by model, of the model `model` that answered, or `nil`.
  `asked` is the model the call asked for. A dated snapshot of it, such as
  `gpt-5-2025-08-07` for `gpt-5`, has its prices. Any other model has none."
  [prices asked model]
  (or (get prices model)
      (when (some-> model (str/starts-with? (str asked "-")))
        (get prices asked))))

(defn priced
  "The cost of `usage` at `prices`, as `{:dollars :partial?}`, see [[cost]].
  `:partial?` says some of its tokens had no price, or that there were no `prices`."
  [usage prices]
  {:dollars  (cost usage prices)
   :partial? (boolean (or (nil? prices)
                          (some (fn [[kind n]] (and (pos? n) (not (contains? prices kind)))) usage)))})

(defn total
  "The sum of the costs `costs`, each as [[priced]] gives it, or `nil` when none has prices."
  [costs]
  (when (some :dollars costs)
    {:dollars  (reduce + (keep :dollars costs))
     :partial? (boolean (some :partial? costs))}))

(defn spent
  "What `session` cost, as `{:dollars :partial?}`, or `nil` when no reply has prices.
  `:partial?` says some usage had no prices."
  [session]
  (let [calls (into {} (map (juxt :call/id identity)) (:calls session))]
    (total (for [{:reply/keys [call model usage]} (:replies session)
                 :when (seq usage)]
             (priced usage (when-let [entry (some->> (get calls call) (call-entry (:kind session)))]
                             (prices-for (:prices entry) (:model entry) model)))))))

;; ── Exit ───────────────────────────────────────────────────────────────

(defn exit-outcome
  "What ending `session` needs after the exit check: `:close`, `:wait`, or `{:pending n :new k}`.
  It waits while a message of the developer waits to be sent, and else asks when `n`
  suggestions are pending, `k` of them from the latest exit check."
  [session]
  (let [ps (map :suggestion (pending session))
        exit-check? #(= :exit-check (:suggestion/source %))
        checks (filter exit-check? (:suggestions session))
        latest (when (seq checks) (apply max (map :suggestion/call checks)))]
    (cond
      (seq (:queued session)) :wait
      (empty? ps)             :close
      :else                   {:pending (count ps)
                               :new (count (filter #(and (exit-check? %) (= latest (:suggestion/call %))) ps))})))
