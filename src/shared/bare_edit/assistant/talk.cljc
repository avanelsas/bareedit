(ns bare-edit.assistant.talk
  "What follows from the facts of an exploration session, as pure functions.
  The session is one map of facts that are added once and never changed:

  - `:changes`, the changes to the document, see [[bare-edit.assistant.anchors]]
  - `:reads`, `{:t :op :path}` for each `read` and `forget` of a file
  - `:talk`, the turns: `{:t :role :call :text}` for the developer, and
    `{:t :role :call :move :text :suggestion}` for the assistant
  - `:notes`, `{:t :text :kind}` for each line the editor writes in the pane
  - `:calls`, `{:t :id :recipe :version :document :files :from}` for each call to the
    model, with `:from` the id of the first talk call whose turns it sent, its own id
    when it sent no earlier one
  - `:replies`, one for each call that ended: `{:t :call :asked :answered :model :usage
    :stop-reason :stopped}`, with `:asked` the newest turn as the server sent it,
    `{:role :user :texts}`, and `:answered` the reply, `{:role :assistant :text
    :provider-data}`, both in the shape a request sends them, with `:provider-data`
    what only the server reads, such as the content blocks exactly as returned. `:model`
    is the model that answered, when the provider names it. `:usage` maps each kind of
    token to its count. It holds `:problem` when the reply could not be used.
    `:stop-reason` is `:end`, `:limit` or `nil`, and `:stopped` says the developer stopped
    the call. A call that failed has `{:t :call :error}` only
  - `:suggestions`, the suggestions in the order they arrived
  - `:decisions`, `{:t :suggestion :decision :version}` for each accept or reject
  - `:reviews`, `{:t :id :call :checks :principles}` for each review that ended, with
    `:checks` the readiness of a review of the whole document, `{:check :holds}` for each
    check, and `:principles` how it stands against each design principle,
    `{:principle :state :note}`, both empty for a review of the changes. Its scope is on its call, and its points are the
    suggestions its call made, see [[points-of]]

  Every fact holds `:t`, its place in the session. Nothing here is stored: a mode, the
  running call, the cut, the current files, the usage and the latest review are all
  computed. A session starts as [[empty-session]]."
  (:require [bare-edit.assistant.anchors :as anchors]
            [clojure.string :as str]))

(def empty-session
  "A session with no facts yet: every key of a session, each with an empty list."
  {:changes [] :reads [] :talk [] :notes [] :calls [] :replies []
   :suggestions [] :decisions [] :reviews [] :threads [] :levels [] :lost [] :evaluations [] :runs []})

(def ^:private fact-keys
  "The keys of a session that hold facts, taken from [[empty-session]]."
  (vec (keys empty-session)))

(defn next-t
  "The `:t` of the next fact in `session`: the number of facts recorded so far."
  [session]
  (reduce + (map #(count (get session %)) fact-keys)))

(defn version
  "The current version of the document in `session`: that of its latest change, or 0."
  [session]
  (or (:version (peek (:changes session))) 0))

(def ^:private changes-by-file
  "The changes of a session by the file they name, by the list of changes they come from.
  A list of changes is a value, so each is grouped once, however many suggestions ask."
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

(defn changes-of
  "The changes of the file `file` in `session`, in order.
  A change names the file it was made in as `:file`, so suggestions in one file follow
  only its changes. The session's document is `:document`."
  [session file]
  (let [changes (:changes session)
        by-file (or (.get ^java.util.Map changes-by-file changes)
                    (let [g (group-by :file changes)]
                      #?(:cljs (.set changes-by-file changes g)
                         :clj  (.put ^java.util.Map changes-by-file changes g))
                      g))]
    (or (get by-file file) [])))

(defn reply-of
  "The reply of the call with the id `call-id` in `session`, or `nil` while it runs.
  A failed call has a reply with `:error`."
  [session call-id]
  (first (filter #(= call-id (:call %)) (:replies session))))

(defn running
  "The call in `session` that has no reply yet, or `nil`."
  [session]
  (let [call (last (:calls session))]
    (when (and call (nil? (reply-of session (:id call))))
      call)))

(defn files-now
  "The paths the model reads now, from the `read` and `forget` facts in `reads`.
  They are in the order of their latest read."
  [reads]
  (reduce (fn [paths {:keys [op path]}]
            (cond-> (filterv #(not= path %) paths)
              (= op :read) (conj path)))
          []
          reads))

(defn latest-review
  "The latest review in `session`, or `nil`."
  [session]
  (last (:reviews session)))

(defn points-of
  "The ids of the suggestions that the call `call-id` made in `session`, in order.
  For a review or an exit check, these are its points."
  [session call-id]
  (vec (for [s (:suggestions session) :when (= call-id (:call s))] (:id s))))

(def roles
  "What each role of a call is, by role. The keys:

  - `:sends-talk?`, whether its calls send the talk before their newest turn
  - `:source`, the source of the suggestions its calls make
  - `:points?`, whether it answers with points, which the pane shows all at once
  - `:waiting`, the words that say a call runs: `:pane` in the transcript while nothing
    has arrived yet, and `:bar` in the bar for as long as the call runs"
  {:talk       {:sends-talk? true  :source :move       :points? false
                :waiting {:pane "Thinking …"                        :bar "thinking"}}
   :review     {:sends-talk? false :source :review     :points? true
                :waiting {:pane "Reviewing …"                       :bar "reviewing"}}
   :exit-check {:sends-talk? true  :source :exit-check :points? true
                :waiting {:pane "Checking the chat before you go …" :bar "checking"}}
   :skeleton   {:sends-talk? false :source :skeleton   :points? true
                :waiting {:pane "Reading the files …"               :bar "reading"}}
   :review-changes {:sends-talk? false :source :review :points? true
                    :waiting {:pane "Reviewing the changes …"       :bar "reviewing"}}
   :what-next  {:sends-talk? false :source :what-next :points? true
                :waiting {:pane "Checking the plan …"               :bar "checking"}}})

(defn points?
  "Whether a call of the role `role` answers with points, see [[roles]]."
  [role]
  (get-in roles [role :points?] false))

(defn latest-points
  "The latest call in `session` that answers with points, see [[points?]], or `nil`.
  A call that failed is left out. `yes all` and `no all` answer its points."
  [session]
  (last (filter #(and (points? (:recipe %))
                      (not (:error (reply-of session (:id %)))))
                (:calls session))))

;; ── Suggestions ────────────────────────────────────────────────────────

(defn decision-of
  "The latest decision on the suggestion with the id `id` in `session`, or `nil`."
  [session id]
  (last (filter #(= id (:suggestion %)) (:decisions session))))

(def ^:private anchors-seen
  "Where each suggestion's anchor was after the changes seen last, by the suggestion.
  Each entry is `[n last-change answer]`: the number of changes seen, the last of them,
  and [[bare-edit.assistant.anchors/anchor-now]]'s answer for them. The changes of a
  session only grow, so the next answer follows only the changes after those. The map
  lets go of a suggestion once nothing else holds it."
  #?(:cljs (js/WeakMap.) :clj (java.util.WeakHashMap.)))

(defn anchor-of
  "Where the suggestion `s` is in its file now, in `session`, following new changes.
  The answer is the one [[bare-edit.assistant.anchors/anchor-now]] gives, but only the
  changes not seen yet are followed. An answer kept from earlier is used only when the changes it saw still begin the
  session's changes, so a different list of changes is followed from the start."
  [session s]
  (let [changes (changes-of session (:file s))
        n (count changes)
        [seen-n seen-last answer] (.get ^java.util.Map anchors-seen s)
        known? (and seen-n (pos? seen-n) (<= seen-n n) (identical? seen-last (nth changes (dec seen-n))))
        answer (cond
                 (nil? (:at s)) {:unplaced true}
                 known?         (anchors/follow-changes answer (anchors/changes-after s (subvec changes seen-n)))
                 :else          (anchors/anchor-now s changes))]
    (when (pos? n)
      #?(:cljs (.set anchors-seen s [n (peek changes) answer])
         :clj  (.put ^java.util.Map anchors-seen s [n (peek changes) answer])))
    answer))

(defn suggestion-status
  "The status of the suggestion `s` in `session`, see [[bare-edit.assistant.anchors/status]].
  The points that can conflict with `s` are those its call made before it. They are known
  as soon as `s` arrives, before the review it belongs to has ended. Where it is now comes
  from [[anchor-of]], which follows only the changes it has not seen. A suggestion the
  session lost, in `:lost`, could not be followed, so it is stale, and has no place. An
  experiment, operation `:run`, has no place in the text: it is pending until answered."
  [session s]
  (let [earlier (filter #(and (= (:call s) (:call %)) (< (:t %) (:t s))) (:suggestions session))
        decision (decision-of session (:id s))
        lost (first (filter #(= (:id s) (:suggestion %)) (:lost session)))]
    (cond
      (= :run (:op s))      (if decision {:status (:decision decision)} {:status :pending})
      (and lost (not decision)) {:status :stale :by :disk :version (:version lost) :lost true}
      :else                 (anchors/status-at s decision (when-not decision (anchor-of session s)) earlier))))

(defn pending
  "The pending suggestions of `session`, each as `{:suggestion s :range r}`.
  The range is where the suggestion is now."
  [session]
  (for [s (:suggestions session)
        :let [st (suggestion-status session s)]
        :when (= :pending (:status st))]
    {:suggestion s :range (:range st)}))

(defn- latest-assistant
  "The latest assistant turn in `session`, or `nil`."
  [session]
  (last (filter #(= :assistant (:role %)) (:talk session))))

(defn suggestion
  "The suggestion with the id `id` in `session`, or `nil`."
  [session id]
  (first (filter #(= id (:id %)) (:suggestions session))))

(defn- latest-suggestion
  "The suggestion made by the latest reply in `session`, or `nil` when it made none."
  [session]
  (some->> (latest-assistant session) :suggestion (suggestion session)))

(defn latest-pending
  "The id of the pending suggestion made by the latest reply in `session`, or `nil`.
  A bare yes or no answers this suggestion, and nothing else."
  [session]
  (when-let [s (latest-suggestion session)]
    (when (= :pending (:status (suggestion-status session s)))
      (:id s))))

(defn- latest-fact
  "The fact in `session` with the highest `:t`, among those the pane shows."
  [session]
  (last (sort-by :t (concat (:talk session) (:notes session)
                            (:suggestions session) (:reviews session)))))

(defn input-context
  "What the moment allows a typed line to mean in `session`.
  The result is the context that [[bare-edit.assistant.input/interpret]] takes."
  [session]
  {:latest (latest-pending session)
   :exit-question? (= :exit-question (:kind (latest-fact session)))})

(defn last-result
  "What became of the suggestion of the latest reply in `session`, as `{:id :status}`.
  The next message tells the model this. Returns `nil` when that reply made no suggestion."
  [session]
  (when-let [s (latest-suggestion session)]
    {:id (:id s) :status (:status (suggestion-status session s))}))

;; ── The talk sent to the model ─────────────────────────────────────────

(defn usable?
  "Whether the reply `reply` can be used: it is there, did not fail, and has no `:problem`.
  A reply has a problem when it does not fit its schema, or when the API reported an error
  while it arrived."
  [reply]
  (and (some? reply) (nil? (:error reply)) (nil? (:problem reply))))

(defn talk-calls
  "The calls of the talk recipe in `session` that ended with a reply that is [[usable?]].
  A failed call is left out, because the model never saw it answered. So is a call whose
  reply has a problem, because sending it again would show the model a broken answer as
  its own. They come in order."
  [session]
  (filter (fn [call]
            (and (= :talk (:recipe call)) (usable? (reply-of session (:id call)))))
          (:calls session)))

(defn- index-of
  "The index in `calls` of the call with the id `id`, or 0 when it is not there."
  [calls id]
  (or (first (keep-indexed #(when (= id (:id %2)) %1) calls)) 0))

(defn input-tokens
  "All input tokens of `usage`, read from the cache or not.
  Every kind of token other than `:output` is input, whatever kinds the provider reports."
  [usage]
  (reduce + (vals (dissoc usage :output))))

(defn next-from
  "The cut for the new talk call with the id `id` in `session`.
  The cut is the id of the first talk call whose turns the new call sends: `id` itself
  when there is no earlier call. It stays where the last talk call had it while that
  call's input was at most `limit` tokens. Past that, it moves forward by a quarter of the
  calls after it, at least one, and always keeps the last call."
  [session limit id]
  (let [calls (vec (talk-calls session))
        last-call (peek calls)]
    (if-not last-call
      id
      (let [k (count calls)
            from (index-of calls (:from last-call))]
        (:id (nth calls (if (<= (input-tokens (:usage (reply-of session (:id last-call)))) limit)
                          from
                          (min (dec k) (+ from (max 1 (quot (- k from) 4)))))))))))

(defn same-past?
  "Whether the past of a reply is the same in a request.
  `made` is `{:prompt :from}` of the call that made the reply, and `request` the same of
  the new request: the system prompt, and the id of the first talk call sent. A reply's
  provider data, such as its thinking, may be bound to the system prompt and every turn
  before it, and the provider may refuse it once that past changed. Since a turn always
  becomes the same message, that past is the same exactly when the prompt and the first
  call are."
  [made request]
  (and (= (:prompt made) (:prompt request))
       (= (:from made) (:from request))))

(defn same-model?
  "Whether a reply's provider data was made by the model a request asks for.
  `made` holds the `:provider` name of the call that made the reply and the `:model` that
  answered, and `request` the `:provider` name and the `:model` of the new request.
  Provider data is bound to the provider and the model that made it. A reply whose model
  is not known, or that a fallback model answered, never matches."
  [made request]
  (and (= (:provider made) (:provider request))
       (some? (:model made))
       (= (:model made) (:model request))))

(defn finished?
  "Whether the reply `reply` ended by itself, not stopped and not cut off at the limit.
  The provider data of a reply that did not finish may be incomplete, so it is never sent
  again."
  [reply]
  (and (not (:stopped reply))
       (not= :limit (:stop-reason reply))))

(defn earlier-turns
  "The earlier turns of a request in `session`, as they were sent and returned.
  `request` is `{:prompt :from :provider :model}`, see [[same-past?]] and [[same-model?]],
  and `prompt-of` gives the system prompt of a recipe. For each talk call from the one
  with the id `:from` on: its reply's `:asked`, `{:role :user :texts}`, then its
  `:answered`, `{:role :assistant :text :provider-data}`, as they are. The provider data is
  left out unless the reply [[finished?]], and [[same-past?]] and [[same-model?]] say yes.
  When `:from` names the new call itself, there are no earlier turns."
  [session request prompt-of]
  (mapcat (fn [call]
            (let [reply (reply-of session (:id call))
                  made {:prompt   (prompt-of (:recipe call)) :from (:from call)
                        :provider (get-in call [:provider :name]) :model (:model reply)}
                  keep? (and (finished? reply) (same-past? made request) (same-model? made request))]
              [(:asked reply)
               (cond-> (:answered reply)
                 (not keep?) (dissoc :provider-data))]))
          (drop-while #(not= (:from request) (:id %)) (talk-calls session))))

;; ── Usage and cost ─────────────────────────────────────────────────────

(defn usage
  "The usage of the whole session in `session`: the sum of the usage of every reply.
  A usage maps each kind of token to its count, and the kinds are those the provider
  reports."
  [session]
  (apply merge-with + {} (map :usage (:replies session))))

(defn cost
  "The cost in dollars of `usage` at `prices`, or `nil` when there are no prices.
  `prices` maps kinds of token to dollars per million tokens, and a kind it lacks costs
  nothing."
  [usage prices]
  (when prices
    (/ (reduce + (map (fn [[kind n]] (* n (get prices kind 0))) usage))
       1e6)))

(defn- prices-for
  "The prices in the provider entry `provider` for the model `model` that answered.
  They are the prices of `model`, or else those of the model the entry asked for when
  `model` is that name and a suffix after `-`, since an API may name the dated snapshot it
  served, as `gpt-5-2025-08-07` for `gpt-5`. Another model that answered in its place has
  no prices here, so it is never priced as the one asked for."
  [provider model]
  (let [{asked :model prices :prices} provider]
    (or (get prices model)
        (when (some-> model (str/starts-with? (str asked "-")))
          (get prices asked)))))

(defn spent
  "What the session `session` cost, each reply at the prices its call carried.
  A reply is priced for the model that answered it, see [[prices-for]]. Returns
  `{:dollars :partial?}`, where `:partial?` says some usage is not in `:dollars`: a reply
  whose model has no prices, or tokens of a kind its prices lack. Returns `nil` when no
  reply has prices."
  [session]
  (let [calls (into {} (map (juxt :id identity)) (:calls session))
        priced (for [{:keys [call model usage]} (:replies session)
                     :when (seq usage)
                     :let [prices (prices-for (get-in calls [call :provider]) model)]]
                 {:dollars  (cost usage prices)
                  :partial? (or (nil? prices)
                                (some (fn [[kind n]] (and (pos? n) (not (contains? prices kind)))) usage))})]
    (when (some :dollars priced)
      {:dollars  (reduce + (keep :dollars priced))
       :partial? (boolean (some :partial? priced))})))

;; ── Exit ───────────────────────────────────────────────────────────────

(defn exit-outcome
  "What ending the session in `session` needs, after the exit check.
  Returns `:close` when no suggestion is pending, or `{:pending n :new k}` with the number
  pending and how many of them the latest exit check made."
  [session]
  (let [ps (map :suggestion (pending session))
        checks (filter #(= :exit-check (:source %)) (:suggestions session))
        latest (when (seq checks) (apply max (map :call checks)))]
    (if (empty? ps)
      :close
      {:pending (count ps)
       :new (count (filter #(and (= :exit-check (:source %)) (= latest (:call %))) ps))})))
