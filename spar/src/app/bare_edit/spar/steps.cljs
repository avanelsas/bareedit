(ns bare-edit.spar.steps
  "What BareSpar does on each event, as one function, [[step]], of three values.
  BareEdit hands it every event named in the `spar` namespace: BareSpar's commands, see
  [[run-command]], the replies to its requests, see [[on-reply]], the server's events, see
  [[on-event]], the answers to its questions, see [[answer]], what happened in the editor,
  and the pane's own events. A step adds facts to the session and computes the rest. It
  touches neither the page nor the socket."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.blind-spots :as blind-spots]
            [bare-edit.spar.diff :as diff]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.input :as input]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.plan :as plan]
            [bare-edit.spar.privacy :as privacy]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.scope :as scope]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.set :as set]
            [clojure.string :as str]))

(def continue-words
  "The developer's words that continue a session on a document that exists."
  "Where were we?")

(def next-step-words
  "The developer's words that Suggest next step sends, as a turn of the talk."
  "Suggest a next step.")


(def pane-defaults
  "How the pane shows when a session starts.
  `:position` is where the split between the editor and the pane sits, in percent from
  the top."
  {:minimized? false :position 65 :draft "" :unfolded #{}})

;; ── The result ─────────────────────────────────────────────────────────

(defn- change
  "Returns the result `r` with `f` and `args` applied to BareSpar's value, as in `update`."
  [r f & args]
  (apply update r :spar f args))

(defn- change-session
  "Returns the result `r` with `f` and `args` applied to the open session, as in `update`.
  Without a session, nothing changes."
  [r f & args]
  (if (get-in r [:spar :session])
    (apply update-in r [:spar :session] f args)
    r))

(defn- effect
  "Returns the result `r` with the effect `fx` added after the ones before it."
  [r fx]
  (update r :fx conj fx))

(defn- send
  "Returns the result `r` with the request for `op` with `args` to send, as an effect.
  `keep`, when given, are keys kept with the request for its reply, and never sent."
  ([r op args] (send r op args nil))
  ([r op args keep] (effect r [:send op args keep])))

(defn- toast
  "Returns the result `r` with a toast of `kind` showing `text`, as an effect."
  [r kind text]
  (effect r [:toast kind text]))

;; ── Entry points ───────────────────────────────────────────────────────

(defmulti step
  "Returns the context `r` after BareSpar's `event`, dispatched on its first element.
  `r` is `{:spar :view :fx}`, and a step returns the same shape. `:spar` is BareSpar's
  value, `:view` the editor as the event found it, `{:open :active :paths :connected?
  :last-evaluation}`, with what the step wrote, and `:fx` the effects it wants of the
  editor, done after the step, in order."
  (fn [_r event] (first event)))

(defmulti run-command
  "Returns the result `r` after BareSpar's `command`.
  It is dispatched on `:start` for a command that starts an assistant, which names its
  kind, and otherwise on the command's `:id`."
  (fn [_r command]
    (if (:start command) :start (:id command))))

(defmulti on-reply
  "Returns the result `r` after `reply`, which answers BareSpar's request `req`.
  It is dispatched on the request's `:reply-as`, or else its `:op`."
  (fn [_r req _reply] (or (:reply-as req) (:op req))))

(defmulti on-event
  "Returns the result `r` after `event`, which the server sent for one of BareSpar's calls.
  It is dispatched on the event's `:event`."
  (fn [_r event] (:event event)))

(defmulti answer
  "Returns the result `r` after `choice` answered BareSpar's `question`.
  It is dispatched on the question's `:kind`."
  (fn [_r question _choice] (:kind question)))

(defmethod step :spar/command [r [_ command]] (run-command r command))

(defmethod step :spar/reply [r [_ req reply]] (on-reply r req reply))

(defmethod step :spar/event [r [_ event]] (on-event r event))

(defmethod step :spar/answered [r [_ question choice]] (answer r question choice))

(defmethod step :spar/renamed [r [_ from to]]
  (change-session r session/renamed from to))

(defn- remove-scratch
  "Returns the result `r` with the scratch namespace of the run `run` removed.
  Only a REPL of [[bare-edit.spar.protocol/removes-namespaces]] removes it."
  [r {:run/keys [ns path repl]}]
  (cond-> r
    (sp/removes-namespaces repl) (send :eval {:path path :ns nil :line 1 :code (str "(remove-ns '" ns ")")})))

(defmethod step :spar/evaluated [{spar :spar :as r} [_ evaluation]]
  (let [run (some-> (:session spar) (session/run-of evaluation))]
    (cond-> (change-session r session/evaluation-ended evaluation)
      run (remove-scratch run))))

(defmethod step :spar/disconnected [r _]
  (change-session r session/ended-running "Disconnected before the reply came."))

(defmethod step :spar/observe [{v :view :as r} [_ by]]
  (change-session r session/observed (:open v) by))

(defmethod step :spar/settings [r [_ settings]]
  (change r assoc-in [:settings] settings))

;; ── Small helpers ──────────────────────────────────────────────────────

(defn- add
  [r k fact]
  (change-session r session/add-fact k fact))

(defn- note
  "Returns the result `r` with a note of the kind `kind` in the pane, holding `values`."
  ([r kind] (note r kind nil))
  ([r kind values]
   (add r :notes (assoc values :kind kind))))

(defn- privacy
  "Returns the result `r` with the privacy note, unless the page has shown it already."
  [{spar :spar :as r}]
  (if (:privacy-noted? spar)
    r
    (-> r (change assoc-in [:privacy-noted?] true) (note :privacy))))

(defn- begin
  "Returns the result `r` with a session of the kind `kind` begun on the document `path`.
  `text` is the document's text now. Its pane opens, after the privacy note."
  [r kind path text]
  (-> r
      (change assoc-in [:session] (session/start kind path text))
      (change assoc-in [:pane] pane-defaults)
      privacy))

(defn- to-pane
  "Returns the result `r` with the keyboard focus going to the pane's input box."
  [r]
  (effect r [:focus]))

(defn- end
  "Returns the result `r` with the session, its pane and the questions about its experiments gone."
  [r]
  (-> r
      (change dissoc :session :pane)
      (effect [:withdraw :spar/experiment])))

(defn- close-session
  "Returns the result `r` with the session ended.
  A call that runs is stopped, its document is saved, and the scratch namespaces of runs not
  yet stopped are removed."
  [{spar :spar :as r}]
  (let [a (:session spar)
        path (:path a)
        running (talk/running a)]
    (-> r
        (cond-> running (send :spar/stop {:call (:call/id running)})
                path    (effect [:save path]))
        (#(reduce remove-scratch % (session/runs-going a)))
        end)))

;; ── Talk ───────────────────────────────────────────────────────────────

(def ^:private sent-keys
  "The keys of a suggestion that a call sends to the model, each with its key there."
  {:suggestion/id :id :suggestion/op :op :suggestion/section :section :suggestion/text :text})

(defn- pending-part
  "The pending suggestions of the session `a`, short, as a call sends them."
  [a]
  (vec (for [{s :suggestion} (talk/pending a)]
         (set/rename-keys (select-keys s (keys sent-keys)) sent-keys))))

(defn- provider-now
  "The provider entry that calls go to now, from BareSpar's value `spar`, or `nil`."
  [spar]
  (let [{:keys [provider providers]} (:settings spar)]
    (get providers provider)))

(defn- request-of
  "What a new request of the assistant `assistant` in the role `role` sends of the past.
  It is for the rule on provider data. `from` is its cut and `provider` the entry it goes
  to. Its `:prompt` is `role`, which names the system prompt, and its `:model` the one
  `provider` has for them, see [[bare-edit.spar.protocol/for-role]]. See
  [[bare-edit.spar.talk/earlier-turns]]."
  [assistant role from provider]
  {:prompt role :from from :provider (:name provider)
   :model (:model (sp/for-role provider assistant role))})

(defn- cannot-call
  "Why no call can be sent now, as `[kind values]` of a note, or `nil`.
  `spar` is BareSpar's value and `v` the view of the editor."
  [spar v]
  (cond
    (let [a (:session spar)] (and (assistants/document (:kind a)) (nil? (session/text-in a (:open v) :document))))
    [:closed {:path (:path (:session spar)) :for :talk}]

    (or (not (:connected? v)) (nil? (provider-now spar)))
    [:not-connected nil]))

(defn- next-call
  "The key of BareSpar's next call, from its value `spar`, unique for the page's life."
  [spar]
  (get spar :next-call 1))

(defn- call-model
  "Returns the result `r` with a call of `recipe` sent, and recorded as a fact.
  `parts-of` makes its parts from `{:a :from :document :files :provider}`, and `extra` holds
  more keys for the call, such as a review's `:call/scope`."
  [{spar :spar v :view :as r} recipe parts-of extra]
  (let [a (:session spar)
        id (next-call spar)
        provider (provider-now spar)
        from (if (get-in talk/roles [recipe :sends-talk?]) (talk/next-from a provider id) id)
        document (session/text-in a (:open v) :document)
        files (talk/files-now (:reads a))]
    (-> r
        (change assoc-in [:next-call] (inc id))
        (add :calls (merge extra {:call/id id :call/recipe recipe :call/version (talk/version a)
                                  :call/document document :call/files files :call/from from
                                  :call/provider provider}))
        (send :spar/call {:call id :assistant (:kind a) :recipe recipe :provider provider
                          :parts (parts-of {:a a :from from :document document :files files
                                            :provider provider})}))))

(defn- talk-parts
  "The parts of a talk call that says `text`, from what [[call-model]] gives.
  `:pace` is [[bare-edit.spar.talk/pace]]."
  [text {:keys [a from document files provider]}]
  {:talk     (vec (talk/earlier-turns a (request-of (:kind a) :talk from provider) identity))
   :result   (talk/last-result a)
   :pace     (talk/pace a)
   :text     text
   :read     {:files files}
   :document document
   :pending  (pending-part a)})

(defn line-of
  "The line of the position `pos` in the text `text`, from 1."
  [text pos]
  (inc (count (filter #(= "\n" %) (subs text 0 (min pos (count text)))))))

(defn- scope-in
  "What a question about the range `from` to `to` of the file `path` is about.
  `file` is `{:text :forms}`. It is `{:path :from :to :text :name :lines}`, see
  [[bare-edit.spar.scope/scope-of]]."
  [path {doc :text forms :forms} from to]
  (let [{:keys [from to text form]} (scope/scope-of doc forms from to)]
    {:path path :from from :to to :text text
     :name (threads/defined-name form)
     :lines [(line-of doc from) (line-of doc to)]}))

(defn- buffer-text
  "The text of the file `path` open in the view `v`, or `nil` when it is not open."
  [v path]
  (get-in v [:open path :text]))

(defn- scope-now
  "What a question asked now is about, from the open tab in the view `v`, or `nil`.
  It is the selection, or else the top-level form at the cursor, or else the cursor's place."
  [v]
  (let [{:keys [path selection]} (:active v)]
    (when-let [file (get-in v [:open path])]
      (let [[from to] selection]
        (scope-in path file from to)))))

(defn- new-thread
  "Returns the result `r` with a new thread about `scope`, at Direction, and a note.
  `extra` holds more keys of the thread, such as the `:thread/point` it gives advice on."
  ([r scope] (new-thread r scope nil))
  ([r scope extra]
   (let [id (inc (count (:threads (:session (:spar r)))))]
     (-> r
         (add :threads (merge extra {:thread/id id :thread/scope scope}))
         (note :new-thread (select-keys scope [:name :path]))))))

(defn- with-thread
  "Returns the result `r` with a thread for a question about `scope`.
  The current thread goes on when `scope` is `nil` or about the same thing."
  [r scope]
  (let [t (threads/current (:session (:spar r)))]
    (if (and t (or (nil? scope) (threads/same? (:thread/scope t) scope)))
      r
      (new-thread r scope))))

(defn- open-buffers
  "The text of each file of `paths` that is open in the view `v`, by path."
  [v paths]
  (into {} (for [path (set (remove nil? paths))
                 :let [text (buffer-text v path)]
                 :when text]
             [path text])))

(def ^:private evaluation-sent-keys
  "The keys of an evaluation that a call sends to the model, each with its key there."
  {:evaluation/repl :repl :evaluation/path :path :evaluation/status :status
   :evaluation/form :form :evaluation/value :value :evaluation/out :out :evaluation/err :err
   :evaluation/message :message})

(defn- evaluation-sent
  "The evaluation `e` as a call sends it, with plain keys."
  [e]
  (set/rename-keys (select-keys e (keys evaluation-sent-keys)) evaluation-sent-keys))

(defn- evaluation-parts
  "The evaluations of the thread `thread-id` in the session `a`, as a call sends them.
  Each has `:older`, `true`, `false` or `:unknown`, from its file's text in the view `v`."
  [v a thread-id]
  (vec (for [{:evaluation/keys [path text-hash thread] :as e} (:evaluations a)
             :when (= thread-id thread)
             :let [now (some-> (buffer-text v path) hash)]]
         (assoc (evaluation-sent e)
                :older (cond (nil? now) :unknown
                             (= now text-hash) false
                             :else true)))))

(defn- coding-reads
  "What a coding call about `scope` reads, in the view `v`, with the read files `files`.
  It is `{:read :buffers}`: the paths the server reads, and the open buffers among them."
  [v scope files]
  {:read    {:source (:path scope) :files files}
   :buffers (open-buffers v (concat [(:path scope)]
                                    (vals (assistants/document-paths :coding documents/kinds))
                                    (get-in assistants/assistants [:coding :deps])
                                    files))})

(defn- coding-parts
  "The parts of a coding chat call that says `text` about `scope`, in the view `v`.
  `scope` is as it is now. `:requested` holds `:callers` once `callers` was typed, see
  [[bare-edit.spar.talk/callers-asked?]]. See [[evaluation-parts]] and [[coding-reads]]."
  [v text scope {:keys [a from files provider]}]
  (let [thread (threads/current a)
        level (threads/level-info (threads/current-level a))]
    (merge {:talk        (vec (talk/earlier-turns a (request-of (:kind a) :talk from provider) identity))
            :result      (talk/last-result a)
            :text        text
            :level       (:title level)
            :evaluations (evaluation-parts v a (:thread/id thread))
            :focus  (some-> scope (select-keys [:path :lines :name :text]) (update :name #(or % "")))}
           (when (talk/callers-asked? a) {:requested #{:callers}})
           (coding-reads v scope files))))

(defn- talk-call
  "Returns the result `r` with a talk call that says `text`, about `scope`, sent.
  A coding call at Code keeps the code it sent, `:code` `{path text}`, and the scope's
  `:range`, where an edit is placed."
  [{spar :spar v :view :as r} text scope]
  (if (assistants/levels? (:kind (:session spar)))
    (let [a (:session spar)
          code (buffer-text v (:path scope))
          level (threads/current-level a)
          code? (= :code level)]
      (-> r
          (cond-> code? (change-session session/watching (:path scope) code))
          (call-model :talk #(coding-parts v text scope %)
                      (cond-> {:call/scope-path (:path scope)
                               :call/level      level}
                        (and code? code) (assoc :call/code  {(:path scope) code}
                                                 :call/range [(:from scope) (:to scope)])))))
    (call-model r :talk #(talk-parts text %) nil)))

(defn- way-out
  "How a message can go to the model now: `:send`, `:wait` while a reply runs, or why it cannot.
  Why it cannot is `[kind values]` of a note, see [[cannot-call]]. `spar` is BareSpar's value
  and `v` the view of the editor."
  [spar v]
  (if (talk/running (:session spar))
    :wait
    (or (cannot-call spar v) :send)))

(defn- give-back
  "Returns the result `r` with the typed `lines` in the input box again, before any draft there."
  [r lines]
  (change r update-in [:pane :draft] #(str/join "\n\n" (remove str/blank? (concat lines [%])))))

(defn- discuss-blind-spots
  "Returns the result `r` with the blind spots `ids` discussed, those that have no decision yet."
  [{spar :spar :as r} ids]
  (let [a (:session spar)]
    (reduce #(add %1 :decisions (talk/decision %2 :discussed (talk/version a)))
            r
            (remove #(talk/decision-of a %) (distinct ids)))))

(defn- send-messages
  "Returns the result `r` with `messages` sent to the model as one turn of the developer.
  In code, it is about the scope one of them has, or else what the open tab shows."
  [{spar :spar v :view :as r} messages]
  (let [levels? (assistants/levels? (:kind (:session spar)))
        scope (when levels?
                (or (some :message/scope messages) (scope-now v)))
        text (talk/messages-text messages)]
    (-> r
        (discuss-blind-spots (keep :message/blind-spot messages))
        (cond-> levels? (with-thread scope))
        (add :talk (cond-> {:turn/role :developer :turn/call (next-call spar) :turn/text text}
                     scope (assoc :turn/scope scope)))
        (talk-call text scope))))

(defn- deliver
  "Returns the result `r` with `messages` sent, waiting for the running reply, or refused.
  A message is `{:message/text :message/line :message/blind-spot :message/scope}`: what the
  model reads, and, when there is one, the line the developer typed, the blind spot it
  answers and the code it is about. A refusal gets a note and gives the typed lines back.
  An advice waits as `{:message/advice id}`, see [[send-queued]]."
  [{spar :spar v :view :as r} messages]
  (let [way (way-out spar v)]
    (case way
      :wait (change-session r update :queued into messages)
      :send (send-messages r messages)
      (let [[kind values] way]
        (-> r (note kind values) (give-back (keep :message/line messages)))))))

(defn- say
  "Returns the result `r` after `text`, which the developer did not type, goes to the model.
  In code, it is about `scope`, when there is one. See [[deliver]]."
  ([r text] (say r text nil))
  ([r text scope] (deliver r [(cond-> {:message/text text} scope (assoc :message/scope scope))])))

(defn- say-typed
  "Returns the result `r` after the developer typed `text` for the model, see [[deliver]]."
  [r text]
  (deliver r [{:message/text text :message/line text}]))

(defn- advice
  "Returns the result `r` with a new thread about the point `id` of a review of code.
  It starts at Direction, selects the point's code, and asks the model for help. While a
  reply runs, it waits, see [[send-queued]]. Any other suggestion, or a point in a closed
  file, gets a note."
  [{spar :spar v :view :as r} id]
  (let [a (:session spar)
        sugg (talk/suggestion a id)
        file (:suggestion/path sugg)
        open (get-in v [:open file])
        [from to] (or (:range (talk/anchor-of a sugg))
                      (some-> (anchors/point-now sugg (talk/changes-of a file)) (#(vector % %))))
        way (way-out spar v)]
    (cond
      (nil? sugg)
      (note r :not-answered {:id id :reason :unknown})

      (not= :point (:suggestion/op sugg))
      (note r :not-answered {:id id :reason (if (talk/blind-spot? sugg) :blind-spot :not-point)})

      (= :wait way)
      (change-session r update :queued conj {:message/advice id})

      (vector? way)
      (note r (first way) (second way))

      (or (nil? open) (nil? from))
      (note r :closed {:path file :for :advice})

      :else
      (let [scope (scope-in file open from to)]
        (-> r
            ;; the selection shows the point, and the scope says what the thread is about
            (effect [:select file from to])
            (new-thread scope {:thread/point id})
            (say (str "Help me with point " id ": " (:suggestion/point sugg)) scope))))))


(defn- send-queued
  "Returns the result `r` with the waiting messages sent, as many as go in the next turn.
  An advice is a turn of its own, and the messages up to the next advice are one turn. The
  rest wait for its reply, or go next when it cannot be sent."
  [{spar :spar :as r}]
  (let [[m :as messages] (:queued (:session spar))
        id (:message/advice m)]
    (if (empty? messages)
      r
      (let [[now later] (if id [[m] (rest messages)] (split-with (complement :message/advice) messages))
            r (cond-> (change-session r assoc :queued (vec later))
                id       (advice id)
                (not id) (deliver now))]
        (if (talk/running (:session (:spar r))) r (recur r))))))

;; ── Commands ───────────────────────────────────────────────────────────

(defn- open-markdown
  "The open tab of the view `v` as `{:path :text}`, when it holds a Markdown file, or `nil`."
  [v]
  (let [path (:path (:active v))
        {:keys [text language]} (get-in v [:open path])]
    (when (= :markdown language)
      {:path path :text text})))

(defn- open-document
  "The `[path text]` of the open tab of the view `v`, a document of the kind `kind`, or `nil`."
  [v kind]
  (let [{:keys [path text]} (open-markdown v)]
    (when (and path (documents/of-kind? kind text))
      [path text])))

(defn- continue-document
  "Returns the result `r` with the assistant `assistant` continuing the document `path`.
  `text` is the document's text now. The words that continue go to the model as the first turn."
  [r assistant path text]
  (-> r
      (begin assistant path text)
      (note :continuing {:path path})
      (say continue-words)
      to-pane))

(defn- start
  "Returns the result `r` with the assistant `assistant` started, from the open tab.
  A document of its kind in the open tab is continued at once. Otherwise the path of a
  new document is asked for, with `:starts-from` or `:passed-over` when the open tab holds
  one. A Markdown file passed over may still be continued, as the answer `:continue`.
  With a session open, a toast says so."
  [{spar :spar v :view :as r} assistant]
  (if-let [open (:session spar)]
    (toast r :info (assistants/open-text (:kind open)))
    (let [document (assistants/document assistant)]
      (cond
        (nil? document)
        (-> r
            (begin assistant nil nil)
            (note (get-in assistants/assistants [assistant :opening]))
            to-pane)

        :else
        (if-let [[path text] (open-document v document)]
          (continue-document r assistant path text)
        (let [[from] (when-let [from-kind (get-in documents/kinds [document :starts-from])]
                       (open-document v from-kind))
              passed-over (when-not from (:path (open-markdown v)))]
          ;; a document is Markdown, so the dialog takes a Markdown path only
          (effect r [:ask (cond-> {:kind :spar/new-document :assistant assistant
                                   :path (get-in documents/kinds [document :default-path])
                                   :language :markdown}
                            from        (assoc :starts-from from)
                            passed-over (assoc :passed-over passed-over))])))))))

(defn- started-from
  "Returns the result `r` with a new document started from the document `from`, or from nothing.
  With `from`, the model reads it, and either one call proposes what fills the new document,
  as points, or the words [[bare-edit.spar.documents/first-words]] gives open the talk.
  Without, a note says it starts empty."
  [r from]
  (let [doc-kind (assistants/document (:kind (:session (:spar r))))]
    (if-not from
      (note r :starting-empty {:document doc-kind})
      (let [r (-> r
                  (add :reads {:read/op :read :read/path from})
                  (note :starting-from {:path from}))]
        (if-let [words (documents/first-words doc-kind)]
          (say r words)
          (if-let [[kind values] (cannot-call (:spar r) (:view r))]
            (note r kind values)
            (call-model r :skeleton
                        (fn [{:keys [files document]}] {:read {:files files} :document document})
                        nil)))))))

(defmethod run-command :start [r command]
  (start r (:start command)))

(defn- with-written-text
  "Returns the result `r` with the text `text` this step wrote to `path` in its view.
  What the step reads after, it reads as written. The file has no `:forms` until the
  editor parses it."
  [r path text]
  (update-in r [:view :open path] #(-> % (assoc :text text) (dissoc :forms))))

(defn- with-made-file
  "Returns the result `r` with the file `path`, made in `language` holding `text`, in its view."
  [r path language text]
  (-> r
      (assoc-in [:view :open path] {:language language :repl nil})
      (with-written-text path text)))

(defmethod answer :spar/new-document [r {:keys [assistant path language starts-from passed-over]} choice]
  (case choice
    :continue (if-let [text (buffer-text (:view r) passed-over)]
                (continue-document r assistant passed-over text)
                (toast r :info (documents/closed-text passed-over)))
    :start  (let [document (assistants/document assistant)
                  text (documents/markdown document)]
              (-> r
                  (effect [:create-document path language text])
                  (with-made-file path language text)
                  (begin assistant path text)
                  (note (get-in assistants/assistants [assistant :opening]))
                  (cond-> (get-in documents/kinds [document :starts-from]) (started-from starts-from))
                  to-pane))
    :cancel r))

(defn- file-scope
  "The whole file in the open tab of the view `v`, as a scope, or `nil` without one."
  [v]
  (let [path (:path (:active v))]
    (when-let [text (buffer-text v path)]
      {:path path :from 0 :to (count text) :text text :name nil
       :lines [1 (line-of text (count text))]})))

(defn- review-code
  "Returns the result `r` with a review of code sent, through a lens, of a scope.
  `scope` is `:file` for the whole file, or `nil` for the selection or the form at the
  cursor. `word` names the lens, or is `nil` for the default one."
  [{spar :spar v :view :as r} scope word]
  (let [lens (if word (lenses/by-word word) (lenses/lens lenses/default-lens))
        scope (if (= :file scope) (file-scope v) (scope-now v))
        code (buffer-text v (:path scope))]
    (cond
      (nil? lens)
      (note r :unknown-lens {:word word :words (vec (lenses/words))})

      (or (nil? code) (threads/blank-scope? scope))
      (note r :no-code)

      :else
      (if-let [[kind values] (cannot-call spar v)]
        (note r kind values)
        (-> r
            (change-session session/watching (:path scope) code)
            (note :reviewing (merge {:lens (:lens lens)} (select-keys scope [:name :path])))
            (call-model :review
                        (fn [{:keys [files]}]
                          (merge {:lens  (name (:lens lens))
                                  :focus (-> scope (select-keys [:path :lines :name :text]) (update :name #(or % "")))}
                                 (coding-reads v scope files)))
                        {:call/code     {(:path scope) code}
                         :call/range    [(:from scope) (:to scope)]
                         :call/lens     (:lens lens)
                         :call/scope-of (select-keys scope [:name :path])}))))))

(defn- review-changes
  "Returns the result `r` asking the server what changed since the last commit, to review it.
  `word` names the lens, as for [[review-code]]."
  [{spar :spar v :view :as r} word]
  (let [lens (if word (lenses/by-word word) (lenses/lens lenses/default-lens))]
    (cond
      (nil? lens)
      (note r :unknown-lens {:word word :words (vec (lenses/words))})

      (cannot-call spar v)
      (let [[kind values] (cannot-call spar v)] (note r kind values))

      :else
      (send r :git/changes {} {:lens (:lens lens) :reply-as :spar/changes}))))

(defmethod on-reply :spar/changes [{spar :spar v :view :as r} req {:keys [status message paths diff texts]}]
  (let [a (:session spar)
        paths (vec paths)]
    (cond
      (nil? a)          r
      (not= :ok status) (note r :problem {:message message})
      (empty? paths)    (note r :no-code-changes)
      :else
      ;; the changed files as the developer sees them: an open buffer over the disk
      (let [texts (merge texts (open-buffers v paths))
            k (:lens req)
            watch (fn [a] (reduce (fn [a p] (session/watching a p (buffer-text v p))) a paths))]
        (-> r
            (change-session watch)
            (note :reviewing {:lens k :changes (count paths)})
            (call-model :review-changes
                        (fn [{:keys [files]}]
                          {:lens        (name k)
                           :commit-diff diff
                           :read        {:files (vec (distinct (concat paths files)))}
                           :buffers     texts})
                        {:call/code texts :call/lens k :call/scope-of {:changes (count paths)}}))))))

(defn- send-result
  "Returns the result `r` with the latest evaluation that ended sent to the assistant.
  It becomes an evaluation of the current thread, cut, and a note says what went."
  [{spar :spar v :view :as r}]
  (if-let [entry (:last-evaluation v)]
    (let [r (if (threads/current (:session spar)) r (new-thread r (scope-now v)))
          a (:session (:spar r))
          fact (talk/evaluation entry (:thread/id (threads/current a)) :sent)]
      (-> r
          (add :evaluations fact)
          (note :sent-result (select-keys (evaluation-sent fact) [:form :status :value :err :message]))))
    (note r :nothing-to-send)))

(defn- refusal
  "Why a command of the session cannot run now, in BareSpar's value `spar`, as a sentence, or `nil`.
  It needs an open session, and no call that runs."
  [spar]
  (cond
    (nil? (:session spar))           (assistants/nothing-open-text)
    (talk/running (:session spar))   "A reply is still running. Wait for it, or stop it with Esc."))

(defn- with-session
  "Returns the result `r` after `f`, or with a toast when the session's commands cannot run.
  See [[refusal]]."
  [{spar :spar :as r} f]
  (if-let [why (refusal spar)]
    (toast r :info why)
    (to-pane (f r))))

(def ^:private document-assistants
  "Where the commands of a document work, as `{:fits? :where}`, see [[with-session-in]]."
  {:fits? (comp some? assistants/document) :where assistants/document-only-text})

(def ^:private coding-assistants
  "Where the commands about code work: an assistant whose questions are about code."
  {:fits? assistants/levels? :where #(str % " works in the coding assistant.")})

(defn- with-session-in
  "Returns the result `r` after `f`, as [[with-session]] does, in the assistants `in` only.
  `in` is `{:fits? :where}`. Elsewhere a toast says where the command labelled `label` works."
  [{spar :spar :as r} {:keys [fits? where]} label f]
  (if (and (:session spar) (not (fits? (:kind (:session spar)))))
    (toast r :info (where label))
    (with-session r f)))

(defmethod run-command :spar/suggest-next-step [r command]
  (with-session-in r document-assistants (:label command) #(say % next-step-words)))

(defn- review
  "Returns the result `r` with a review of the document sent, of `scope`, `:changes` or `:whole`.
  With no review yet, it reviews the whole document. With nothing changed, a note says so."
  [{spar :spar v :view :as r} scope]
  (let [a (:session spar)
        latest (talk/latest-review a)
        scope (if latest scope :whole)
        base (some->> latest :review/call (talk/call-of a) :call/document)
        doc (session/text-in a (:open v) :document)
        changes (when (and (= :changes scope) doc)
                  (diff/text base doc))]
    (if-let [[kind values] (cannot-call spar v)]
      (note r kind values)
      (if (and (= :changes scope) (nil? changes))
        (note r :no-changes)
        (call-model r :review
                    (fn [{:keys [document files]}]
                      {:scope (name scope) :read {:files files} :document document :diff changes})
                    {:call/scope scope})))))

(defmethod run-command :spar/review-this [r command]
  (with-session-in r coding-assistants (:label command) #(review-code % nil nil)))

(defn- what-next
  "Returns the result `r` asking the server for the plan and the spec, for What next.
  The call is sent when they arrive."
  [{spar :spar v :view :as r}]
  (if-let [[kind values] (cannot-call spar v)]
    (note r kind values)
    (let [{:keys [plan spec]} (assistants/document-paths (:kind (:session spar)) documents/kinds)]
      (send r :read {:paths [plan spec] :known {}} {:reply-as :spar/what-next}))))

(defmethod run-command :spar/what-next [r command]
  (with-session-in r coding-assistants (:label command) what-next))

(defmethod on-reply :spar/what-next [{spar :spar v :view :as r} req {:keys [status files message]}]
  ;; the paths as the request asked for them, so the reply is read against its own question
  (let [[plan spec] (:paths req)
        ;; the plan and the spec as the developer sees them: an open buffer over the disk
        texts (merge (into {} (for [[path {:file/keys [text version]}] files
                                    :when (not= :absent version)]
                                [path text]))
                     (open-buffers v [plan spec]))
        plan-text (get texts plan)]
    (cond
      (nil? (:session spar))           r
      (not= :ok status)               (note r :problem {:message message})
      (nil? plan-text)                (note r :no-plan {:path plan :spec? (contains? texts spec)})
      (empty? (plan/steps plan-text)) (note r :no-steps {:path plan})
      :else
      (-> r
          (change-session session/watching plan (buffer-text v plan))
          (note :checking-plan {:path plan})
          (call-model :what-next
                      (fn [{:keys [files]}] {:read {:files files} :buffers texts})
                      {:call/code {plan plan-text} :call/plan {:path plan :text plan-text}})))))

(defn- with-edits
  "Returns the result `r` with `edits` made in `file`, whose text was `before`, as one change.
  `file` is a project path, or `:document` for the session's document, and `by` is who
  made the change, see [[bare-edit.spar.anchors]]. The editor gets the edits, and the
  session watches the text they make."
  [{spar :spar :as r} file before edits by]
  (let [a (:session spar)
        text (anchors/apply-edits before edits)
        path (if (= :document file) (:path a) file)]
    (-> r
        (effect [:edit path edits])
        (with-written-text path text)
        (change-session assoc-in [:seen file] text)
        (add :changes {:change/path file :change/version (talk/next-version a)
                       :change/by by :change/edits edits}))))

(defn- with-blind-spots-section
  "Returns the result `r` with an empty Blind spots section added to a document without one.
  It goes at the end of the document, as one change, see
  [[bare-edit.spar.blind-spots/section-edit]]."
  [{spar :spar v :view :as r}]
  (let [a (:session spar)
        before (session/text-in a (:open v) :document)]
    (if-let [edit (blind-spots/section-edit before)]
      (with-edits r :document before [edit] :blind-spots)
      r)))

(defn- find-blind-spots
  "Returns the result `r` with a call that names the blind spots of the document.
  It asks for as many as are left up to [[bare-edit.spar.blind-spots/limit]], counting the
  open ones, and tells it the areas known already. With none left, a note says so instead.
  The document gets its Blind spots section first, so that a dismissal has a place."
  [{spar :spar v :view :as r}]
  (let [open (talk/open-blind-spots (:session spar))
        n (- blind-spots/limit (count open))
        ids (mapv :suggestion/id open)]
    (if-let [[kind values] (cannot-call spar v)]
      (note r kind values)
      (if (<= n 0)
        (note r :blind-spots-open {:ids ids})
        (let [r (with-blind-spots-section r)
              doc (session/text-in (:session (:spar r)) (:open (:view r)) :document)
              known (vec (sort (into (blind-spots/dismissed doc) (map :suggestion/why) open)))]
          (-> r
              (cond-> (seq open) (note :blind-spots-open {:ids ids :more n}))
              (call-model :blind-spots
                          (fn [{:keys [files document]}]
                            {:read {:files files} :document document
                             :blind-spots-ask {:count n :known known}})
                          {:call/known known :call/count n})))))))

(defmethod run-command :spar/find-blind-spots [r command]
  (with-session-in r document-assistants (:label command) find-blind-spots))

(defmethod run-command :spar/review-changes [r command]
  (with-session-in r document-assistants (:label command) #(review % :changes)))

(defmethod run-command :spar/review-document [r command]
  (with-session-in r document-assistants (:label command) #(review % :whole)))

(defn- finish-exit
  "Returns the result `r` with the session closed, kept open, or with the exit question.
  It stays open for a waiting message, see [[bare-edit.spar.talk/exit-outcome]]."
  [{spar :spar :as r}]
  (let [outcome (talk/exit-outcome (:session spar))]
    (case outcome
      :close (close-session r)
      :wait  (note r :exit-waits)
      (note r :exit-question outcome))))

(defn- exit-session
  "Returns the result `r` with the open session exiting, whichever assistant it is.
  It first asks the model what the chat found."
  [r]
  (with-session r
    (fn [{spar :spar v :view :as r}]
      (let [open (:kind (:session spar))]
        (cond
          ;; with no document there is nothing to add to, with no talk there is nothing to
          ;; check, and without a call the exit goes on with what the session holds
          (or (nil? (assistants/document open))
              (empty? (talk/talk-calls (:session spar)))
              (cannot-call spar v))
          (finish-exit r)

          :else
          (call-model r :exit-check
                      (fn [{:keys [a from document provider]}]
                        {:talk     (vec (talk/earlier-turns a (request-of (:kind a) :exit-check from provider) identity))
                         :document document
                         :pending  (pending-part a)})
                      nil))))))

(defmethod run-command :spar/exit [r _command]
  (exit-session r))

;; ── While a reply arrives ──────────────────────────────────────────────

(def ^:private suggested-keys
  "The keys of an edit as the model suggests it, each with its key in the suggestion fact."
  {:section :suggestion/section :find :suggestion/find :text :suggestion/text
   :principle :suggestion/principle :why :suggestion/why :point :suggestion/point})

(defn- add-suggestion
  "Returns the result `r` with `value`, an edit that the call `call` suggests.
  `value` is `{:op :section :find :text :principle :path}`, and a point's has `:why` and
  `:point`. It is placed against what the call sent. One that cannot be placed is kept
  without `:suggestion/at`, and a note says why. An edit from a coding call below Code is
  refused with a note, so its code is never shown."
  [{spar :spar :as r} call value]
  (if (some-> (:call/level call) (not= :code))
    (note r :edit-below-code {:level (:call/level call)})
    (let [code (:call/code call)
          path (when code (or (:path value) (first (keys code))))
          text (get code path)
          given (into {} (remove (comp nil? val)) (select-keys value (keys suggested-keys)))
          sugg (assoc (set/rename-keys given suggested-keys)
                      :suggestion/id (talk/next-suggestion-id (:session spar))
                      :suggestion/call (:call/id call)
                      :suggestion/source (get-in talk/roles [(:call/recipe call) :source])
                      :suggestion/op (keyword (:op value))
                      :suggestion/path (if code path :document)
                      :suggestion/version (:call/version call))
          placed (cond
                   (and (nil? code) (:call/document call)) (anchors/place (:call/document call) sugg)
                   (nil? text)  {:problem {:reason :no-file :count 0}}
                   :else        (anchors/place-in text (or (:call/range call) [0 (count text)]) sugg))]
      (cond-> (add r :suggestions (assoc sugg :suggestion/at (:at placed)))
        (:problem placed) (note :unplaced (merge (select-keys value [:section :find])
                                                 (when code {:path path})
                                                 (:problem placed)))))))

(def ^:private defining
  "The heads of the forms that define something, which an experiment below Code may not hold."
  #{"def" "defn" "defn-" "defmacro" "defmulti" "defmethod" "defprotocol" "defrecord"
    "deftype" "defonce" "definterface" "defstruct"})

(defn defines
  "The name the code `code` defines first, at any depth, or `nil` when it defines nothing.
  It is a reading of the text, so a `(def` inside a string counts too."
  [code]
  (some (fn [[_ head nm]] (when (defining head) nm))
        (re-seq #"\(\s*(def[A-Za-z-]*)\s+(?:\^\S+\s+)*([^\s()\[\]{}]+)" (str code))))

(def warning-kinds
  "The kinds of warning an experiment can get, each `[kind pattern]`, in order."
  [[:bang    #"[\w-]+!"]
   [:write   #"\b(spit|io/copy|make-parents)\b"]
   [:read    #"\b(slurp|io/reader|io/input-stream|line-seq|file-seq|read-all-bytes|read-all-lines)\b"]
   [:network #"(\bjava\.net\b|\bURL\b|\bURI\b|\bSocket\b|HttpClient|\bhttp-?client\b|https?://)"]
   [:env     #"\b(System/getenv|System/getProperty|getenv)\b"]
   [:shell   #"\b(sh|shell|process)\b"]
   [:eval    #"\b(eval|read-string|load-string|load-file|resolve|requiring-resolve|Class/forName)\b"]
   [:delete  #"\bdelete"]
   [:def     #"\(\s*def"]])

(defn warnings
  "What the code `code` may do besides answer, as a list of kinds, see [[warning-kinds]].
  It reads the text, so a warning is no guarantee."
  [code]
  (let [c (str code)]
    (vec (keep (fn [[k re]] (when (re-find re c) k)) warning-kinds))))

(defn- add-experiment
  "Returns the result `r` with `value`, `{:code :why}`, an experiment the call `call` proposes.
  It is a suggestion to `:run`, with its [[warnings]]. Below Code, one that defines
  something is refused, and one that names a file never sent always is, with a note."
  [{spar :spar :as r} call {:keys [code why]}]
  (let [defined (defines code)
        [secret pattern] (privacy/named-in code (get-in spar [:settings :never-send]
                                                        (:never-send sp/default-settings)))]
    (cond
      secret
      (note r :experiment-never-send {:name secret :pattern pattern})

      (and defined (not= :code (:call/level call)))
      (note r :experiment-defines {:name defined :level (:call/level call)})

      :else
      (add r :suggestions {:suggestion/id (talk/next-suggestion-id (:session spar))
                           :suggestion/call (:call/id call) :suggestion/source :move :suggestion/op :run
                           :suggestion/path (:call/scope-path call) :suggestion/text (str code)
                           :suggestion/why why :suggestion/warnings (warnings code)
                           :suggestion/version (:call/version call)}))))

(defn- on-call
  "Returns the result `r` after `f` ran with the session's call that `event` names, if any."
  [{spar :spar :as r} event f]
  (if-let [call (some-> (:session spar) (talk/call-of (:call event)))]
    (f r call)
    r))

(defn- scratch!
  "Returns the result `r` with `f` and `args` applied to the scratch of the call `call`."
  [r call f & args]
  (change-session r #(apply update-in % [:scratch (:call/id call)] f args)))

(defmethod on-event :spar/move [r event]
  (on-call r event #(scratch! %1 %2 assoc :move (keyword (:move event)))))

(defmethod on-event :spar/text [r event]
  (on-call r event #(scratch! %1 %2 update :text str (:text event))))

(defmethod on-event :spar/suggestion-follows [r event]
  (on-call r event #(scratch! %1 %2 assoc :follows? true)))

(defmethod on-event :spar/suggestion [r event]
  (on-call r event #(-> (if (contains? (:suggestion event) :code)
                          (add-experiment %1 %2 (:suggestion event))
                          (add-suggestion %1 %2 (:suggestion event)))
                        (scratch! %2 assoc :suggested? true))))

(defn- add-point
  "Returns the result `r` with `point`, a suggestion of the call `call`.
  A document's point is `{:why :point :edit}`, and one of code `{:why :point :find}`, with
  `:path` for a review of changes."
  [r call {:keys [edit find path] :as point}]
  (add-suggestion r call (merge (or edit {:op "point" :find find :text "" :path path})
                               (select-keys point [:why :point]))))

(defmethod on-event :spar/point [r event]
  (on-call r event #(add-point %1 %2 (:point event))))

;; ── When a reply ends ──────────────────────────────────────────────────

(defn- with-points
  "Returns the result `r` with the points of `value` that did not arrive as events added.
  They are the points of the call `call` after the ones it has."
  [{spar :spar :as r} call value]
  (let [arrived (count (talk/points-of (:session spar) (:call/id call)))]
    (reduce #(add-point %1 call %2) r (drop arrived (:points value)))))

(defmulti ^:private completed
  "Returns the result `r` after the call `call` ended well with `value`, by its recipe."
  (fn [_r call _value _stopped?] (:call/recipe call)))

(defmethod completed :talk [r call value _stopped?]
  (let [id (:call/id call)
        proposed (:suggestion value)
        r (cond-> r
            (and proposed (not (get-in r [:spar :session :scratch id :suggested?])))
            (#(if (contains? proposed :code)
                (add-experiment % call proposed)
                (add-suggestion % call proposed))))
        a (:session (:spar r))
        sc (get-in a [:scratch id])]
    (add r :talk {:turn/role :assistant :turn/call id
                  :turn/move (some-> (or (:move value) (:move sc)) keyword)
                  :turn/text (or (:text value) (:text sc) "")})))

(defn- reviewed
  "Returns the result `r` after the review call `call` ended with `value`.
  Its points become suggestions, and the review a fact."
  [r call value]
  (add (with-points r call value)
       :reviews {:review/call (:call/id call) :review/checks (vec (:checks value))
                 :review/principles (vec (:principles value))}))

(defmethod completed :review [r call value _stopped?]
  (reviewed r call value))

(defmethod completed :review-changes [r call value _stopped?]
  (reviewed r call value))

(defmethod completed :what-next [r call {:keys [done text] :as value} _stopped?]
  (let [{:keys [path] plan-text :text} (:call/plan call)
        {:keys [propose facts]} (plan/answer plan-text value)]
    (-> r
        (cond-> propose
          (add-point call {:why   (str "Step " (:number propose) " done")
                           :point (:reason done)
                           :edit  (assoc (plan/status-edit propose :done) :op "replace" :path path)}))
        (note :what-next (assoc facts :text text)))))

(defmethod completed :blind-spots [r call value stopped?]
  (let [found (blind-spots/fresh (mapv blind-spots/from-reply (:blind-spots value))
                                 (set (:call/known call)) (:call/count call))]
    (cond-> (reduce #(add-point %1 call (blind-spots/point %2)) r found)
      (and (empty? found) (not stopped?)) (note :blind-spots-none {:text (:text value)}))))

(defmethod completed :skeleton [r call value _stopped?]
  (with-points r call value))

(defmethod completed :exit-check [r call value stopped?]
  (cond-> (with-points r call value)
    (not stopped?) finish-exit))

(def ^:private reply-keys
  "The keys of the server's reply to a call that the reply fact keeps, each with its key there."
  {:asked :reply/asked :answered :reply/answered :model :reply/model :usage :reply/usage
   :stop-reason :reply/stop-reason :problem :reply/problem})

(defn- ended
  "Returns the result `r` after the call `call` ended with `reply`, and did not fail.
  See [[completed]]."
  [r call {:keys [value problem stopped sent] :as reply}]
  (let [id (:call/id call)]
    (-> r
        (add :replies (assoc (set/rename-keys (select-keys reply (keys reply-keys)) reply-keys)
                             :reply/call id :reply/stopped (true? stopped)))
        (cond-> problem (note :unusable {:call id :recipe (:call/recipe call)})
                stopped (note :stopped))
        (completed call value (true? stopped))
        ;; an exit check may have closed the session
        (change-session #(-> % (update :scratch dissoc id)
                                       (assoc :last-sent {:call id :body sent}))))))

(defn- failed
  "Returns the result `r` after the call `call` failed with `message`.
  A failed exit check still lets the exit go on."
  [r call message]
  (-> r
      (add :replies (talk/failed-reply call message))
      (note :error {:message message})
      (change-session update :scratch dissoc (:call/id call))
      (cond-> (= :exit-check (:call/recipe call)) finish-exit)))

(defmethod on-reply :spar/call [r req {:keys [status message] :as reply}]
  ;; a call refused for an entry the settings no longer give reads the settings again
  (on-call r {:call (:call req)}
           (fn [r call]
             (send-queued (cond
                            (= :ok status)       (ended r call reply)
                            (= :conflict status) (-> (failed r call message) (send :config {}))
                            :else                (failed r call message))))))

(defmethod on-reply :spar/stop [r _req _reply] r)

;; ── Answers ────────────────────────────────────────────────────────────

(defn- why-not
  "Why the suggestion `id` cannot take the answer `verdict`, as a `:not-answered` note, or `nil`.
  `st` is its status, or `nil` when there is none, and `op` its operation."
  [id st op verdict]
  (let [reason (:status st)]
    (cond
      (nil? st)                             {:id id :reason :unknown}
      (and (= :point op) (= :accepted verdict)) {:id id :reason :point}
      (talk/answers reason)                 {:id id :reason reason}
      (= :pending reason)                   nil
      (= :rejected verdict)                 nil
      :else                                 (merge {:id id :reason reason} (talk/why-not-pending st)))))

(def experiment-limits
  "How much of an experiment's value is printed, and how long it may run, in milliseconds."
  {:length 50 :level 6 :timeout 30000})

(defn- run-experiment
  "Returns the result `r` with the experiment `sugg` accepted, and run.
  It runs in its file's scratch namespace. Without the file in a tab, a note says so."
  [{spar :spar v :view :as r} sugg]
  (let [id (:suggestion/id sugg)
        file (:suggestion/path sugg)
        text (buffer-text v file)
        version (talk/version (:session spar))]
    (if-not text
      (note r :closed {:path file :for :run})
      (-> r
          (add :decisions (talk/decision id :accepted version))
          (note :running-experiment {:id id})
          (send :spar/scratch-ns {:path file :text text :experiment id
                                  :repl (get-in v [:open file :repl])})))))

(defn- confirm-experiment
  "Returns the result `r` with a question that shows the code of the experiment `sugg`.
  It runs only on `:run`, see [[run-experiment]]. Without its file in a tab, a note says so."
  [{v :view :as r} sugg]
  (if (get-in v [:open (:suggestion/path sugg)])
    (effect r [:ask {:kind :spar/experiment :experiment (:suggestion/id sugg)}])
    (note r :closed {:path (:suggestion/path sugg) :for :run})))

(defmethod answer :spar/experiment [{spar :spar :as r} {:keys [experiment]} choice]
  (let [a (:session spar)
        sugg (talk/suggestion a experiment)
        status (some->> sugg (talk/suggestion-status a))
        why (why-not experiment status :run :accepted)]
    (cond
      (= :cancel choice) r
      why                (note r :not-answered why)
      :else              (run-experiment r sugg))))

(defmethod on-reply :spar/scratch-ns [{spar :spar v :view :as r} req {:keys [status message ns form]}]
  (let [a (:session spar)
        sugg (talk/suggestion a (:experiment req))
        path (:path req)]
    (cond
      (or (nil? a) (nil? sugg)) r
      (not= :ok status)         (note r :problem {:message message})
      :else
      (let [text-hash (some-> (buffer-text v path) hash)]
        (-> r
            ;; the scratch namespace first, then the experiment in it, in the same session
            (send :eval {:path path :ns nil :line 1 :code form})
            (effect [:run {:path path :ns ns :code (:suggestion/text sugg)
                           :limits (select-keys experiment-limits [:length :level])
                           :timeout (:timeout experiment-limits)
                           :text-hash text-hash :experiment (:suggestion/id sugg)}])
            (add :runs {:run/suggestion (:suggestion/id sugg) :run/ns ns :run/path path
                        :run/repl (:repl req) :run/thread (:thread/id (threads/current a))}))))))

(defn- accept-in
  "Returns the result `r` with the suggestions `ready` in the file `file` applied, as one change.
  Each of `ready` is `{:suggestion :range}`, and the effect is `[:edit path edits]`. The
  decisions and the note hold `answer`, `:accepted` or `:dismissed`. Without a tab of the
  file, a note says so."
  [{spar :spar v :view :as r} answer file ready]
  (if-let [before (session/text-in (:session spar) (:open v) file)]
    (let [language (if (= :document file) :markdown (get-in v [:open file :language]))
          {:keys [edits ids skipped]} (anchors/edits-for before ready language)
          version (talk/next-version (:session spar))
          r (with-edits r file before edits ids)]
      (cond-> (reduce #(add %1 :decisions (talk/decision %2 answer version)) r ids)
        (seq ids)     (note answer {:ids ids})
        (seq skipped) (note :skipped {:ids skipped})))
    (note r :closed {:path (if (= :document file) (:path (:session spar)) file) :for answer})))

(defn- accept
  "Returns the result `r` with the suggestions `ready` applied, one change for each file.
  `answer` is `:accepted` or `:dismissed`, see [[accept-in]]."
  [r answer ready]
  (reduce (fn [r [path in-file]] (accept-in r answer path in-file))
          r
          (sort-by (comp str key) (group-by (comp :suggestion/path :suggestion) ready))))

(defn- dismiss
  "Returns the result `r` with the blind spots `ready` dismissed, see [[accept-in]].
  Their lines go at the end of the Blind spots section, which is added again when it is gone."
  [{spar :spar v :view :as r} ready]
  (-> r
      (cond-> (session/text-in (:session spar) (:open v) :document) with-blind-spots-section)
      (accept :dismissed ready)))

(defn- make-edits
  "Returns the result `r` with the suggestions `ready` applied by the answer `answer`.
  It is `:accepted` or `:dismissed`, see [[accept]] and [[dismiss]]."
  [r answer ready]
  (case answer
    :accepted  (accept r answer ready)
    :dismissed (dismiss r ready)))

(defn- decline
  "Returns the result `r` with the suggestions of `declined` decided, and a note for each answer.
  `declined` maps an answer to its ids, see [[bare-edit.spar.talk/declined]]."
  [{spar :spar :as r} declined]
  (let [version (talk/version (:session spar))]
    (reduce (fn [r [answer ids]]
              (-> (reduce #(add %1 :decisions (talk/decision %2 answer version)) r ids)
                  (note answer {:ids ids})))
            r
            (sort-by key declined))))

(defn- talk-about
  "Returns the result `r` with the blind spot `id` taken into the talk.
  The developer's message asks about it, with their `reply` at its end when there is one,
  and the blind spot is discussed when the message is sent, see [[deliver]]. For any other
  id, a note says why, and the typed line `text` is given back."
  [{spar :spar :as r} {:keys [id reply text]}]
  (let [a (:session spar)
        s (talk/suggestion a id)
        why (cond
              (nil? s)                                   {:id id :reason :unknown}
              (not (talk/blind-spot? s))                 {:id id :reason :not-blind-spot}
              :else (why-not id (talk/suggestion-status a s) (:suggestion/op s) :rejected))]
    (if why
      (-> r (note :not-answered why) (give-back [text]))
      (deliver r
               [{:message/text (str "Let's talk about the blind spot " (:suggestion/why s) ". "
                                    (:suggestion/point s)
                                    (when reply (str "\n\nMy answer: " reply)))
                 :message/line text
                 :message/blind-spot id}]))))

(defn- answer-ids
  "The ids that the answer `meaning` names, given the session `a`, or the kind of a note.
  The note says why there are none to answer."
  [a {:keys [ids which]}]
  (case which
    :latest  (if-let [call (talk/latest-points a)] (talk/points-of a (:call/id call)) :no-review)
    :blind-spots (or (not-empty (mapv :suggestion/id (talk/open-blind-spots a))) :no-blind-spots)
    :stale   (let [stale (for [s (:suggestions a)
                               :when (= :stale (:status (talk/suggestion-status a s)))]
                           (:suggestion/id s))]
               (if (seq stale) (vec stale) :none-stale))
    :pending (mapv (comp :suggestion/id :suggestion) (talk/pending a))
    ids))

(defn- why-not-kind
  "Why the suggestion `sugg` is not of the kind that takes the answer `meaning`, or `nil`.
  A blind spot takes `:dismissed`, and any other suggestion `:accepted` or `:rejected`. What
  clears suggestions of every kind, `no stale` and `discard`, clears a blind spot too."
  [sugg {:keys [answer which]}]
  (let [blind-spot? (talk/blind-spot? sugg)
        dismissed? (= :dismissed answer)
        clears? (contains? #{:stale :pending} which)]
    (cond
      (and dismissed? (not blind-spot?))              :not-blind-spot
      (and blind-spot? (not dismissed?) (not clears?)) :blind-spot)))

(defn- answered
  "What the answer `meaning` does in the session `a`, as data.
  `meaning` is `{:answer :ids}` or `{:answer :which}`. It returns `{:note kind}` when it
  names no suggestion, or else `{:answer :refused :declined :edits :runs}`, with the answer,
  the `:not-answered` notes of the ids that cannot take it, the ids that `no` declines as a
  map from their answer to them, see [[bare-edit.spar.talk/declined]], the edits it applies,
  each `{:suggestion :range}`, and the experiments it accepts."
  [a {:keys [answer] :as meaning}]
  (let [ids (answer-ids a meaning)]
    (if (keyword? ids)
      {:note ids}
      (let [checked (for [id (distinct ids)
                          :let [sugg (talk/suggestion a id)
                                st (some->> sugg (talk/suggestion-status a))]]
                      {:id id :suggestion sugg :status st
                       :why (or (why-not id st (:suggestion/op sugg) answer)
                                (when-let [reason (why-not-kind sugg meaning)]
                                  {:id id :reason reason}))})
            ok (remove :why checked)
            accepted (if (= :rejected answer) [] ok)
            {runs true edits false} (group-by #(= :run (:suggestion/op (:suggestion %))) accepted)]
        {:answer answer
         :refused (vec (keep :why checked))
         :declined (if (= :rejected answer)
                     (update-vals (group-by (comp talk/declined :suggestion) ok) #(mapv :id %))
                     {})
         :edits (vec (for [{:keys [suggestion status]} edits] {:suggestion suggestion :range (:range status)}))
         :runs (mapv :suggestion runs)}))))

(defn- apply-answer
  "Returns the result `r` after the answer described by `outcome`, see [[answered]].
  An accepted experiment is shown first, see [[confirm-experiment]]."
  [r {kind :note :keys [answer refused declined edits runs]}]
  (if kind
    (note r kind)
    (as-> (reduce #(note %1 :not-answered %2) r refused) r
      (cond-> r
        (seq declined) (decline declined)
        (seq edits)    (make-edits answer edits))
      (reduce confirm-experiment r runs))))

(defn- answer-suggestions
  "Returns the result `r` after the answer `meaning`, see [[answered]].
  A bare yes or no then goes to the model as the next turn, unless a call runs or it
  accepts an experiment. A `discard` at exit ends it as [[finish-exit]] does."
  [{spar :spar :as r} {:keys [said exit] :as meaning}]
  (let [a (:session spar)
        outcome (answered a meaning)]
    (cond-> (apply-answer r outcome)
      (and said (empty? (:runs outcome)) (not (talk/running a))) (say said)
      exit finish-exit)))

;; ── Controls ───────────────────────────────────────────────────────────

(defn- level-step
  "Returns the result `r` with the current thread one level up or down, by `step`.
  `step` is `:more` or `:less`. Past either end, a note says so."
  [r step]
  (let [r (if (threads/current (:session (:spar r)))
            r
            (new-thread r (scope-now (:view r))))
        a (:session (:spar r))
        thread (threads/current a)
        level (threads/current-level a)]
    (if-let [to (threads/moved level step)]
      (-> r
          (add :levels {:level/thread (:thread/id thread) :level/to to})
          (note :level {:level to}))
      (note r :level-end {:level level}))))

(defn- control
  "Returns the result `r` after `meaning`, a control of the pane.
  See [[bare-edit.spar.input/parse]] for the controls."
  [{spar :spar v :view :as r} {:keys [control path] :as meaning}]
  (let [a (:session spar)
        reading (talk/files-now (:reads a))
        never (privacy/never-send (get-in spar [:settings :never-send]
                                          (:never-send sp/default-settings))
                                  path)]
    (case control
      :review  (if-let [why (refusal spar)]
                 (note r :problem {:message why})
                 (if (= :changes (:scope meaning))
                   (review-changes r (:lens meaning))
                   (review-code r (:scope meaning) (:lens meaning))))
      :advice  (advice r (:id meaning))
      :talk-about (talk-about r meaning)
      :send    (send-result r)
      :principles (note r :principles {:stage (assistants/stage (:kind a))})
      :lenses  (if-let [l (if-let [w (:lens meaning)] (lenses/by-word w) (lenses/lens lenses/default-lens))]
                 (note r :lenses {:lens (:lens l)})
                 (note r :unknown-lens {:word (:lens meaning) :words (vec (lenses/words))}))
      :more    (level-step r :more)
      :less    (level-step r :less)
      :new     (new-thread r (scope-now v))
      :pending (note r :pending {:ids (mapv (comp :suggestion/id :suggestion) (talk/pending a))})
      :files   (note r :files {:paths reading})
      :callers (-> r (add :reads {:read/op :callers}) (note :callers-next {}))
      :request (if-let [call (:call (:last-sent a))]
                 (note r :request {:call call})
                 (note r :no-request))
      :read    (cond
                 (not (some #{path} (:paths v))) (note r :no-file {:path path})
                 never                           (note r :never-send {:path path :pattern never})
                 (some #{path} reading)          (note r :reads-already {:path path})
                 :else (-> r
                           (add :reads {:read/op :read :read/path path})
                           (note :reads {:path path})))
      :forget  (if (some #{path} reading)
                 (-> r
                     (add :reads {:read/op :forget :read/path path})
                     (note :forgets {:path path}))
                 (note r :not-reading {:path path})))))

(defmethod run-command :spar/show-principles [{spar :spar :as r} _]
  ;; a note of BareSpar, with no call, so it needs an open session but may come while a reply runs
  (if (:session spar)
    (to-pane (control r {:control :principles}))
    (toast r :info (assistants/nothing-open-text))))

;; ── Typed lines and stop ───────────────────────────────────────────────

(defmethod step :spar/do [{spar :spar :as r} [_ meaning]]
  (if (:session spar)
    (cond
      (:talk meaning)     (say-typed r (:talk meaning))
      (:answer meaning)   (answer-suggestions r meaning)
      (:control meaning)  (control r meaning)
      :else               r)
    r))

(defmethod step :spar/send [{spar :spar :as r} [_ text]]
  (if-let [meaning (when-let [a (:session spar)]
                    (input/interpret text (assoc (talk/input-context a)
                                                 :levels? (assistants/levels? (:kind a)))))]
    (step r [:spar/do meaning])
    r))

(defmethod step :spar/stop [{spar :spar :as r} _]
  (if-let [call (some-> (:session spar) talk/running)]
    (send r :spar/stop {:call (:call/id call)})
    r))

;; ── The pane ───────────────────────────────────────────────────────────

(defmethod step :spar/draft [r [_ text]]
  (change r assoc-in [:pane :draft] text))

(defmethod step :spar/submit [r [_ text]]
  (-> r
      (change assoc-in [:pane :draft] "")
      (step [:spar/send text])))

(defmethod step :spar/recall [{spar :spar :as r} _]
  (let [said (last (filter #(= :developer (:turn/role %)) (:talk (:session spar))))]
    (if (and said (= "" (get-in spar [:pane :draft])))
      (change r assoc-in [:pane :draft] (:turn/text said))
      r)))

(defmethod step :spar/minimize [r _]
  (change r update-in [:pane :minimized?] not))

(defmethod step :spar/position [r [_ position]]
  (change r assoc-in [:pane :position] position))

(defmethod step :spar/unfold [r [_ id]]
  (change r update-in [:pane :unfolded]
          #(if (contains? % id) (disj % id) (conj (or % #{}) id))))

(defmethod step :spar/document [{spar :spar :as r} _]
  (let [a (:session spar)]
    (if-let [path (or (:path a) (some-> (threads/current a) :thread/scope :path))]
      (effect r [:open path nil])
      r)))

(defmethod step :spar/goto [{spar :spar v :view :as r} [_ id]]
  ;; where its start is now, also for a stale suggestion, as its chip in the file
  (let [a (:session spar)
        sugg (talk/suggestion a id)
        path (:suggestion/path sugg)
        from (some-> sugg (anchors/point-now (talk/changes-of a path)))
        text (session/text-in a (:open v) path)]
    (cond
      (nil? sugg)        r
      (= :document path) (effect r [:open (:path a) (when (and from text) (line-of text from))])
      (and from text)    (effect r [:open path (line-of text from)])
      ;; a file in no tab: its line in the text the suggestion's call saw, where it still is
      :else              (let [seen (get-in (talk/call-of a (:suggestion/call sugg)) [:call/code path])]
                           (effect r [:open path (if (and seen from) (line-of seen from) 1)])))))
