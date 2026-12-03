(ns bare-edit.spar.steps
  "What the assistant does on each event, as one function, [[step]], of the page's result.
  BareEdit hands it every event named in the `spar` namespace. Its own commands come as
  `[:spar/command command]`, see [[run-command]], the replies to its requests as
  `[:spar/reply req reply]`, see [[on-reply]], the server's events for it as
  `[:spar/event event]`, see [[on-event]], and the answers to its questions as
  `[:spar/answered question choice]`, see [[answer]]. The editor tells it what happened
  to it as events too:

  - `[:spar/renamed from to]` a file was renamed, see [[bare-edit.spar.session/renamed]].
  - `[:spar/evaluated evaluation]` an evaluation ended, see
    [[bare-edit.spar.session/evaluation-ended]].
  - `[:spar/disconnected]` the server went away, so the running call failed.
  - `[:spar/settings settings]` BareSpar's settings arrived.
  - `[:spar/observe by]` an event happened, so the session counts what changed in the
    files it watches, see [[bare-edit.spar.session/observed]]. `by` is who made any
    change, `:developer` or `:disk`.

  Its pane sends the rest:

  - `[:spar/send text]` handles a line typed in the pane: an answer to suggestions,
    a control of the pane, or talk for the model, see [[bare-edit.spar.input]]. It
    reads what the line means now, and does that as `:spar/do` does.
  - `[:spar/do meaning]` does what `meaning` says, a value that
    [[bare-edit.spar.input/interpret]] returns, such as `{:control :pending}`. A
    control that knows its meaning sends it here, not as text.
  - `[:spar/stop]` stops the running reply.
  - `[:spar/draft text]` stores the text in the input box, `[:spar/submit]`
    empties the box and handles its text as `:spar/send` does, and
    `[:spar/recall]` puts the last message to the model back in an empty box.
  - `[:spar/minimize]` minimizes the pane to its bar, or restores it, and
    `[:spar/position position]` stores the height the pane was dragged to.
  - `[:spar/unfold id]` shows the whole change of the suggestion `id`, or folds it.
  - `[:spar/goto id]` shows the suggestion `id` in the document, and
    `[:spar/document]` shows the document.

  Every step adds facts to the session and computes the rest, see
  [[bare-edit.spar.talk]]. A note is data, see [[bare-edit.spar.notes]]. Nothing
  here touches the page or the socket."
  (:require [bare-edit.editor :as editor]
            [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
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
            [bare-edit.steps :as steps]
            [clojure.string :as str]))

(def continue-words
  "The developer's words that continue a session on a document that exists."
  "Where were we?")

(def next-step-words
  "The developer's words that Suggest next step sends, as a turn of the talk."
  "Suggest a next step.")


(def pane-defaults
  "How the pane shows when a session starts.
  It is open, at its default height, with an empty input box and every change folded.
  `:position` is where the split between the editor and the pane sits, in percent from
  the top."
  {:minimized? false :position 65 :draft "" :unfolded #{}})

;; ── Entry points ───────────────────────────────────────────────────────

(defmulti step
  "Returns the page's result `r` after BareSpar's `event`, dispatched on its first element.
  The events are listed in this namespace's docstring. `r` holds `:view`, the editor as
  the event found it, a value BareEdit makes: `{:open :active :paths :connected?
  :last-evaluation}`, the open files as `{path {:text :language :repl :forms}}`, where
  `:forms` are the ranges of the top-level forms, absent from a text the step wrote until
  the editor parses it, the active tab as
  `{:path :selection [from to]}`, the project's paths, whether the server is connected, and
  the latest evaluation that ended. BareSpar reads the editor only there. A step sees the
  editor as it was when its event came, and what it changes itself only as it records
  it: a file it makes, or a text it changes, it puts in its own view, see
  [[with-made-file]] and [[with-written-text]]."
  (fn [_r event] (first event)))

(defmulti run-command
  "Returns the result `r` after BareSpar's `command`.
  It is dispatched on `:start` or `:exit` for a command that starts or ends an
  assistant, which names its kind, and otherwise on the command's `:id`."
  (fn [_r command]
    (cond (:start command) :start
          (:exit command)  :exit
          :else            (:id command))))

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
  (steps/change r session/updated session/renamed from to))

(defmethod step :spar/evaluated [r [_ evaluation]]
  (steps/change r session/updated session/evaluation-ended evaluation))

(defmethod step :spar/disconnected [r _]
  (steps/change r session/updated session/ended-running "Disconnected before the reply came."))

(defmethod step :spar/observe [{v :view :as r} [_ by]]
  (steps/change r session/updated session/observed (:open v) by))

(defmethod step :spar/settings [r [_ settings]]
  (steps/change r assoc-in [:spar :settings] settings))

;; ── Small helpers ──────────────────────────────────────────────────────

(defn- add
  "Returns the result `r` with `fact` added to the session's list `k`."
  [r k fact]
  (steps/change r session/updated session/add-fact k fact))

(defn- note
  "Returns the result `r` with a note of the kind `kind` in the pane, holding `values`."
  ([r kind] (note r kind nil))
  ([r kind values]
   (add r :notes (assoc values :kind kind))))

(defn- privacy
  "Returns the result `r` with the privacy note, unless the page has shown it already."
  [{s :state :as r}]
  (if (get-in s [:spar :privacy-noted?])
    r
    (-> r (steps/change assoc-in [:spar :privacy-noted?] true) (note :privacy))))

(defn- begin
  "Returns the result `r` with a session on the document `path`, of the kind `kind`, begun.
  Its pane opens. `text` is the document's text now, from which the session counts its
  changes. The privacy note comes first, once per page."
  [r kind path text]
  (-> r
      (steps/change assoc-in [:spar :session] (session/start kind path text))
      (steps/change assoc-in [:spar :pane] pane-defaults)
      privacy))

(defn- to-pane
  "Returns the result `r` with the keyboard focus going to the pane's input box.
  A command of the session ends with it, so what is typed next, such as an answer, goes
  to the pane and not into the document."
  [r]
  (update r :fx conj [:focus-assistant]))

(defn- end
  "Returns the result `r` with the session, its pane and the questions about its experiments gone."
  [r]
  (steps/change r #(-> %
                       (update :spar dissoc :session :pane)
                       (update :questions (fn [qs] (filterv (fn [q] (not= :spar/experiment (:kind q))) qs))))))

(defn- close-session
  "Returns the result `r` with the session ended.
  Its document is saved first when it has unsaved changes. The scratch namespaces its
  experiments ran in are removed from the Clojure REPL. ClojureScript cannot remove a
  namespace, so they stay there until the page reloads."
  [{s :state :as r}]
  (let [id (session/buffer-id s)
        scratch (distinct (for [{:keys [ns path repl]} (:runs (session/of s))
                                :when (= :clj repl)]
                            [ns path]))]
    (-> r
        (cond-> (some-> (get-in s [:buffers id]) steps/unsaved?) (steps/save-buffer id))
        (#(reduce (fn [r [ns path]] (steps/send r :eval {:path path :ns nil :line 1 :code (str "(remove-ns '" ns ")")}))
                  % scratch))
        end)))

(defn- call-of
  "The call with the id `id` in the session `a`, or `nil`."
  [a id]
  (first (filter #(= id (:id %)) (:calls a))))

(defn- move-suggestion
  "The id of the suggestion that the move of the call `call-id` made in the session `a`, or `nil`."
  [a call-id]
  (:id (first (filter #(and (= call-id (:call %)) (= :move (:source %))) (:suggestions a)))))

;; ── Talk ───────────────────────────────────────────────────────────────

(defn- pending-part
  "The pending suggestions of the session `a`, short, as a call sends them."
  [a]
  (vec (for [{:keys [suggestion]} (talk/pending a)]
         (select-keys suggestion [:id :op :section :text]))))

(defn provider-now
  "The provider entry that calls go to now, from the server's settings in the state `s`.
  It is the whole entry, as the server resolved it, or `nil` until the settings arrive."
  [s]
  (let [{:keys [provider providers]} (get-in s [:spar :settings])]
    (get providers provider)))

(defn- request-of
  "What a new request sends of the past, for the rule on provider data.
  `prompt` is the system prompt of its recipe, `from` its cut, and `provider` the entry it
  goes to. See [[bare-edit.spar.talk/earlier-turns]]."
  [prompt from provider]
  {:prompt prompt :from from :provider (:name provider) :model (:model provider)})

(defn- cannot-call
  "Why no call can be sent from the state `s` now, as `[kind values]` of a note, or `nil`.
  `v` is the view of the editor. A document assistant needs its document open, and a call
  needs the connection and the server's settings, which arrive with it."
  [s v]
  (cond
    (let [a (session/of s)] (and (assistants/document (:kind a)) (nil? (session/text-in a (:open v) :document))))
    [:closed {:path (:path (session/of s)) :for :talk}]

    (or (not (:connected? v)) (nil? (provider-now s)))
    [:not-connected nil]))

(defn- next-call
  "The key the next call of BareSpar's gets, in the page state `s`.
  BareSpar names its calls itself, from 1, for as long as the page lives, so no key is
  used twice, not even by a later session. The key is `:next-call` of BareSpar's value."
  [s]
  (get-in s [:spar :next-call] 1))

(defn- call-model
  "Returns the result `r` with a call of `recipe` sent, and recorded as a fact.
  The call's id is BareSpar's own key for it, see [[next-call]], which the request carries
  as `:call`, so the server names its events with it and its reply's request holds it. The call
  carries the provider entry it goes to, see [[provider-now]], and the server checks it
  against its settings. A recipe that sends the talk sends it from the cut, at the entry's
  talk limit, see [[bare-edit.spar.talk/next-from]]. `parts-of` makes the parts from
  `{:a :from :document :files :provider}`, and `extra` holds more keys for the call, such
  as a review's `:scope`."
  [{s :state v :view :as r} recipe parts-of extra]
  (let [a (session/of s)
        id (next-call s)
        provider (provider-now s)
        limit (:talk-limit provider)
        from (if (get-in talk/roles [recipe :sends-talk?]) (talk/next-from a limit id) id)
        document (session/text-in a (:open v) :document)
        files (talk/files-now (:reads a))]
    (-> r
        (steps/change assoc-in [:spar :next-call] (inc id))
        (add :calls (merge extra {:id id :recipe recipe :version (talk/version a) :document document
                                  :files files :from from :provider provider}))
        (steps/send :spar/call {:call id :assistant (:kind a) :recipe recipe :provider provider
                                     :parts (parts-of {:a a :from from :document document :files files
                                                       :provider provider})}))))

(defn- talk-parts
  "The parts of a talk call that says `text`, from what [[call-model]] gives."
  [text {:keys [a from document files provider]}]
  {:talk     (vec (talk/earlier-turns a (request-of :talk from provider) identity))
   :result   (talk/last-result a)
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
  `file` is the file as the view holds it, `{:text :forms}`. It is `{:path :from :to :text
  :name :lines}`, see [[bare-edit.spar.scope/scope-of]], where `:name` is the var the form
  that holds it defines, when it is a `def` form, and `:lines` is `[from to]`, numbers
  from 1."
  [path {doc :text forms :forms} from to]
  (let [{:keys [from to text form]} (scope/scope-of doc forms from to)]
    {:path path :from from :to to :text text
     :name (threads/defined-name form)
     :lines [(line-of doc from) (line-of doc to)]}))

(defn- scope-now
  "What a question asked now is about, from the open tab in the view `v`, or `nil`.
  It is the selection, or else the top-level form at the cursor, or else the cursor's
  place, see [[scope-in]]."
  [v]
  (let [{:keys [path selection]} (:active v)]
    (when-let [file (get-in v [:open path])]
      (let [[from to] selection]
        (scope-in path file from to)))))

(defn- new-thread
  "Returns the result `r` with a new thread about `scope`, at Direction, and a note that says so.
  `extra` holds more keys of the thread, such as the `:point` it gives advice on, so the
  fact is whole when it is added."
  ([r scope] (new-thread r scope nil))
  ([r scope extra]
   (let [id (inc (count (:threads (session/of (:state r)))))]
     (-> r
         (add :threads (merge extra {:id id :scope scope}))
         (note :new-thread (select-keys scope [:name :path]))))))

(defn- with-thread
  "Returns the result `r` with a thread for a question about `scope`.
  The current thread goes on when the scope is about the same thing, see
  [[bare-edit.spar.threads/same?]], or when there is no scope. Otherwise a new one starts."
  [r scope]
  (let [t (threads/current (session/of (:state r)))]
    (if (and t (or (nil? scope) (threads/same? (:scope t) scope)))
      r
      (new-thread r scope))))

(defn- open-buffers
  "The text of each file of the paths `paths` that is open in the view `v`, by path.
  A call sends these, so a file with unsaved edits goes as the developer sees it."
  [v paths]
  (into {} (for [path (set (remove nil? paths))
                 :let [text (get-in v [:open path :text])]
                 :when text]
             [path text])))

(defn- evaluation-parts
  "The evaluations of the thread `thread-id` in the session `a`, as a call sends them.
  Each is a value: its `:repl`, `:path`, `:status`, `:form` and result, and `:older`,
  whether its file has changed since it ran: `true` when the view `v` shows the file with
  another text, `false` when with the same, and `:unknown` when no tab holds it. The
  file's text is hashed as BareEdit hashed it when it evaluated. The server words them."
  [v a thread-id]
  (vec (for [{:keys [path text-hash] :as e} (:evaluations a)
             :when (= thread-id (:thread e))
             :let [now (some-> (get-in v [:open path :text]) hash)]]
         (assoc (select-keys e [:repl :path :status :form :value :out :err :message])
                :older (cond (nil? now) :unknown
                             (= now text-hash) false
                             :else true)))))

(defn- coding-reads
  "What a coding call about `scope` reads, in the view `v`, with the read files `files`.
  It is `{:read :buffers}`: under `:read` the paths the server reads, the scope's file and
  the files read, and under `:buffers` the text of each open buffer among those, the
  documents and the dependency files of the coding assistant, which the server takes over
  the disk."
  [v scope files]
  {:read    {:source (:path scope) :files files}
   :buffers (open-buffers v (concat [(:path scope)]
                                    (vals (assistants/document-paths :coding documents/kinds))
                                    (get-in assistants/assistants [:coding :deps])
                                    files))})

(defn- coding-parts
  "The parts of a coding chat call that says `text` about `scope`, in the view `v`.
  `scope` is what the question is about as it is now, not as it was when its thread
  started. The parts name it, the thread's level, what became of the latest reply's
  suggestion, as the document chat says it, the thread's evaluations, see
  [[evaluation-parts]], and under `:read` the paths the server
  reads: the scope's file and the files read. The server also reads the dependencies and
  the spec, and takes the text of an open buffer over the disk, so the call is the files
  as the developer sees them now, see [[coding-reads]]."
  [v text scope {:keys [a from files provider]}]
  (let [thread (threads/current a)
        level (threads/level-info (threads/level a (:id thread)))]
    (merge {:talk        (vec (talk/earlier-turns a (request-of :talk from provider) identity))
            :result      (talk/last-result a)
            :text        text
            :level       (:title level)
            :evaluations (evaluation-parts v a (:id thread))
            :focus  (some-> scope (select-keys [:path :lines :name :text]) (update :name #(or % "")))}
           (coding-reads v scope files))))

(defn- talk-call
  "Returns the result `r` with a talk call that says `text`, about `scope`, sent.
  It has the parts its assistant needs: a document's, or code's, see [[coding-parts]]. A
  coding call at the Code level, the only one whose reply may hold an edit, keeps the code
  it sent as `:code`, `{path text}`, and the scope's `:range` in it, where the edit is placed, and the
  session watches that file from then on, so the edits made since are followed. Every
  coding call keeps its `:scope-path` and `:level`, which an experiment it proposes needs,
  see [[add-experiment]]."
  [{s :state v :view :as r} text scope]
  (if (assistants/levels? (:kind (session/of s)))
    (let [a (session/of s)
          code (get-in v [:open (:path scope) :text])
          code? (= :code (threads/level a (:id (threads/current a))))]
      (-> r
          (cond-> code? (steps/change session/updated session/watching (:path scope) code))
          (call-model :talk #(coding-parts v text scope %)
                      (cond-> {:scope-path (:path scope)
                               :level      (threads/level a (:id (threads/current a)))}
                        (and code? code) (assoc :code  {(:path scope) code}
                                                 :range [(:from scope) (:to scope)])))))
    (call-model r :talk #(talk-parts text %) nil)))

(defn- say
  "Returns the result `r` after the developer said `text` to the model.
  In an assistant whose questions are about code, the question is about `given-scope`, or
  when it is `nil`, about what the open tab shows now, see [[scope-now]]. While a reply runs,
  the text waits, after any text that waits already. When no call can be sent, a note
  says why, see [[cannot-call]]."
  ([r text] (say r text nil))
  ([{s :state v :view :as r} text given-scope]
  (let [a (session/of s)]
    (if (talk/running a)
      (steps/change r session/updated assoc :queued (str/join "\n\n" (remove nil? [(:queued a) text])))
      (if-let [[kind values] (cannot-call s v)]
        (note r kind values)
        (let [scope (when (assistants/levels? (:kind a)) (or given-scope (scope-now v)))]
          (-> r
              (cond-> (assistants/levels? (:kind a)) (with-thread scope))
              (add :talk (cond-> {:role :developer :call (next-call s) :text text}
                           scope (assoc :scope scope)))
              (talk-call text scope))))))))

(defn- send-queued
  "Returns the result `r` with the waiting message sent, when there is one."
  [{s :state :as r}]
  (if-let [text (:queued (session/of s))]
    (-> r (steps/change session/updated assoc :queued nil) (say text))
    r))

;; ── Commands ───────────────────────────────────────────────────────────

(defn- open-markdown
  "The open tab of the view `v` as `{:path :text}`, when it holds a Markdown file, or `nil`."
  [v]
  (let [path (:path (:active v))
        {:keys [text language]} (get-in v [:open path])]
    (when (= :markdown language)
      {:path path :text text})))

(defn- open-document
  "The path and text of the open tab of the view `v`, when it is of the kind `kind`.
  It must be a Markdown file whose headings are those of the kind, see
  [[bare-edit.spar.documents/of-kind?]]. Returns `[path text]` or `nil`."
  [v kind]
  (let [{:keys [path text]} (open-markdown v)]
    (when (and path (documents/of-kind? kind text))
      [path text])))

(defn- start
  "Returns the result `r` with the assistant `assistant` started, from the open tab.
  An assistant bound to no document, the coding assistant, opens its pane at once. For a
  document assistant, when the open tab holds a document of the assistant's kind, the session continues it at
  once, a note says so, and \"Where were we?\" goes to the model. Otherwise the path of a
  new document is asked for. The question keeps as `:starts-from` the document in the open
  tab when it is of the kind the new one starts from, and as `:passed-over` any other
  Markdown file there, so the dialog can say why it was not continued. With a session
  open, a toast says so."
  [{s :state v :view :as r} assistant]
  (if-let [open (session/of s)]
    (steps/toast r :info (assistants/open-text (:kind open)))
    (let [document (assistants/document assistant)]
      (cond
        (nil? document)
        (-> r
            (begin assistant nil nil)
            (note (get-in assistants/assistants [assistant :opening]))
            to-pane)

        :else
        (if-let [[path text] (open-document v document)]
        (-> r
            (begin assistant path text)
            (note :continuing {:path path})
            (say continue-words)
            to-pane)
        (let [[from] (when-let [from-kind (get-in documents/kinds [document :starts-from])]
                       (open-document v from-kind))
              passed-over (when-not from (:path (open-markdown v)))]
          ;; a document is Markdown, so the dialog takes a Markdown path only
          (steps/change r steps/ask (cond-> {:kind :spar/new-document :assistant assistant
                                             :path (get-in documents/kinds [document :default-path])
                                             :language :markdown}
                                      from        (assoc :starts-from from)
                                      passed-over (assoc :passed-over passed-over)))))))))

(defn- skeleton
  "Returns the result `r` with a new document started from the document `from`, or from nothing.
  With `from`, the model reads it, as a `read` would, a note says so, and one call proposes
  what fills the new document from it, as points. Without, a note says it starts empty."
  [r from]
  (if-not from
    (note r :starting-empty {:document (assistants/document (:kind (session/of (:state r))))})
    (let [r (-> r
                (add :reads {:op :read :path from})
                (note :starting-from {:path from}))]
      (if-let [[kind values] (cannot-call (:state r) (:view r))]
        (note r kind values)
        (call-model r :skeleton
                    (fn [{:keys [files document]}] {:read {:files files} :document document})
                    nil)))))

(defmethod run-command :start [r command]
  (start r (:start command)))

(defn- with-written-text
  "Returns the result `r` with the text `text` this step wrote to `path` in its view.
  A view is the editor as the event found it, and a step sees what it wrote from then on,
  as a database value with the transaction's own writes in it: the view stays the
  event's, plus what the step did. What the step reads after it, such as the document a
  call sends, is then the text the step made. The file's forms are not known until the
  editor parses the new text, so it has no `:forms`."
  [r path text]
  (update-in r [:view :open path] #(-> % (assoc :text text) (dissoc :forms))))

(defn- with-made-file
  "Returns the result `r` with the file `path` this step made, in `language`, in its view.
  The file holds `text`, see [[with-written-text]]. It is evaluated by no REPL, since
  BareSpar makes documents only."
  [r path language text]
  (-> r
      (assoc-in [:view :open path] {:language language :repl nil})
      (with-written-text path text)))

(defmethod answer :spar/new-document [r {:keys [assistant path language starts-from]} choice]
  (case choice
    :start  (let [document (assistants/document assistant)
                  text (documents/markdown document)
                  state (editor/new-state text language)
                  r (-> r
                        (steps/change steps/add-buffer {:path path :disk-text "" :disk-version :absent
                                                        :state state})
                        (with-made-file path language text))]
              (-> r
                  (steps/save-buffer (get-in r [:state :active]))
                  (begin assistant path text)
                  (note (get-in assistants/assistants [assistant :opening]))
                  (cond-> (get-in documents/kinds [document :starts-from]) (skeleton starts-from))
                  to-pane))
    :cancel r))

(defn- file-scope
  "The whole file in the open tab of the view `v`, as a scope, or `nil` without one.
  It names no var, see [[scope-now]]."
  [v]
  (let [path (:path (:active v))]
    (when-let [text (get-in v [:open path :text])]
      {:path path :from 0 :to (count text) :text text :name nil
       :lines [1 (line-of text (count text))]})))

(defn- review-code
  "Returns the result `r` with a review of code sent, through a lens, of a scope.
  `scope` is `:file` for the whole file in the open tab, or `nil` for the selection or the
  form at the cursor, see [[scope-now]]. `word` names the lens, see
  [[bare-edit.spar.lenses/by-word]], or is `nil` for the default one. A word that
  names no lens gets a note that lists the words. The call keeps the code it sent and the
  scope's range, where its points are placed, and the session watches the file."
  [{s :state v :view :as r} scope word]
  (let [lens (if word (lenses/by-word word) (lenses/lens lenses/default-lens))
        scope (if (= :file scope) (file-scope v) (scope-now v))
        code (get-in v [:open (:path scope) :text])]
    (cond
      (nil? lens)
      (note r :unknown-lens {:word word :words (vec (lenses/words))})

      (or (nil? code) (threads/blank-scope? scope))
      (note r :no-code)

      :else
      (if-let [[kind values] (cannot-call s v)]
        (note r kind values)
        (-> r
            (steps/change session/updated session/watching (:path scope) code)
            (note :reviewing (merge {:lens (:lens lens)} (select-keys scope [:name :path])))
            (call-model :review
                        (fn [{:keys [files]}]
                          (merge {:lens  (name (:lens lens))
                                  :focus (-> scope (select-keys [:path :lines :name :text]) (update :name #(or % "")))}
                                 (coding-reads v scope files)))
                        {:code     {(:path scope) code}
                         :range    [(:from scope) (:to scope)]
                         :lens     (:lens lens)
                         :scope-of (select-keys scope [:name :path])}))))))

(defn- review-changes
  "Returns the result `r` asking the server what changed since the last commit, to review it.
  `word` names the lens, as for [[review-code]]. The review is sent when the changes
  arrive, see the reply to `:git/changes`, `:spar/changes`."
  [{s :state v :view :as r} word]
  (let [lens (if word (lenses/by-word word) (lenses/lens lenses/default-lens))]
    (cond
      (nil? lens)
      (note r :unknown-lens {:word word :words (vec (lenses/words))})

      (cannot-call s v)
      (let [[kind values] (cannot-call s v)] (note r kind values))

      :else
      (steps/send r :git/changes {} {:lens (:lens lens) :reply-as :spar/changes}))))

(defmethod on-reply :spar/changes [{s :state v :view :as r} req {:keys [status message paths diff texts]}]
  (let [a (session/of s)
        paths (vec paths)]
    (cond
      (nil? a)          r
      (not= :ok status) (note r :problem {:message message})
      (empty? paths)    (note r :no-code-changes)
      :else
      ;; the changed files as the developer sees them: an open buffer over the disk
      (let [texts (merge texts (open-buffers v paths))
            k (:lens req)
            watch (fn [a] (reduce (fn [a p] (session/watching a p (get-in v [:open p :text]))) a paths))]
        (-> r
            (steps/change session/updated watch)
            (note :reviewing {:lens k :changes (count paths)})
            (call-model :review-changes
                        (fn [{:keys [files]}]
                          {:lens        (name k)
                           :commit-diff diff
                           :read        {:files (vec (distinct (concat paths files)))}
                           :buffers     texts})
                        {:code texts :lens k :scope-of {:changes (count paths)}}))))))

(defn- send-result
  "Returns the result `r` with the latest evaluation that ended sent to the assistant.
  It becomes an evaluation fact of the current thread, which starts about what the open
  tab shows when there is none yet, so the thread's later calls send it. Its value, output
  and error are cut, see [[bare-edit.spar.talk/cut]], and a note shows what went. Without an evaluation that
  has ended, a note says there is nothing to send."
  [{s :state v :view :as r}]
  (if-let [entry (:last-evaluation v)]
    (let [r (if (threads/current (session/of s)) r (new-thread r (scope-now v)))
          a (session/of (:state r))
          fact {:id        (inc (count (:evaluations a)))
                :thread    (:id (threads/current a))
                :source    :sent
                :repl      (:repl entry)
                :path      (:path entry)
                :text-hash (:text-hash entry)
                :form      (:form entry)
                :status    (:status entry)
                :value     (some-> (:value entry) talk/cut)
                :out       (some-> (:out entry) talk/cut)
                :err       (some-> (:err entry) talk/cut)
                :message   (:message entry)}]
      (-> r
          (add :evaluations fact)
          (note :sent-result (select-keys fact [:form :status :value :err :message]))))
    (note r :nothing-to-send)))

(defn- advice
  "Returns the result `r` with a new thread about the point `id` of a review of code.
  The thread is about the point's code, where it is now, and starts at Direction, and the
  developer's request for help with the point goes to the model. The point's code is
  selected in its file, to show it. A point that is not in
  code, or whose file is in no tab, gets a note that says why."
  [{s :state v :view :as r} id]
  (let [a (session/of s)
        sugg (talk/suggestion a id)
        file (:file sugg)
        buffer (when (string? file) (session/buffer-of s file))
        state (session/state-of s file)
        open (get-in v [:open file])
        [from to] (or (:range (talk/anchor-of a sugg))
                      (some-> (anchors/point-now sugg (talk/changes-of a file)) (#(vector % %))))]
    (cond
      (or (nil? sugg) (not (string? file)))
      (note r :not-answered {:id id :reason :unknown})

      (or (nil? open) (nil? from))
      (note r :closed {:path file :for :advice})

      :else
      (let [scope (scope-in file open from to)]
        (-> r
            ;; the selection shows the point, and the scope says what the thread is about
            (steps/change #(-> %
                               (assoc :active buffer)
                               (assoc-in [:buffers buffer :state] (editor/with-selection state from to))))
            (new-thread scope {:point id})
            (say (str "Help me with point " id ": " (:point sugg)) scope))))))

(defn- refusal
  "Why a command of the session cannot run in the state `s` now, as a sentence, or `nil`.
  It needs an open session, and no call that runs."
  [s]
  (cond
    (nil? (session/of s))           (assistants/nothing-open-text)
    (talk/running (session/of s))   "A reply is still running. Wait for it, or stop it with Esc."))

(defn- with-session
  "Returns the result `r` after `f`, or with a toast when the session's commands cannot run.
  See [[refusal]]. The focus then goes to the pane, see [[to-pane]]."
  [{s :state :as r} f]
  (if-let [why (refusal s)]
    (steps/toast r :info why)
    (to-pane (f r))))

(def ^:private document-assistants
  "Where the commands of a document work: an assistant bound to a document.
  `:fits?` tells it by its kind, and `:where` says so of a command's label, see
  [[with-session-in]]."
  {:fits? (comp some? assistants/document) :where assistants/document-only-text})

(def ^:private coding-assistants
  "Where the commands about code work: an assistant whose questions are about code."
  {:fits? assistants/levels? :where #(str % " works in the coding assistant.")})

(defn- with-session-in
  "Returns the result `r` after `f`, as [[with-session]] does, in the assistants `in` only.
  `in` is `{:fits? :where}`, such as [[coding-assistants]]. In another assistant a toast
  says where the command labelled `label` works."
  [{s :state :as r} {:keys [fits? where]} label f]
  (if (and (session/of s) (not (fits? (:kind (session/of s)))))
    (steps/toast r :info (where label))
    (with-session r f)))

(defmethod run-command :spar/suggest-next-step [r command]
  (with-session-in r document-assistants (:label command) #(say % next-step-words)))

(defn- review
  "Returns the result `r` with a review of the document sent, of `scope`, `:changes` or `:whole`.
  A review of the changes sends the diff from the document the latest review read. With no
  review yet, it reviews the whole document. When nothing changed since, a note says so
  and nothing is sent."
  [{s :state v :view :as r} scope]
  (let [a (session/of s)
        latest (talk/latest-review a)
        scope (if latest scope :whole)
        base (some->> latest :call (call-of a) :document)
        doc (session/text-in a (:open v) :document)
        changes (when (and (= :changes scope) doc)
                  (diff/text base doc))]
    (if-let [[kind values] (cannot-call s v)]
      (note r kind values)
      (if (and (= :changes scope) (nil? changes))
        (note r :no-changes)
        (call-model r :review
                    (fn [{:keys [document files]}]
                      {:scope (name scope) :read {:files files} :document document :diff changes})
                    {:scope scope})))))

(defmethod run-command :spar/review-this [r command]
  (with-session-in r coding-assistants (:label command) #(review-code % nil nil)))

(defn- what-next
  "Returns the result `r` asking the server for the plan and the spec, for What next.
  Both are read at the default paths the open assistant names, see
  [[bare-edit.spar.assistants/document-paths]], and the request holds them, plan first. The
  call is sent when they arrive, see the reply to `:spar/what-next`, since the plan
  decides whether there is anything to ask, and BareSpar places a done step in it."
  [{s :state v :view :as r}]
  (if-let [[kind values] (cannot-call s v)]
    (note r kind values)
    (let [{:keys [plan spec]} (assistants/document-paths (:kind (session/of s)) documents/kinds)]
      (steps/send r :read {:paths [plan spec] :known {}} {:reply-as :spar/what-next}))))

(defmethod run-command :spar/what-next [r command]
  (with-session-in r coding-assistants (:label command) what-next))

(defmethod on-reply :spar/what-next [{s :state v :view :as r} req {:keys [status files message]}]
  ;; the paths as the request asked for them, so the reply is read against its own question
  (let [[plan spec] (:paths req)
        ;; the plan and the spec as the developer sees them: an open buffer over the disk
        texts (merge (into {} (for [[path {:keys [text version]}] files
                                    :when (not= :absent version)]
                                [path text]))
                     (open-buffers v [plan spec]))
        plan-text (get texts plan)]
    (cond
      (nil? (session/of s))           r
      (not= :ok status)               (note r :problem {:message message})
      (nil? plan-text)                (note r :no-plan {:path plan :spec? (contains? texts spec)})
      (empty? (plan/steps plan-text)) (note r :no-steps {:path plan})
      :else
      (-> r
          (steps/change session/updated session/watching plan (get-in v [:open plan :text]))
          (note :checking-plan {:path plan})
          (call-model :what-next
                      (fn [{:keys [files]}] {:read {:files files} :buffers texts})
                      {:code {plan plan-text} :plan {:path plan :text plan-text}})))))

(defmethod run-command :spar/review-changes [r command]
  (with-session-in r document-assistants (:label command) #(review % :changes)))

(defmethod run-command :spar/review-document [r command]
  (with-session-in r document-assistants (:label command) #(review % :whole)))

(defn- finish-exit
  "Returns the result `r` with the session closed, or with the exit question.
  The session closes when nothing is pending. Otherwise the question is a note, see
  [[bare-edit.spar.talk/exit-outcome]]."
  [{s :state :as r}]
  (let [outcome (talk/exit-outcome (session/of s))]
    (if (= :close outcome)
      (close-session r)
      (note r :exit-question outcome))))

(defn- exit-session
  "Returns the result `r` with the session of the assistant `assistant` exiting.
  See [[finish-exit]]. It first asks the model what the chat found that the document lacks. A session of
  another assistant is not ended: the toast names its own exit command."
  [r assistant]
  (with-session r
    (fn [{s :state v :view :as r}]
      (let [open (:kind (session/of s))]
        (cond
          (not= assistant open)
          (steps/toast r :info (assistants/open-text open))

          ;; with no document there is nothing to add to, with no talk there is nothing to
          ;; check, and without a call the exit goes on with what the session holds
          (or (nil? (assistants/document open))
              (empty? (talk/talk-calls (session/of s)))
              (cannot-call s v))
          (finish-exit r)

          :else
          (call-model r :exit-check
                      (fn [{:keys [a from document provider]}]
                        {:talk     (vec (talk/earlier-turns a (request-of :exit-check from provider) identity))
                         :document document
                         :pending  (pending-part a)})
                      nil))))))

(defmethod run-command :exit [r command]
  (exit-session r (:exit command)))

;; ── While a reply arrives ──────────────────────────────────────────────

(defn- add-suggestion
  "Returns the result `r` with `value`, an edit that the call `call` suggests.
  `extra` holds more keys, a point's `:why` and `:point`. A talk edit's `:principle`, the
  design principle it serves, is kept when it names one. Its source follows from the
  call's recipe. It is placed against what the call sent: in a document by its section,
  in code within the scope's `:range` of the code, or in the whole file the value's
  `:path` names, for a review of changes. A call's `:code` is `{path text}`. It names its
  `:file`: the code's path, or `:document`, see [[bare-edit.spar.session/file-state]].
  One that cannot be placed is kept without `:at`, and a note says why. A talk call below
  the Code level, as its `:level` records, keeps no code, so an edit its reply holds
  anyway, which its schema does not allow, is one of those."
  [{s :state :as r} call value extra]
  (let [code (:code call)
        path (when code (or (:path value) (first (keys code))))
        text (get code path)
        sugg (assoc (merge (select-keys value [:section :find :text]) (when-let [p (:principle value)] {:principle p}) extra)
                    :id (inc (count (:suggestions (session/of s))))
                    :call (:id call) :source (get-in talk/roles [(:recipe call) :source]) :op (keyword (:op value))
                    :file (if code path :document)
                    :version (:version call))
        placed (cond
                 (and (nil? code) (:document call)) (anchors/place (:document call) sugg)
                 (some-> (:level call) (not= :code)) {:problem {:reason :not-at-code :count 0}}
                 (nil? text)  {:problem {:reason :no-file :count 0}}
                 :else        (anchors/place-in text (or (:range call) [0 (count text)]) sugg))]
    (cond-> (add r :suggestions (assoc sugg :at (:at placed)))
      (:problem placed) (note :unplaced (merge (select-keys sugg [:section :find])
                                                        (when code {:path path})
                                                        (:problem placed))))))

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
  "The kinds of warning an experiment can get, each `[kind pattern]`, in order.
  `:bang` names a function with `!`, `:write` writes a file, `:read` reads one, `:network`
  reaches the network, `:env` reads the environment, `:shell` runs a program, `:eval`
  evaluates code it builds, which can hide anything else, `:delete` deletes, and `:def`
  defines something."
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
  "What the code `code` may do besides answer, as a reading of its text, a list of kinds.
  The kinds are those of [[warning-kinds]] whose pattern the code holds. They are
  warnings, not a guarantee."
  [code]
  (let [c (str code)]
    (vec (keep (fn [[k re]] (when (re-find re c) k)) warning-kinds))))

(defn- add-experiment
  "Returns the result `r` with `value`, an experiment the call `call` proposes, as a suggestion.
  `value` is `{:code :why}`. It runs in the REPL of its file, as every evaluation does. It is a suggestion whose operation is `:run`, about the
  file the call's question was about, with the code as its `:text` and its [[warnings]].
  Below the Code level it may not define anything: one that does is refused, and a note
  names what it defines. At every level, one that names a file that is never sent is
  refused, see [[bare-edit.spar.privacy/named-in]], since its result would carry the
  file to the model."
  [{s :state :as r} call {:keys [code why]}]
  (let [defined (defines code)
        [secret pattern] (privacy/named-in code (get-in s [:spar :settings :never-send]
                                                        (:never-send sp/default-settings)))]
    (cond
      secret
      (note r :experiment-never-send {:name secret :pattern pattern})

      (and defined (not= :code (:level call)))
      (note r :experiment-defines {:name defined :level (:level call)})

      :else
      (add r :suggestions {:id (inc (count (:suggestions (session/of s))))
                           :call (:id call) :source :move :op :run
                           :file (:scope-path call) :text (str code) :why why
                           :warnings (warnings code)
                           :version (:version call)}))))

(defn- on-call
  "Returns the result `r` after `f` ran with the session's call that `event` names.
  An event for a call the session does not have changes nothing."
  [{s :state :as r} event f]
  (if-let [call (some-> (session/of s) (call-of (:call event)))]
    (f r call)
    r))

(defn- scratch!
  "Returns the result `r` with `f` and `args` applied to the scratch of the call `call`."
  [r call f & args]
  (steps/change r session/updated #(apply update-in % [:scratch (:id call)] f args)))

(defmethod on-event :spar/move [r event]
  (on-call r event #(scratch! %1 %2 assoc :move (keyword (:move event)))))

(defmethod on-event :spar/text [r event]
  (on-call r event #(scratch! %1 %2 update :text str (:text event))))

(defmethod on-event :spar/suggestion-follows [r event]
  (on-call r event #(scratch! %1 %2 assoc :follows? true)))

(defmethod on-event :spar/suggestion [r event]
  (on-call r event #(if (contains? (:suggestion event) :code)
                      (add-experiment %1 %2 (:suggestion event))
                      (add-suggestion %1 %2 (:suggestion event) nil))))

(defn- add-point
  "Returns the result `r` with `point`, a suggestion of the call `call`.
  A point of a document is `{:why :point :edit}`, and its edit is the suggestion. A point
  of a review of code is `{:why :point :find}`, with no edit: a place in the code and a
  sentence, a suggestion whose operation is `:point`. One of a review of changes also has
  the `:path` of the file it is about."
  [r call {:keys [edit find path] :as point}]
  (add-suggestion r call (or edit {:op "point" :find find :text "" :path path}) (select-keys point [:why :point])))

(defmethod on-event :spar/point [r event]
  (on-call r event #(add-point %1 %2 (:point event))))

;; ── When a reply ends ──────────────────────────────────────────────────

(defn- with-points
  "Returns the result `r` with the points of `value` that did not arrive as events added.
  The points of the call `call` arrive in order, so those after the ones it has are new."
  [{s :state :as r} call value]
  (let [arrived (count (talk/points-of (session/of s) (:id call)))]
    (reduce #(add-point %1 call %2) r (drop arrived (:points value)))))

(defmulti ^:private completed
  "Returns the result `r` after the call `call` ended well with `value`, by its recipe.
  A talk reply becomes an assistant turn, with its suggestion. A review becomes a review,
  with its points as suggestions. The points of a skeleton become suggestions. The points
  of an exit check become suggestions, and the exit goes on, unless it was stopped. What
  next's answer is read against the plan the call sent, its `:plan`, see
  [[bare-edit.spar.plan/answer]]: a suggestion marks the current step done when the model says
  so, made by BareSpar from the step, so it changes the status and nothing else, and a
  note says what the plan makes of the rest."
  (fn [_r call _value _stopped?] (:recipe call)))

(defmethod completed :talk [r call value _stopped?]
  (let [id (:id call)
        proposed (or (:suggestion value) (:experiment value))
        r (cond-> r
            (and proposed (nil? (move-suggestion (session/of (:state r)) id)))
            (#(if (contains? proposed :code)
                (add-experiment % call proposed)
                (add-suggestion % call proposed nil))))
        a (session/of (:state r))
        sc (get-in a [:scratch id])]
    (add r :talk {:role :assistant :call id
                  :move (some-> (or (:move value) (:move sc)) keyword)
                  :text (or (:text value) (:text sc) "")
                  :suggestion (move-suggestion a id)})))

(defn- reviewed
  "Returns the result `r` after the review call `call` ended with `value`.
  Its points become suggestions, and the review a fact, with the readiness `:checks` and
  the `:principles` its reply holds, none for a review of code."
  [r call value]
  (let [r (with-points r call value)
        a (session/of (:state r))]
    (add r :reviews {:id (inc (count (:reviews a))) :call (:id call)
                     :checks (vec (:checks value)) :principles (vec (:principles value))})))

(defmethod completed :review [r call value _stopped?]
  (reviewed r call value))

(defmethod completed :review-changes [r call value _stopped?]
  (reviewed r call value))

(defmethod completed :what-next [r call {:keys [done text] :as value} _stopped?]
  (let [{:keys [path] plan-text :text} (:plan call)
        {:keys [propose facts]} (plan/answer plan-text value)]
    (-> r
        (cond-> propose
          (add-point call {:why   (str "Step " (:number propose) " done")
                           :point (:reason done)
                           :edit  (assoc (plan/status-edit propose :done) :op "replace" :path path)}))
        (note :what-next (assoc facts :text text)))))

(defmethod completed :skeleton [r call value _stopped?]
  (with-points r call value))

(defmethod completed :exit-check [r call value stopped?]
  (cond-> (with-points r call value)
    (not stopped?) finish-exit))

(defn- ended
  "Returns the result `r` after the call `call` ended with `reply`, and did not fail.
  The reply becomes a fact, then what follows from it by the call's recipe, see
  [[completed]]. A reply with a problem is noted as one that could not be used, and a stop
  is noted. The scratch of the call is dropped, and the request as sent is kept as the
  last one, with the call it belongs to."
  [r call {:keys [value problem stopped sent] :as reply}]
  (let [id (:id call)]
    (-> r
        (add :replies (assoc (select-keys reply [:asked :answered :model :usage :stop-reason :problem])
                             :call id :stopped (true? stopped)))
        (cond-> problem (note :unusable {:call id :recipe (:recipe call)})
                stopped (note :stopped))
        (completed call value (true? stopped))
        ;; an exit check may have closed the session
        (steps/change session/updated #(-> % (update :scratch dissoc id)
                                            (assoc :last-sent {:call id :body sent}))))))

(defn- failed
  "Returns the result `r` after the call `call` failed with `message`.
  A failed exit check does not keep the session open: the exit goes on with what the
  session holds."
  [r call message]
  (-> r
      (add :replies {:call (:id call) :error message})
      (note :error {:message message})
      (steps/change session/updated update :scratch dissoc (:id call))
      (cond-> (= :exit-check (:recipe call)) finish-exit)))

(defmethod on-reply :spar/call [r req {:keys [status message] :as reply}]
  ;; a call refused for an entry the settings no longer give reads the settings again
  (on-call r {:call (:call req)}
           (fn [r call]
             (send-queued (cond
                            (= :ok status)       (ended r call reply)
                            (= :conflict status) (-> (failed r call message) (steps/send :config {}))
                            :else                (failed r call message))))))

(defmethod on-reply :spar/stop [r _req _reply] r)

;; ── Answers ────────────────────────────────────────────────────────────

(defn- why-not
  "Why the suggestion `id` cannot take the answer `verdict`, as a `:not-answered` note, or `nil`.
  `st` is its status, or `nil` when there is no such suggestion, and `op` its operation.
  Only a pending one can be accepted, and never a point of a review of code, `:point`,
  which has no edit. One with no decision can be rejected, also when it is stale."
  [id st op verdict]
  (let [reason (:status st)]
    (cond
      (nil? st)                             {:id id :reason :unknown}
      (and (= :point op) (= :accepted verdict)) {:id id :reason :point}
      (#{:accepted :rejected} reason)       {:id id :reason reason}
      (= :pending reason)                   nil
      (= :rejected verdict)                 nil
      :else                                 (merge {:id id :reason reason} (select-keys st [:by :with])))))

(def experiment-limits
  "How much of an experiment's value is printed, and how long it may run, in milliseconds."
  {:length 50 :level 6 :timeout 30000})

(defn- run-experiment
  "Returns the result `r` with the experiment `sugg` accepted, and run.
  It runs in the scratch namespace of its file, see
  [[bare-edit.spar.index/scratch-ns]]: the server makes its `ns` form from the file,
  and the reply to `:spar/scratch-ns` evaluates it and then the experiment. Without the file in
  a tab, a note says so."
  [{s :state v :view :as r} sugg]
  (let [file (:file sugg)
        text (get-in v [:open file :text])
        version (talk/version (session/of s))]
    (if-not text
      (note r :closed {:path file :for :run})
      (-> r
          (add :decisions {:suggestion (:id sugg) :decision :accepted :version version})
          (note :running-experiment {:id (:id sugg)})
          (steps/send :spar/scratch-ns {:path file :text text}
                      {:experiment (:id sugg) :repl (get-in v [:open file :repl])})))))

(defn- confirm-experiment
  "Returns the result `r` with a question that shows the code of the experiment `sugg`.
  The experiment runs only when the question is answered with `:run`, see [[run-experiment]].
  Until then it stays pending. Without its file in a tab, a note says so, and no question
  is asked."
  [{v :view :as r} sugg]
  (if (get-in v [:open (:file sugg)])
    (steps/change r steps/ask {:kind :spar/experiment :experiment (:id sugg)})
    (note r :closed {:path (:file sugg) :for :run})))

(defmethod answer :spar/experiment [{s :state :as r} {:keys [experiment]} choice]
  (let [a (session/of s)
        sugg (talk/suggestion a experiment)
        status (some->> sugg (talk/suggestion-status a))
        why (why-not experiment status :run :accepted)]
    (cond
      (= :cancel choice) r
      why                (note r :not-answered why)
      :else              (run-experiment r sugg))))

(defmethod on-reply :spar/scratch-ns [{s :state v :view :as r} req {:keys [status message ns form]}]
  (let [a (session/of s)
        sugg (talk/suggestion a (:experiment req))
        path (:path req)]
    (cond
      (or (nil? a) (nil? sugg)) r
      (not= :ok status)         (note r :problem {:message message})
      :else
      (let [text-hash (some-> (get-in v [:open path :text]) hash)]
        (-> r
            ;; the scratch namespace first, then the experiment in it, in the same session
            (steps/send :eval {:path path :ns nil :line 1 :code form})
            (steps/send-with-entry :eval {:path path :ns ns :line 1 :code (:text sugg)
                                          :limits (select-keys experiment-limits [:length :level])
                                          :timeout (:timeout experiment-limits)}
                                   {:kind :eval :path path :line 1 :form (:text sugg)
                                    :text-hash text-hash :experiment (:id sugg)})
            (add :runs {:suggestion (:id sugg) :ns ns :path path :repl (:repl req)
                        :thread (:id (threads/current a))}))))))

(defn- accept-in
  "Returns the result `r` with the suggestions `ready` in the file `file` accepted, as one change.
  `file` is a project path, or `:document`, see [[bare-edit.spar.session/file-state]].
  An addition is joined by the file's language, Markdown for the document.
  Each of `ready` is `{:suggestion :range}`. Their edits are made in the file's editor
  state, and the session sees that state, so the change is made by the suggestions, not
  by the developer. When no tab holds the file, a note says so and nothing changes."
  [{s :state v :view :as r} file ready]
  (if-let [before (session/file-state s file)]
    (let [language (if (= :document file) :markdown (get-in v [:open file :language]))
          {:keys [edits ids skipped]} (anchors/edits-for (editor/text before) ready language)
          now (editor/with-edits before edits)
          text (editor/text now)
          version (inc (talk/version (session/of s)))
          path (if (= :document file) (:path (session/of s)) file)
          r (-> r
                (steps/change assoc-in [:buffers (session/buffer-of s path) :state] now)
                (with-written-text path text)
                (steps/change session/updated assoc-in [:seen file] text)
                (add :changes {:file file :version version :by ids :edits edits}))]
      (cond-> (reduce #(add %1 :decisions {:suggestion %2 :decision :accepted :version version}) r ids)
        (seq ids)     (note :accepted {:ids ids})
        (seq skipped) (note :skipped {:ids skipped})))
    (note r :closed {:path (if (= :document file) (:path (session/of s)) file) :for :accept})))

(defn- accept
  "Returns the result `r` with the suggestions `ready` accepted, one change for each file.
  See [[accept-in]]."
  [r ready]
  (reduce (fn [r [path in-file]] (accept-in r path in-file))
          r
          (sort-by (comp str key) (group-by (comp :file :suggestion) ready))))

(defn- reject
  "Returns the result `r` with the suggestions `ids` rejected.
  The note says which were rejected, and which were dismissed: a point of a review of code
  has no edit to reject, so answering it with no dismisses it."
  [{s :state :as r} ids]
  (let [a (session/of s)
        version (talk/version a)
        point? (set (keep #(when (= :point (:op %)) (:id %)) (:suggestions a)))
        {points true edits false} (group-by (comp boolean point?) ids)]
    (cond-> (reduce #(add %1 :decisions {:suggestion %2 :decision :rejected :version version}) r ids)
      (seq edits)  (note :rejected {:ids (vec edits)})
      (seq points) (note :dismissed {:ids (vec points)}))))

(defn- answer-ids
  "The ids that the answer `meaning` names, given the session `a`, or the kind of a note.
  The note says why there are none to answer."
  [a {:keys [ids which]}]
  (case which
    :latest  (if-let [call (talk/latest-points a)] (talk/points-of a (:id call)) :no-review)
    :stale   (let [stale (for [s (:suggestions a)
                               :when (= :stale (:status (talk/suggestion-status a s)))]
                           (:id s))]
               (if (seq stale) (vec stale) :none-stale))
    :pending (mapv (comp :id :suggestion) (talk/pending a))
    ids))

(defn- answered
  "What the answer `meaning` does in the session `a`, as data.
  `meaning` is `{:answer :ids}` or `{:answer :which}`. It returns `{:note kind}` when it
  names no suggestion, or else `{:refused :rejected :edits :runs}`, each a vector: the
  `:not-answered` notes of the ids that cannot take it, the ids it rejects, the edits it
  accepts, each `{:suggestion :range}`, and the experiments it accepts."
  [a {:keys [answer] :as meaning}]
  (let [ids (answer-ids a meaning)]
    (if (keyword? ids)
      {:note ids}
      (let [checked (for [id ids
                          :let [sugg (talk/suggestion a id)
                                st (some->> sugg (talk/suggestion-status a))]]
                      {:id id :suggestion sugg :status st :why (why-not id st (:op sugg) answer)})
            ok (remove :why checked)
            accepted (if (= :accepted answer) ok [])
            {runs true edits false} (group-by #(= :run (:op (:suggestion %))) accepted)]
        {:refused (vec (keep :why checked))
         :rejected (if (= :rejected answer) (mapv :id ok) [])
         :edits (vec (for [{:keys [suggestion status]} edits] {:suggestion suggestion :range (:range status)}))
         :runs (mapv :suggestion runs)}))))

(defn- apply-answer
  "Returns the result `r` after the answer described by `outcome`, see [[answered]].
  Accepting an edit needs its file in a tab. An accepted experiment does not run yet: it
  is shown first, see [[confirm-experiment]]."
  [r {kind :note :keys [refused rejected edits runs]}]
  (if kind
    (note r kind)
    (as-> (reduce #(note %1 :not-answered %2) r refused) r
      (cond-> r
        (seq rejected) (reject rejected)
        (seq edits)    (accept edits))
      (reduce confirm-experiment r runs))))

(defn- answer-suggestions
  "Returns the result `r` after the answer `meaning`, see [[answered]].
  An answer with `:said`, a bare yes or no to the latest reply, then goes to the model as
  the next turn, so the talk goes on. It does so only while no call runs: a queued word
  would go out after the next reply, against that reply's suggestion. A yes that accepts
  an experiment does not go: the experiment waits for its code to be confirmed, and its
  result goes with the next message. An answer with `:exit`, a `discard` after the exit
  question, closes the session after it."
  [{s :state :as r} {:keys [said exit] :as meaning}]
  (let [a (session/of s)
        outcome (answered a meaning)]
    (cond-> (apply-answer r outcome)
      (and said (empty? (:runs outcome)) (not (talk/running a))) (say said)
      exit close-session)))

;; ── Controls ───────────────────────────────────────────────────────────

(defn- level-step
  "Returns the result `r` with the current thread one level up or down, by `step`.
  `step` is `:more` or `:less`.
  Without a thread, one starts about what the open tab shows. Past either end, a note
  says the thread is there already."
  [r step]
  (let [r (if (threads/current (session/of (:state r)))
            r
            (new-thread r (scope-now (:view r))))
        a (session/of (:state r))
        thread (threads/current a)
        level (threads/level a (:id thread))]
    (if-let [to (threads/moved level step)]
      (-> r
          (add :levels {:thread (:id thread) :level to})
          (note :level {:level to}))
      (note r :level-end {:level level}))))

(defn- control
  "Returns the result `r` after `meaning`, a control of the pane.
  See [[bare-edit.spar.input/parse]] for the controls."
  [{s :state v :view :as r} {:keys [control path] :as meaning}]
  (let [a (session/of s)
        reading (talk/files-now (:reads a))
        never (privacy/never-send (get-in s [:spar :settings :never-send]
                                          (:never-send sp/default-settings))
                                  path)]
    (case control
      :review  (if-let [why (refusal s)]
                 (note r :problem {:message why})
                 (if (= :changes (:scope meaning))
                   (review-changes r (:lens meaning))
                   (review-code r (:scope meaning) (:lens meaning))))
      :advice  (advice r (:id meaning))
      :send    (send-result r)
      :principles (note r :principles {:stage (assistants/stage (:kind a))})
      :lenses  (if-let [l (if-let [w (:lens meaning)] (lenses/by-word w) (lenses/lens lenses/default-lens))]
                 (note r :lenses {:lens (:lens l)})
                 (note r :unknown-lens {:word (:lens meaning) :words (vec (lenses/words))}))
      :more    (level-step r :more)
      :less    (level-step r :less)
      :new     (new-thread r (scope-now v))
      :pending (note r :pending {:ids (mapv (comp :id :suggestion) (talk/pending a))})
      :files   (note r :files {:paths reading})
      :request (if-let [call (:call (:last-sent a))]
                 (note r :request {:call call})
                 (note r :no-request))
      :read    (cond
                 (not (some #{path} (:paths v))) (note r :no-file {:path path})
                 never                           (note r :never-send {:path path :pattern never})
                 (some #{path} reading)          (note r :reads-already {:path path})
                 :else (-> r
                           (add :reads {:op :read :path path})
                           (note :reads {:path path})))
      :forget  (if (some #{path} reading)
                 (-> r
                     (add :reads {:op :forget :path path})
                     (note :forgets {:path path}))
                 (note r :not-reading {:path path})))))

(defmethod run-command :spar/show-principles [{s :state :as r} _]
  ;; a note of BareSpar, with no call, so it needs an open session but may come while a reply runs
  (if (session/of s)
    (to-pane (control r {:control :principles}))
    (steps/toast r :info (assistants/nothing-open-text))))

;; ── Typed lines and stop ───────────────────────────────────────────────

(defmethod step :spar/do [{s :state :as r} [_ meaning]]
  (if (session/of s)
    (cond
      (:talk meaning)     (say r (:talk meaning))
      (:answer meaning)   (answer-suggestions r meaning)
      (:control meaning)  (control r meaning)
      :else               r)
    r))

(defmethod step :spar/send [{s :state :as r} [_ text]]
  (if-let [meaning (when-let [a (session/of s)]
                    (input/interpret text (assoc (talk/input-context a)
                                                 :levels? (assistants/levels? (:kind a)))))]
    (step r [:spar/do meaning])
    r))

(defmethod step :spar/stop [{s :state :as r} _]
  (if-let [call (some-> (session/of s) talk/running)]
    (steps/send r :spar/stop {:call (:id call)})
    r))

;; ── The pane ───────────────────────────────────────────────────────────

(defmethod step :spar/draft [r [_ text]]
  (steps/change r assoc-in [:spar :pane :draft] text))

(defmethod step :spar/submit [{s :state :as r} _]
  (let [draft (get-in s [:spar :pane :draft])]
    (-> r
        (steps/change assoc-in [:spar :pane :draft] "")
        (step [:spar/send draft]))))

(defmethod step :spar/recall [{s :state :as r} _]
  (let [said (last (filter #(= :developer (:role %)) (:talk (session/of s))))]
    (if (and said (= "" (get-in s [:spar :pane :draft])))
      (steps/change r assoc-in [:spar :pane :draft] (:text said))
      r)))

(defmethod step :spar/minimize [r _]
  (steps/change r update-in [:spar :pane :minimized?] not))

(defmethod step :spar/position [r [_ position]]
  (steps/change r assoc-in [:spar :pane :position] position))

(defmethod step :spar/unfold [r [_ id]]
  (steps/change r update-in [:spar :pane :unfolded]
                #(if (contains? % id) (disj % id) (conj (or % #{}) id))))

(defn- show-document
  "Returns the result `r` with the session's document in the active tab, or else opened.
  `line`, when given, is where the cursor goes."
  [{s :state :as r} line]
  (if-let [id (session/buffer-id s)]
    (cond-> (steps/change r assoc :active id)
      line (update :fx conj [:goto line]))
    (steps/step r [:open-file (:path (session/of s))])))

(defmethod step :spar/document [{s :state :as r} _]
  (let [a (session/of s)]
    (cond
      (:path a) (show-document r nil)
      (some-> (threads/current a) :scope :path) (steps/step r [:open-file (:path (:scope (threads/current a)))])
      :else r)))

(defmethod step :spar/goto [{s :state v :view :as r} [_ id]]
  ;; where its start is now, also for a stale suggestion, as its chip in the file
  (let [a (session/of s)
        sugg (talk/suggestion a id)
        path (:file sugg)
        from (some-> sugg (anchors/point-now (talk/changes-of a path)))
        text (session/text-in a (:open v) path)]
    (cond
      (nil? sugg)          r
      (= :document path)   (show-document r (when (and from text) (line-of text from)))
      (and from text) (-> (steps/change r assoc :active (session/buffer-of s path))
                          (update :fx conj [:goto (line-of text from)]))
      ;; a file in no tab: its line in the text the suggestion's call saw, where it still is
      :else         (let [seen (get-in (call-of a (:call sugg)) [:code path])]
                      (steps/open-at r path (if (and seen from) (line-of seen from) 1))))))
