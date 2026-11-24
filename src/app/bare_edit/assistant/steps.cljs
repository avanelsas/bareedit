(ns bare-edit.assistant.steps
  "What the exploration assistant does on each event, as methods of the page's steps.
  It adds the methods for its commands, its question, its events and its replies to the
  multimethods of [[bare-edit.steps]], and two steps of its own:

  - `[:assistant-send text]` handles a line typed in the pane: an answer to suggestions,
    a control of the pane, or talk for the model, see [[bare-edit.assistant.input]]. It
    reads what the line means now, and does that as `:assistant-do` does.
  - `[:assistant-do meaning]` does what `meaning` says, a value that
    [[bare-edit.assistant.input/interpret]] returns, such as `{:control :pending}`. A
    control that knows its meaning sends it here, not as text.
  - `[:assistant-stop]` stops the running reply.
  - `[:assistant-draft text]` stores the text in the input box, `[:assistant-submit]`
    empties the box and handles its text as `:assistant-send` does, and
    `[:assistant-recall]` puts the last message to the model back in an empty box.
  - `[:assistant-minimize]` minimizes the pane to its bar, or restores it, and
    `[:assistant-position position]` stores the height the pane was dragged to.
  - `[:assistant-unfold id]` shows the whole change of the suggestion `id`, or folds it.
  - `[:assistant-goto id]` shows the suggestion `id` in the document, and
    `[:assistant-document]` shows the document.

  Every step adds facts to the session and computes the rest, see
  [[bare-edit.assistant.talk]]. A note is data, see [[bare-edit.assistant.notes]]. Nothing
  here touches the page or the socket."
  (:require [bare-edit.assistant.anchors :as anchors]
            [bare-edit.assistant.input :as input]
            [bare-edit.assistant.session :as session]
            [bare-edit.assistant.talk :as talk]
            [bare-edit.editor :as editor]
            [bare-edit.exploration :as exploration]
            [bare-edit.model :as model]
            [bare-edit.steps :as steps]
            [clojure.string :as str]))

(def default-path
  "The path the question for a new exploration document starts with."
  "docs/exploration.md")

(def continue-words
  "The developer's words that continue a session on an existing document."
  "Where were we?")

(def pane-defaults
  "How the pane shows when a session starts.
  It is open, at its default height, with an empty input box and every change folded.
  `:position` is where the split between the editor and the pane sits, in percent from
  the top."
  {:minimized? false :position 65 :draft "" :unfolded #{}})

(def default-talk-limit
  "The talk limit, in input tokens, while the server's settings have not arrived."
  100000)

;; ── Small helpers ──────────────────────────────────────────────────────

(defn- add
  "Returns the result `r` with `fact` added to the session's list `k`."
  [r k fact]
  (steps/change r update :assistant session/add-fact k fact))

(defn- note
  "Returns the result `r` with a note of the kind `kind` in the pane, holding `values`."
  ([r kind] (note r kind nil))
  ([r kind values]
   (add r :notes (assoc values :kind kind))))

(defn- privacy
  "Returns the result `r` with the privacy note, unless the page has shown it already."
  [{s :state :as r}]
  (if (:privacy-noted? s)
    r
    (-> r (steps/change assoc :privacy-noted? true) (note :privacy))))

(defn- begin
  "Returns the result `r` with a session on the document `path` begun, and its pane open.
  `editor-state` is the document's editor state now. The privacy note comes first, once
  per page."
  [r path editor-state]
  (-> r
      (steps/change session/start path editor-state)
      (steps/change assoc :assistant-pane pane-defaults)
      privacy))

(defn- end
  "Returns the result `r` with the session and its pane gone."
  [r]
  (steps/change r assoc :assistant nil :assistant-pane nil))

(defn- call-of
  "The call with the id `id` in the session `a`, or `nil`."
  [a id]
  (first (filter #(= id (:id %)) (:calls a))))

(defn- suggestion
  "The suggestion with the id `id` in the session `a`, or `nil`."
  [a id]
  (first (filter #(= id (:id %)) (:suggestions a))))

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

(defn- call-talk
  "Returns the result `r` with `text` sent to the model as the next turn of the talk.
  The call's id is the id of its request, so its events and its reply name it."
  [{s :state :as r} text]
  (let [a (:assistant s)
        id (steps/next-request-id s)
        limit (get-in s [:assistant-settings :talk-limit] default-talk-limit)
        from (talk/next-from a limit id)
        document (editor/text (session/document-state s))
        files (talk/files-now (:reads a))
        parts {:talk     (vec (talk/earlier-messages a {:prompt :talk :from from} identity))
               :result   (talk/last-result a)
               :text     text
               :files    files
               :document document
               :pending  (pending-part a)}]
    (-> r
        (add :talk {:role :developer :call id :text text})
        (add :calls {:id id :recipe :talk :version (talk/version a) :document document
                     :files files :from from})
        (steps/send :assistant/call {:recipe :talk :parts parts}))))

(defn- say
  "Returns the result `r` after the developer said `text` to the model.
  While a reply runs, the text waits, after any text that waits already. Without the
  document in a tab, or without a connection, a note says why nothing was sent."
  [{s :state :as r} text]
  (let [a (:assistant s)]
    (cond
      (talk/running a)
      (steps/change r update :assistant assoc :queued (str/join "\n\n" (remove nil? [(:queued a) text])))

      (nil? (session/document-state s))
      (note r :closed {:path (:path a) :for :talk})

      (not (steps/connected? s))
      (note r :not-connected)

      :else
      (call-talk r text))))

(defn- send-queued
  "Returns the result `r` with the waiting message sent, when there is one."
  [{s :state :as r}]
  (if-let [text (get-in s [:assistant :queued])]
    (-> r (steps/change assoc-in [:assistant :queued] nil) (say text))
    r))

;; ── Commands ───────────────────────────────────────────────────────────

(defmethod steps/run-command :start-exploration [{s :state :as r} _]
  (if (:assistant s)
    (steps/toast r :info "An exploration is open already.")
    (steps/change r steps/ask {:kind :exploration :path default-path})))

(defmethod steps/answer :exploration [r {:keys [path]} choice]
  (case choice
    :start  (let [path (model/normalize-path path)
                  state (editor/new-state (exploration/markdown) (model/language-of path))
                  r (steps/change r steps/add-buffer {:path path :disk-text "" :disk-version :absent
                                                      :state state})]
              (-> r
                  (steps/save-buffer (get-in r [:state :active]))
                  (begin path state)
                  (note :opening)))
    :cancel r))

(defmethod steps/run-command :continue-exploration [{s :state :as r} _]
  (let [{:keys [path state]} (get-in s [:buffers (:active s)])]
    (cond
      (:assistant s)
      (steps/toast r :info "An exploration is open already.")

      (not (and (string? path) (= :markdown (model/language-of path)) state))
      (steps/toast r :info "Open the exploration document, a Markdown file, to continue it.")

      :else
      (-> r
          (begin path state)
          (say continue-words)))))

(defmethod steps/run-command :exit-exploration [{s :state :as r} _]
  (let [a (:assistant s)]
    (cond
      (nil? a)          (steps/toast r :info "No exploration is open.")
      (talk/running a)  (steps/toast r :info "A reply is still running. Wait for it, or stop it with Esc.")
      :else             (let [id (session/buffer-id s)]
                          (-> r
                              (cond-> (some-> (get-in s [:buffers id]) steps/unsaved?) (steps/save-buffer id))
                              end)))))

;; ── While a reply arrives ──────────────────────────────────────────────

(defn- add-suggestion
  "Returns the result `r` with `value`, the suggestion the move of the call `call` made.
  It is placed against the document the call sent. One that cannot be placed is kept
  without `:at`, and a note says why."
  [{s :state :as r} call value]
  (let [sugg (assoc (select-keys value [:section :find :text])
                    :id (inc (count (get-in s [:assistant :suggestions])))
                    :call (:id call) :source :move :op (keyword (:op value))
                    :version (:version call))
        placed (anchors/place (:document call) sugg)]
    (cond-> (add r :suggestions (assoc sugg :at (:at placed)))
      (:problem placed) (note :unplaced (merge (select-keys sugg [:section :find]) (:problem placed))))))

(defn- on-call
  "Returns the result `r` after `f` ran with the session's call that `event` names.
  An event for a call the session does not have changes nothing."
  [{s :state :as r} event f]
  (if-let [call (some-> (:assistant s) (call-of (:call event)))]
    (f r call)
    r))

(defn- scratch!
  "Returns the result `r` with `f` and `args` applied to the scratch of the call `call`."
  [r call f & args]
  (apply steps/change r update-in [:assistant :scratch (:id call)] f args))

(defmethod steps/on-event :assistant/move [r event]
  (on-call r event #(scratch! %1 %2 assoc :move (keyword (:move event)))))

(defmethod steps/on-event :assistant/text [r event]
  (on-call r event #(scratch! %1 %2 update :text str (:text event))))

(defmethod steps/on-event :assistant/suggestion-follows [r event]
  (on-call r event #(scratch! %1 %2 assoc :follows? true)))

(defmethod steps/on-event :assistant/suggestion [r event]
  (on-call r event #(add-suggestion %1 %2 (:suggestion event))))

;; ── When a reply ends ──────────────────────────────────────────────────

(defn- ended
  "Returns the result `r` after the call `call` ended well with `reply`.
  The reply becomes a fact, and the assistant turn too, from the reply's value, or from
  the scratch when it has none. A suggestion in the value that did not arrive as an event
  is added now. A problem and a stop are noted. The scratch of the call is dropped, and
  the request as sent is kept as the last one, with the call it belongs to."
  [r call {:keys [value problem stopped sent] :as reply}]
  (let [id (:id call)
        r (cond-> r
            (and (:suggestion value) (nil? (move-suggestion (get-in r [:state :assistant]) id)))
            (add-suggestion call (:suggestion value)))
        a (get-in r [:state :assistant])
        sc (get-in a [:scratch id])]
    (-> r
        (add :replies (assoc (select-keys reply [:message :content :usage :stop-reason])
                             :call id :stopped (true? stopped)))
        (add :talk {:role :assistant :call id
                    :move (some-> (or (:move value) (:move sc)) keyword)
                    :text (or (:text value) (:text sc) "")
                    :suggestion (move-suggestion a id)})
        (cond-> problem (note :problem {:message problem})
                stopped (note :stopped))
        (steps/change update :assistant #(-> % (update :scratch dissoc id) (assoc :last-sent {:call id :body sent}))))))

(defn- failed
  "Returns the result `r` after the call `call` failed with `message`."
  [r call message]
  (-> r
      (add :replies {:call (:id call) :error message})
      (note :error {:message message})
      (steps/change update-in [:assistant :scratch] dissoc (:id call))))

(defmethod steps/on-reply :assistant/call [r {:keys [id]} {:keys [status message] :as reply}]
  (on-call r {:call id}
           (fn [r call]
             (send-queued (if (= :ok status)
                            (ended r call reply)
                            (failed r call message))))))

(defmethod steps/on-reply :assistant/stop [r _req _reply] r)

;; ── Answers ────────────────────────────────────────────────────────────

(defn- why-not
  "Why the suggestion `id` cannot take the answer `verdict`, as a `:not-answered` note, or `nil`.
  `st` is its status, or `nil` when there is no such suggestion. Only a pending one can be
  accepted. One with no decision can be rejected, also when it is stale."
  [id st verdict]
  (let [reason (:status st)]
    (cond
      (nil? st)                             {:id id :reason :unknown}
      (#{:accepted :rejected} reason)       {:id id :reason reason}
      (= :pending reason)                   nil
      (= :rejected verdict)                 nil
      :else                                 (merge {:id id :reason reason} (select-keys st [:by :with])))))

(defn- accept
  "Returns the result `r` with the suggestions `ready` accepted together, as one change.
  Each of `ready` is `{:suggestion :range}`. Their edits are made in the document's editor
  state, and the session sees that state, so the change is made by the suggestions, not
  by the developer."
  [{s :state :as r} ready]
  (let [before (session/document-state s)
        {:keys [edits ids skipped]} (anchors/edits-for (editor/text before) ready)
        buffer (session/buffer-id s)
        now (editor/with-edits before edits)
        version (inc (talk/version (:assistant s)))
        r (-> r
              (steps/change assoc-in [:buffers buffer :state] now)
              (steps/change assoc-in [:assistant :seen] now)
              (add :changes {:version version :by ids :edits edits}))]
    (cond-> (reduce #(add %1 :decisions {:suggestion %2 :decision :accepted :version version}) r ids)
      (seq ids)     (note :accepted {:ids ids})
      (seq skipped) (note :skipped {:ids skipped}))))

(defn- reject
  "Returns the result `r` with the suggestions `ids` rejected."
  [{s :state :as r} ids]
  (let [version (talk/version (:assistant s))]
    (cond-> (reduce #(add %1 :decisions {:suggestion %2 :decision :rejected :version version}) r ids)
      (seq ids) (note :rejected {:ids ids}))))

(defn- answer-ids
  "The ids that the answer `meaning` names, given the session `a`, or the kind of a note.
  The note says why there are none to answer."
  [a {:keys [ids which]}]
  (case which
    :review (if-let [review (talk/latest-review a)] (:points review) :no-review)
    :stale  (let [stale (for [s (:suggestions a)
                              :when (= :stale (:status (talk/suggestion-status a s)))]
                          (:id s))]
              (if (seq stale) (vec stale) :none-stale))
    ids))

(defn- answer-suggestions
  "Returns the result `r` after the answer `meaning`, `{:answer :ids}` or `{:answer :which}`.
  Each id that cannot take the answer gets a note that says why. Accepting needs the
  document in a tab."
  [{s :state :as r} {:keys [answer] :as meaning}]
  (let [a (:assistant s)
        ids (answer-ids a meaning)]
    (if (keyword? ids)
      (note r ids)
      (let [checked (for [id ids
                          :let [sugg (suggestion a id)
                                st (some->> sugg (talk/suggestion-status a))]]
                      {:id id :suggestion sugg :status st :why (why-not id st answer)})
            ok (remove :why checked)
            r (reduce #(note %1 :not-answered (:why %2)) r (filter :why checked))]
        (cond
          (empty? ok)            r
          (= :rejected answer)   (reject r (map :id ok))
          (nil? (session/document-state s))
          (note r :closed {:path (:path a) :for :accept})
          :else
          (accept r (for [{:keys [suggestion status]} ok]
                      {:suggestion suggestion :range (:range status)})))))))

;; ── Controls ───────────────────────────────────────────────────────────

(defn- control
  "Returns the result `r` after `meaning`, a control of the pane.
  See [[bare-edit.assistant.input/parse]] for the controls."
  [{s :state :as r} {:keys [control path]}]
  (let [a (:assistant s)
        reading (talk/files-now (:reads a))
        path (some-> path model/normalize-path)]
    (case control
      :pending (note r :pending {:ids (mapv (comp :id :suggestion) (talk/pending a))})
      :files   (note r :files {:paths reading})
      :request (if-let [call (:call (:last-sent a))]
                 (note r :request {:call call})
                 (note r :no-request))
      :read    (cond
                 (not (some #{path} (:paths s))) (note r :no-file {:path path})
                 (some #{path} reading)          (note r :reads-already {:path path})
                 :else (-> r
                           (add :reads {:op :read :path path})
                           (note :reads {:path path})))
      :forget  (if (some #{path} reading)
                 (-> r
                     (add :reads {:op :forget :path path})
                     (note :forgets {:path path}))
                 (note r :not-reading {:path path})))))

;; ── Typed lines and stop ───────────────────────────────────────────────

(defmethod steps/step :assistant-do [{s :state :as r} [_ meaning]]
  (if (:assistant s)
    (cond
      (:talk meaning)     (say r (:talk meaning))
      (:answer meaning)   (answer-suggestions r meaning)
      (:control meaning)  (control r meaning)
      :else               r)
    r))

(defmethod steps/step :assistant-send [{s :state :as r} [_ text]]
  (if-let [meaning (some->> (:assistant s) talk/input-context (input/interpret text))]
    (steps/step r [:assistant-do meaning])
    r))

(defmethod steps/step :assistant-stop [{s :state :as r} _]
  (if-let [call (some-> (:assistant s) talk/running)]
    (steps/send r :assistant/stop {:call (:id call)})
    r))

;; ── The pane ───────────────────────────────────────────────────────────

(defmethod steps/step :assistant-draft [r [_ text]]
  (steps/change r assoc-in [:assistant-pane :draft] text))

(defmethod steps/step :assistant-submit [{s :state :as r} _]
  (let [draft (get-in s [:assistant-pane :draft])]
    (-> r
        (steps/change assoc-in [:assistant-pane :draft] "")
        (steps/step [:assistant-send draft]))))

(defmethod steps/step :assistant-recall [{s :state :as r} _]
  (let [said (last (filter #(= :developer (:role %)) (get-in s [:assistant :talk])))]
    (if (and said (= "" (get-in s [:assistant-pane :draft])))
      (steps/change r assoc-in [:assistant-pane :draft] (:text said))
      r)))

(defmethod steps/step :assistant-minimize [r _]
  (steps/change r update-in [:assistant-pane :minimized?] not))

(defmethod steps/step :assistant-position [r [_ position]]
  (steps/change r assoc-in [:assistant-pane :position] position))

(defmethod steps/step :assistant-unfold [r [_ id]]
  (steps/change r update-in [:assistant-pane :unfolded]
                #(if (contains? % id) (disj % id) (conj (or % #{}) id))))

(defn- show-document
  "Returns the result `r` with the session's document in the active tab, or else opened.
  `line`, when given, is where the cursor goes."
  [{s :state :as r} line]
  (if-let [id (session/buffer-id s)]
    (cond-> (steps/change r assoc :active id)
      line (update :fx conj [:goto line]))
    (steps/step r [:open-file (get-in s [:assistant :path])])))

(defn line-of
  "The line of the position `pos` in the text `text`, from 1."
  [text pos]
  (inc (count (filter #(= "\n" %) (subs text 0 (min pos (count text)))))))

(defmethod steps/step :assistant-document [r _]
  (show-document r nil))

(defmethod steps/step :assistant-goto [{s :state :as r} [_ id]]
  ;; where its start is now, also for a stale suggestion, as its chip in the document
  (let [a (:assistant s)
        sugg (suggestion a id)
        from (some-> sugg (anchors/point-now (:changes a)))
        doc (session/document-state s)]
    (if (and from doc)
      (show-document r (line-of (editor/text doc) from))
      (show-document r nil))))
