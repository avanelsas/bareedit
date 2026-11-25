(ns bare-edit.assistant.session
  "The exploration session inside the page state, as pure functions of that state.
  The session is the map under `:assistant`: the facts of
  [[bare-edit.assistant.talk/empty-session]], and also `:kind`, the assistant it is, see
  [[bare-edit.assistants/assistants]], `:path`, the document's project
  path, `:seen`, the editor state its changes lead to, `:scratch`, the move and the text
  that arrived for a call while it runs, by call id, `:last-sent`, `{:call :body}`, the
  request body of the latest call that ended, and `:queued`, a message that waits for the running reply to
  end. Only the facts are history. The rest is kept for a short time and may be replaced."
  (:require [bare-edit.assistant.anchors :as anchors]
            [bare-edit.assistant.notes :as notes]
            [bare-edit.assistant.talk :as talk]
            [bare-edit.editor :as editor]))

(defn start
  "Returns the state `s` with a new session on the document `path`, of the kind `kind`.
  `editor-state` is the document's editor state now, from which changes are counted."
  [s kind path editor-state]
  (assoc s :assistant (merge talk/empty-session
                             {:kind kind :path path :seen editor-state :scratch {} :last-sent nil
                              :queued nil})))

(defn add-fact
  "Returns the session `a` with `fact` added to its list `k`, with the next `:t`."
  [a k fact]
  (update a k conj (assoc fact :t (talk/next-t a))))

(defn buffer-id
  "The id of the buffer that holds the session's document in the state `s`, or `nil`."
  [s]
  (when-let [path (get-in s [:assistant :path])]
    (first (sort (keep (fn [[id b]] (when (= path (:path b)) id)) (:buffers s))))))

(defn document-state
  "The editor state of the session's document in the state `s`, or `nil`.
  It is `nil` when no tab holds the document, or while it loads."
  [s]
  (get-in s [:buffers (buffer-id s) :state]))

(defn observed
  "Returns the state `s` with the latest edit to the session's document as a change.
  The edit is what turns the text of `:seen` into the document's text now, as one edit,
  made `by` `:developer` or `:disk`. Nothing changes without a session, without the
  document in a tab, or when its editor state is the one seen. An editor state with the
  same text is only seen."
  [s by]
  (let [a (:assistant s)
        now (document-state s)]
    (if (or (nil? a) (nil? now) (identical? now (:seen a)))
      s
      (let [edit (anchors/edit-between (editor/text (:seen a)) (editor/text now))]
        (assoc s :assistant (cond-> (assoc a :seen now)
                              edit (add-fact :changes {:version (inc (talk/version a))
                                                       :by by
                                                       :edits [edit]})))))))

(defn ended-running
  "Returns the state `s` with the running call of its session ended as failed.
  The reply says `message`, and so does an error note. Nothing changes when no call runs."
  [s message]
  (if-let [call (some-> (:assistant s) talk/running)]
    (update s :assistant #(-> %
                              (add-fact :replies {:call (:id call) :error message})
                              (add-fact :notes {:kind :error :message message})
                              (update :scratch dissoc (:id call))))
    s))

(defn marks
  "What the document of the session `a` shows of each open suggestion, as data.
  Each is `{:id :op :text :status :from :to}`, in the coordinates of the document now.
  A pending or conflicting suggestion covers its range. A stale one has no range, since
  an edit touched it, so it sits at the point its start moved to, with `:from` and `:to`
  the same. A conflicting or stale one has `:why`, the words that say why. An accepted,
  rejected or unplaced suggestion shows nothing."
  [a]
  (vec (for [sugg (:suggestions a)
             :let [st (talk/suggestion-status a sugg)
                   status (:status st)]
             :when (#{:pending :conflicting :stale} status)
             :let [[from to] (if (= :stale status)
                               (let [p (anchors/point-now sugg (:changes a))] [p p])
                               (:range (talk/anchor-of a sugg)))]]
         (cond-> (assoc (select-keys sugg [:id :op :text]) :status status :from from :to to)
           (not= :pending status)
           (assoc :why (notes/text (merge {:kind :not-answered :id (:id sugg) :reason status}
                                          (select-keys st [:by :with]))))))))
