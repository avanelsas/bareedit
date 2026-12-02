(ns bare-edit.spar.session
  "The exploration session inside the page state, as pure functions of that state.
  The session is the map under `:assistant`: the facts of
  [[bare-edit.spar.talk/empty-session]], and also `:kind`, the assistant it is, see
  [[bare-edit.spar.assistants/assistants]], `:path`, the document's project path, or `nil` for
  an assistant bound to no document, `:seen`, the text each file it watches had when the
  session last saw it, by the file, see [[file-state]], so its changes are counted from
  there, `:scratch`, the move and the text
  that arrived for a call while it runs, by call id, `:last-sent`, `{:call :body}`, the
  request body of the latest call that ended, and `:queued`, a message that waits for the running reply to
  end. Only the facts are history. The rest is kept for a short time and may be replaced."
  (:require [bare-edit.protocol]
            [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.talk :as talk]))

(defn start
  "Returns the state `s` with a new session of the assistant `kind`, on the document `path`.
  `text` is the document's text now, from which its changes are counted. An assistant
  bound to no document has no `path`, and watches no file yet."
  [s kind path text]
  (assoc s :assistant (merge talk/empty-session
                             {:kind kind :path path :seen (if path {:document text} {})
                              :scratch {} :last-sent nil :queued nil})))

(defn watching
  "Returns the session `a` watching the file `path`, whose text is `text` now.
  Its changes are counted from then on. A file it watches already is unchanged, since its
  changes are counted from earlier."
  [a path text]
  (cond-> a
    (and path text (not (contains? (:seen a) path))) (assoc-in [:seen path] text)))

(declare document-state state-of)

(defn file-state
  "The editor state of the file `file` in the state `s`, or `nil`.
  A change or a suggestion names its file as `:file`. The session's document is
  `:document`, so its changes and suggestions follow it when it is renamed. Any other file,
  such as code in a coding session, is its project path."
  [s file]
  (if (= :document file) (document-state s) (state-of s file)))

(defn add-fact
  "Returns the session `a` with `fact` added to its list `k`, with the next `:t`."
  [a k fact]
  (update a k conj (assoc fact :t (talk/next-t a))))

(defn evaluation-ended
  "Returns the state `s` after `reply` ended an evaluation, as its session sees it.
  The evaluation is the results entry the reply fills. An experiment's, whose entry names
  the `:experiment` it ran, one of the session's `:runs`, becomes an evaluation fact of
  its thread, with its result cut, see [[bare-edit.spar.talk/cut]], since the yes
  that ran it covers sending it, and a note says how it ended. Any other evaluation the
  developer made, one with an entry, that failed while an assistant whose questions are
  about code is open, gets a note written by BareSpar that offers to send it, and no
  call is made. An evaluation with no entry, such as the setup of a scratch namespace, is
  offered nothing: when it fails, the experiment after it fails too, and says why."
  [s reply]
  (let [a (:assistant s)
        entry (some #(when (= (:id reply) (:id %)) %) (:results s))
        run (when-let [id (:experiment entry)] (some #(when (= id (:suggestion %)) %) (:runs a)))]
    (cond
      (nil? a) s

      run
      (update s :assistant
              #(-> %
                   (add-fact :evaluations {:id        (inc (count (:evaluations %)))
                                           :thread    (:thread run)
                                           :source    :experiment
                                           :suggestion (:suggestion run)
                                           :repl      (bare-edit.protocol/kind-for (:path run))
                                           :path      (:path run)
                                           :text-hash (:text-hash entry)
                                           :form      (:form entry)
                                           :status    (:status reply)
                                           :value     (some-> (:value reply) talk/cut)
                                           :out       (some-> (:out reply) talk/cut)
                                           :err       (some-> (:err reply) talk/cut)
                                           :message   (:message reply)})
                   (add-fact :notes {:kind :experiment-ran :id (:suggestion run) :status (:status reply)})))

      (and (assistants/levels? (:kind a)) (= :error (:status reply)) entry (not (:experiment entry)))
      (update s :assistant add-fact :notes {:kind :offer-send})

      :else s)))

(defn renamed
  "Returns the state `s` after the file `from` was renamed `to`, as its session sees it.
  When `from` is the session's document, the session follows it to `to`, since it is
  still the same document. When `from` is code with open suggestions of the session,
  they stay with the old name, since they are facts about that file, and a note says
  so. Without a session, nothing changes."
  [s from to]
  (if-let [a (:assistant s)]
    (let [open (seq (filter #(= from (:file (:suggestion %))) (talk/pending a)))]
      (cond-> s
        (= from (:path a)) (assoc-in [:assistant :path] to)
        open               (update :assistant add-fact :notes {:kind :renamed-away :from from :to to})))
    s))

(defn buffer-of
  "The id of the buffer that holds the file `path` in the state `s`, or `nil`."
  [s path]
  (when path
    (first (sort (keep (fn [[id b]] (when (= path (:path b)) id)) (:buffers s))))))

(defn state-of
  "The editor state of the file `path` in the state `s`, or `nil`.
  It is `nil` when no tab holds the file, or while it loads."
  [s path]
  (get-in s [:buffers (buffer-of s path) :state]))

(defn buffer-id
  "The id of the buffer that holds the session's document in the state `s`, or `nil`."
  [s]
  (buffer-of s (get-in s [:assistant :path])))

(defn document-state
  "The editor state of the session's document in the state `s`, or `nil`.
  It is `nil` when no tab holds the document, or while it loads."
  [s]
  (state-of s (get-in s [:assistant :path])))

(defn wanted
  "The files whose texts the session `a` needs to see, as a set.
  They are each file it has seen, with its document as `:document`, and each code file it
  has suggestions in, which it watches once a tab holds it, see [[watch-opened]]. BareEdit
  gives their texts to [[observed]]."
  [a]
  (into (set (keys (:seen a))) (filter string? (map :file (:suggestions a)))))

(defn- watch-opened
  "Returns the session `a` watching each code file with suggestions that it did not watch.
  Such a file was in no tab when its suggestions came, as after a review of changes. Once
  `documents` holds its text, its changes are counted from then, and what differs
  from the text the latest call about it saw, by when its suggestions arrived, is a change
  of its own, made by the disk, so its suggestions follow it. A suggestion whose call saw
  another text cannot be followed through that change, so it is lost, a fact, and shows as
  changed, not in a wrong place."
  [documents a]
  (reduce (fn [a [file suggs]]
            (let [now (get-in documents [file :text])]
              (if (or (nil? now) (contains? (:seen a) file))
                a
                (let [text-of (fn [sugg] (get-in (first (filter #(= (:call sugg) (:id %)) (:calls a))) [:code file]))
                      ;; by when the points arrived: a closed file's disk edits change no version
                      base (text-of (last (sort-by :t suggs)))
                      edit (when base (anchors/edit-between base now))
                      version (inc (talk/version a))
                      a (cond-> (assoc-in a [:seen file] now)
                          edit (add-fact :changes {:file file :version version :by :disk :edits [edit]}))]
                  (reduce (fn [a sugg] (add-fact a :lost {:suggestion (:id sugg) :version version}))
                          a
                          (filter #(not= base (text-of %)) suggs))))))
          a
          (group-by :file (filter #(and (string? (:file %)) (not (contains? (:seen a) (:file %))))
                                  (:suggestions a)))))

(defn observed
  "Returns the state `s` with the latest edit to each file the session watches as a change.
  `documents` holds the text of each file now, `{file {:text}}`, as BareEdit gives them for
  the files the session [[wanted]], with its document as `:document`. For
  each file of `:seen`, the edit is what turns the text seen into the file's text now, as
  one edit, made `by` `:developer` or `:disk`, and the change names its `:file`, see
  [[file-state]]. Nothing changes for a file `documents` lacks, since no tab holds it, or
  whose text is the one seen. A code file with suggestions that opened since is watched
  from now on, see [[watch-opened]]."
  [s documents by]
  (if-let [a (:assistant s)]
    (assoc s :assistant
           (reduce (fn [a [path seen]]
                     (let [now (get-in documents [path :text])]
                       (if (or (nil? now) (= now seen))
                         a
                         (let [edit (anchors/edit-between seen now)]
                           (cond-> (assoc-in a [:seen path] now)
                             edit (add-fact :changes {:file path
                                                      :version (inc (talk/version a))
                                                      :by by
                                                      :edits [edit]}))))))
                   (watch-opened documents a)
                   (sort-by (comp str key) (:seen a))))
    s))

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
  "What the file `path` shows of each open suggestion of the session `a` in it, as data.
  `path` is a project path, or `:document` for the session's document, see [[file-state]].
  Each is `{:id :op :text :status :from :to}`, in the coordinates of the file now.
  A pending or conflicting suggestion covers its range. A stale one has no range, since
  an edit touched it, so it sits at the point its start moved to, with `:from` and `:to`
  the same. A conflicting or stale one has `:why`, the words that say why. An accepted,
  rejected, unplaced or lost suggestion shows nothing, and neither does an experiment,
  which has no place in the text."
  [a path]
  (vec (for [sugg (:suggestions a)
             :when (and (= path (:file sugg)) (not= :run (:op sugg)))
             :let [st (talk/suggestion-status a sugg)
                   status (:status st)]
             :when (and (#{:pending :conflicting :stale} status) (not (:lost st)))
             :let [[from to] (if (= :stale status)
                               (let [p (anchors/point-now sugg (talk/changes-of a path))] [p p])
                               (:range (talk/anchor-of a sugg)))]]
         (cond-> (assoc (select-keys sugg [:id :op :text]) :status status :from from :to to)
           (not= :pending status)
           (assoc :why (notes/text (merge {:kind :not-answered :id (:id sugg) :reason status}
                                          (select-keys st [:by :with]))))))))
