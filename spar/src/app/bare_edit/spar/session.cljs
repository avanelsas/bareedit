(ns bare-edit.spar.session
  "BareSpar's session, as pure functions of it.
  BareSpar's value in the browser, under `:spar`, holds `:session`, the open session or
  none, `:pane`, `:settings`, `:privacy-noted?` and `:next-call`. The session is the facts
  of [[bare-edit.spar.talk/empty-session]], with `:kind`, `:path`, `:seen`, the text each
  watched file had when last seen, `:scratch`, what arrived for a running call,
  `:last-sent`, the latest request body, and `:queued`, the messages that wait for the
  running reply, see [[bare-edit.spar.talk/messages-text]]. Only the facts are history."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.talk :as talk]
            [clojure.set :as set]))

(defn start
  "A new session of the assistant `kind`, on the document `path` whose text is `text` now.
  An assistant bound to no document has no `path`."
  [kind path text]
  (merge talk/empty-session
         {:kind kind :path path :seen (if path {:document text} {})
          :scratch {} :last-sent nil :queued []}))

(defn watching
  "Returns the session `a` watching the file `path`, whose text is `text` now.
  A file it watches already is left as it is."
  [a path text]
  (cond-> a
    (and path text (not (contains? (:seen a) path))) (assoc-in [:seen path] text)))

(defn add-fact
  "Returns the session `a` with `fact` added to its list `k`, with the next `:t`."
  [a k fact]
  (update a k conj (assoc fact :t (talk/next-t a))))

(defn run-of
  "The run of the session `a` that the evaluation `e` is the result of, or `nil`."
  [a e]
  (when-let [id (:experiment e)]
    (some #(when (= id (:run/suggestion %)) %) (:runs a))))

(defn runs-going
  "The runs of the session `a` whose result has not come back."
  [a]
  (let [stopped (set (keep #(when (= :experiment (:evaluation/source %)) (:evaluation/suggestion %))
                           (:evaluations a)))]
    (remove #(stopped (:run/suggestion %)) (:runs a))))

(defn evaluation-ended
  "Returns the session `a` after the evaluation `e`, or `nil`, ended.
  An experiment's run becomes an evaluation of its thread, with a note. A failed
  evaluation of the developer's, in an assistant about code, gets a note that offers to
  send it. Any other changes nothing."
  [a e]
  (let [run (run-of a e)]
    (cond
      run
      (-> a
          (add-fact :evaluations (assoc (talk/evaluation e (:run/thread run) :experiment)
                                        :evaluation/suggestion (:run/suggestion run)
                                        :evaluation/path (:run/path run)))
          (add-fact :notes {:kind :experiment-ran :id (:run/suggestion run) :status (:status e)}))

      (and (assistants/levels? (:kind a)) (= :error (:status e)) (not (:experiment e)))
      (add-fact a :notes {:kind :offer-send})

      :else a)))

(defn renamed
  "Returns the session `a` after the file `from` was renamed `to`.
  The session follows its document. Open suggestions in renamed code stay with the old
  name, and a note says so."
  [a from to]
  (let [open (seq (filter #(= from (:suggestion/path (:suggestion %))) (talk/pending a)))]
    (cond-> a
      (= from (:path a)) (assoc :path to)
      open               (add-fact :notes {:kind :renamed-away :from from :to to}))))

(defn text-in
  "The text of `file` as the open files `open` hold it, or `nil` when none does.
  `file` is a project path, or `:document` for the session `a`'s document."
  [a open file]
  (get-in open [(if (= :document file) (:path a) file) :text]))

(defn line-of
  "The line of the position `pos` in the text `text`, from 1."
  [text pos]
  (let [end (min pos (count text))]
    (loop [at 0 line 1]
      (let [nl (.indexOf text "\n" at)]
        (if (and (<= 0 nl) (< nl end))
          (recur (inc nl) (inc line))
          line)))))

(defn suggestion-line
  "The line, from 1, where the start of the suggestion `s` of the session `a` is now, or `nil`.
  It is the line in the text of the open files `open`, also for a stale suggestion. For a
  file in no tab, it is the line in the text the suggestion's call saw."
  [a open s]
  (let [path (:suggestion/path s)
        from (anchors/point-now s (talk/changes-of a path))
        text (text-in a open path)
        seen (when-not (= :document path) (get-in (talk/call-of a (:suggestion/call s)) [:call/code path]))]
    (when from
      (some-> (or text seen) (line-of from)))))

(defn- watch-opened
  "Returns the session `a` watching the code files with suggestions that `open` now holds.
  What differs from the text their call saw is a change by the disk. A suggestion whose
  call saw another text is lost."
  [open a]
  (reduce (fn [a [file suggs]]
            (let [now (text-in a open file)]
              (if (or (nil? now) (contains? (:seen a) file))
                a
                (let [text-of (fn [sugg] (get-in (talk/call-of a (:suggestion/call sugg)) [:call/code file]))
                      ;; by when the points arrived: a closed file's disk edits change no version
                      base (text-of (last (sort-by :t suggs)))
                      edit (when base (anchors/edit-between base now))
                      version (talk/next-version a)
                      a (cond-> (assoc-in a [:seen file] now)
                          edit (add-fact :changes {:change/path file :change/version version :change/by :disk
                                                   :change/edits [edit]}))]
                  (reduce (fn [a sugg] (add-fact a :lost {:lost/suggestion (:suggestion/id sugg) :lost/version version}))
                          a
                          (filter #(not= base (text-of %)) suggs))))))
          a
          (group-by :suggestion/path (filter #(let [path (:suggestion/path %)]
                                                (and (string? path) (not (contains? (:seen a) path))))
                                             (:suggestions a)))))

(defn observed
  "Returns the session `a` with the latest edit to each file it watches as a change.
  `open` is the view's `{path {:text}}`. Each change is one edit, made `by` `:developer` or
  `:disk`. A file `open` lacks is unchanged."
  [a open by]
  (reduce (fn [a [path seen]]
            (let [now (text-in a open path)]
              (if (or (nil? now) (= now seen))
                a
                (let [edit (anchors/edit-between seen now)]
                  (cond-> (assoc-in a [:seen path] now)
                    edit (add-fact :changes {:change/path    path
                                             :change/version (talk/next-version a)
                                             :change/by      by
                                             :change/edits   [edit]}))))))
          (watch-opened open a)
          (sort-by (comp str key) (:seen a))))

(defn ended-running
  "Returns the session `a` with its running call ended as failed.
  The reply says `message`, and so does an error note. Nothing changes when no call runs."
  [a message]
  (if-let [call (talk/running a)]
    (-> a
        (add-fact :replies (talk/failed-reply call message))
        (add-fact :notes {:kind :error :message message})
        (update :scratch dissoc (:call/id call)))
    a))

(def ^:private marked-keys
  "The keys of a suggestion that its mark in a file shows, each with its key there."
  {:suggestion/id :id :suggestion/op :op :suggestion/text :text})

(defn marks
  "What the file `path` shows of each open suggestion of the session `a`, as data.
  `path` is a project path or `:document`. Each mark is `{:id :op :text :status :from :to}`
  in the file's coordinates now, with `:why` for a conflicting or stale one, whose `:from`
  and `:to` are the same when stale. Decided, unplaced and lost suggestions and
  experiments show nothing."
  [a path]
  (vec (for [sugg (:suggestions a)
             :when (and (= path (:suggestion/path sugg)) (not= :run (:suggestion/op sugg)))
             :let [st (talk/suggestion-status a sugg)
                   status (:status st)]
             :when (and (#{:pending :conflicting :stale} status) (not (:lost st)))
             :let [[from to] (if (= :stale status)
                               (let [p (anchors/point-now sugg (talk/changes-of a path))] [p p])
                               (:range (talk/anchor-of a sugg)))]]
         (cond-> (assoc (set/rename-keys (select-keys sugg (keys marked-keys)) marked-keys)
                        :status status :from from :to to)
           (not= :pending status)
           (assoc :why (notes/text (merge {:kind :not-answered :id (:suggestion/id sugg) :reason status}
                                          (talk/why-not-pending st))))))))
