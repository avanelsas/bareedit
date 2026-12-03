(ns bare-edit.spar-host
  "BareEdit's side of the seam with BareSpar in the browser, which joins the two.
  The editor's steps name what is BareSpar's in the `spar` namespace and dispatch it as
  one value, see [[bare-edit.steps/step]]. This namespace defines that one method: it hands
  each such event to [[bare-edit.spar.steps/step]], with a view of the editor as the event
  found it, see [[view]], and does what BareSpar wants of the editor, its effects, after
  the step, see [[run-effect]]. It requires both sides, and neither requires it, so the
  page loads it, and so does every test that drives BareSpar. Without it, an event of
  BareSpar's has no method to go to, and says so.
  The host gives data, not answers: BareSpar sees files as texts and the ranges of their
  forms, never as the editor's states, and decides for itself what it needs of them. It
  answers with data too: its own value under `:spar`, and its effects."
  (:require [bare-edit.editor :as editor]
            [bare-edit.model :as model]
            [bare-edit.protocol :as p]
            [bare-edit.spar.steps :as spar]
            [bare-edit.steps :as steps]
            [clojure.string :as str]))

(defonce ^{:private true
           :doc "The text and form ranges of each editor state read so far, by the state.
  An editor state is an immutable value, so what is read from it never changes, and a tab
  that did not change is not read again. It is a weak map, so a state no tab holds any
  more is let go."}
  read-states
  (js/WeakMap.))

(defn- read-state
  "The text and the top-level form ranges of the editor state `state`, as `{:text :forms}`.
  Each state is read once, see [[read-states]]."
  [state]
  (or (.get read-states state)
      (let [v {:text (editor/text state) :forms (editor/forms state)}]
        (.set read-states state v)
        v)))

(defn- open-files
  "The open files of the state `s`, as `{path {:text :language :repl :forms}}`.
  `:repl` is the REPL that evaluates the file, `:clj` or `:cljs`, or `nil` for one that
  is not evaluated, see [[bare-edit.protocol/kind-for]].
  Each loaded buffer of a project path is there once. Of two buffers on one path, the one
  with the lowest id is taken."
  [s]
  (reduce (fn [m [_ {:keys [path state]}]]
            (if (and (string? path) state (not (contains? m path)))
              (assoc m path (assoc (read-state state) :language (model/language-of path) :repl (p/kind-for path)))
              m))
          {}
          (sort-by key (:buffers s))))

(defn- active
  "The active tab of the state `s`, as `{:path :selection [from to]}`, or `nil`.
  It is `nil` without a loaded tab of a project path."
  [s]
  (let [{:keys [path state]} (get-in s [:buffers (:active s)])]
    (when (and (string? path) state)
      (let [sel (.. state -selection -main)]
        {:path path :selection [(.-from sel) (.-to sel)]}))))

(defn evaluation
  "The results entry `entry` of an evaluation as BareSpar's evaluation, or `nil` without one.
  It is `{:path :repl :form :text-hash :status :value :out :err :message}`, and
  `:experiment` for an experiment's run, so BareSpar does not see how the results column
  is made. `:repl` is the REPL that evaluated it, see [[bare-edit.protocol/kind-for]].
  `:text-hash` is the `hash` of the file's text when it was evaluated. BareSpar hashes
  an open file's text with the same `hash` to tell whether the evaluation is older than
  the file."
  [entry]
  (some-> entry
          (select-keys [:path :form :text-hash :status :value :out :err :message :experiment])
          (assoc :repl (p/kind-for (:path entry)))))

(defn view
  "The editor in the state `s` as BareSpar sees it, a value.
  It is `{:open :active :paths :connected? :last-evaluation}`: the open files, see
  [[open-files]], the active tab, see [[active]], the project's paths, whether the
  server is connected, and the latest evaluation in the results column that ended, see
  [[evaluation]]."
  [s]
  {:open            (open-files s)
   :active          (active s)
   :paths           (:paths s)
   :connected?      (steps/connected? s)
   :last-evaluation (evaluation (first (filter #(and (= :eval (:kind %)) (not= :running (:status %)))
                                               (:results s))))})

(defn- translated
  "The event `event` in BareSpar's terms.
  `[:spar/evaluated entry]` names the editor's results entry, which becomes BareSpar's
  evaluation, see [[evaluation]]. Every other event is BareSpar's already."
  [event]
  (if (= :spar/evaluated (first event))
    [:spar/evaluated (evaluation (second event))]
    event))

(defn tab-of
  "The id of the tab that holds the file `path` in the state `s`, or `nil`.
  Of two tabs on one path, it is the one with the lowest id, as in [[open-files]]."
  [s path]
  (first (sort (steps/buffer-ids-for s path))))

(defn- run-effect
  "Returns the result `r` with BareSpar's effect `fx` done, as the editor's changes and effects.
  BareSpar names what it wants, and the editor decides how:

  - `[:send op args keep]` sends a request, with the keys `keep` kept for its reply, see
    [[bare-edit.steps/send]].
  - `[:run {:path :ns :code :limits :timeout :text-hash :experiment}]` evaluates an
    experiment, with an entry in the results column, see
    [[bare-edit.steps/send-with-entry]].
  - `[:toast kind text]` shows a toast.
  - `[:ask question]` asks `question`, see [[bare-edit.steps/ask]], and
    `[:withdraw kind]` takes back the open questions of `kind`.
  - `[:create-document path language text]` opens a new file in `language` holding `text`
    in a new, active tab, and saves it.
  - `[:save path]` saves the tab of `path` when it has unsaved changes.
  - `[:edit path edits]` makes `edits` in the tab of `path` as one undoable change, see
    [[bare-edit.editor/with-edits]].
  - `[:select path from to]` selects the range in the tab of `path`, and makes it active.
  - `[:open path line]` shows the file `path`: its tab, or else the file opened in a new
    one. The cursor goes to `line` when it is given, and else stays.
  - `[:focus]` sends the keyboard focus to BareSpar's pane.

  An effect that is not one of these is an error."
  [{s :state :as r} fx]
  (let [more (rest fx)]
    (case (first fx)
      :send     (let [[op args keep] more] (steps/send r op args keep))
      :run      (let [[{:keys [path ns code limits timeout text-hash experiment]}] more]
                  (steps/send-with-entry r :eval {:path path :ns ns :line 1 :code code :limits limits :timeout timeout}
                                         {:kind :eval :path path :line 1 :form code
                                          :text-hash text-hash :experiment experiment}))
      :toast    (let [[type text] more] (steps/toast r type text))
      :ask      (steps/change r steps/ask (first more))
      :withdraw (steps/change r update :questions #(filterv (fn [q] (not= (first more) (:kind q))) %))
      :create-document
      (let [[path language text] more
            r (steps/change r steps/add-buffer {:path path :disk-text "" :disk-version :absent
                                                :state (editor/new-state text language)})]
        (steps/save-buffer r (get-in r [:state :active])))
      :save     (let [id (tab-of s (first more))]
                  (cond-> r (some-> (get-in s [:buffers id]) steps/unsaved?) (steps/save-buffer id)))
      :edit     (let [[path edits] more]
                  (if-let [id (tab-of s path)]
                    (steps/change r update-in [:buffers id :state] editor/with-edits edits)
                    r))
      :select   (let [[path from to] more]
                  (if-let [id (tab-of s path)]
                    (steps/change r #(-> % (assoc :active id) (update-in [:buffers id :state] editor/with-selection from to)))
                    r))
      :open     (let [[path line] more]
                  (cond line            (steps/open-at r path line)
                        (tab-of s path) (steps/change r assoc :active (tab-of s path))
                        :else           (steps/step r [:open-file path])))
      :focus    (update r :fx conj [:focus-assistant])
      (throw (ex-info (str "BareSpar's effect is not known: " (pr-str fx)) {:effect fx})))))

(defn- changed-outside-spar
  "The keys of the page state other than `:spar` whose values differ from `before` to `after`.
  BareSpar's step changes only its own value, so a key here is a mistake: compared by
  identity, a value it did not touch is the same value."
  [before after]
  (remove #(or (= :spar %) (identical? (get before %) (get after %)))
          (distinct (concat (keys before) (keys after)))))

(defmethod steps/step ::steps/spar [r event]
  ;; BareSpar's step gets the view and no effects, and gives back its value and its effects
  (let [done (spar/step (assoc r :view (view (:state r)) :fx []) (translated event))]
    (when-let [ks (seq (changed-outside-spar (:state r) (:state done)))]
      (throw (ex-info (str "BareSpar changed the editor's " (str/join ", " ks) ".") {:keys ks})))
    (reduce run-effect (assoc-in r [:state :spar] (get-in done [:state :spar])) (:fx done))))
