(ns bare-edit.spar-host
  "BareEdit's side of the seam with BareSpar in the browser, which joins the two.
  The editor's steps name what is BareSpar's in the `spar` namespace and dispatch it as
  one value, see [[bare-edit.steps/step]]. This namespace defines that one method: it hands
  each such event to [[bare-edit.spar.steps/step]], with a view of the editor as the event
  found it, see [[view]]. It requires both sides, and neither requires it, so the page
  loads it, and so does every test that drives BareSpar. Without it, an event of
  BareSpar's has no method to go to, and says so.
  The host gives data, not answers: BareSpar sees files as texts and the ranges of their
  forms, never as the editor's states, and decides for itself what it needs of them."
  (:require [bare-edit.editor :as editor]
            [bare-edit.model :as model]
            [bare-edit.protocol :as p]
            [bare-edit.spar.steps :as spar]
            [bare-edit.steps :as steps]))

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

(defmethod steps/step ::steps/spar [r event]
  (-> r
      (assoc :view (view (:state r)))
      (spar/step (translated event))
      (dissoc :view)))
