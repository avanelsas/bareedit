(ns bare-edit.spar-host
  "BareEdit's side of the seam with BareSpar in the browser.
  It is the method of [[bare-edit.steps/step]] for BareSpar's events: it hands each to
  [[bare-edit.spar.steps/step]] with a [[view]] of the editor, and runs the effects that
  come back, see [[run-effect]]. BareSpar sees files as texts and the ranges of their
  forms, never as the editor's states. The page loads this namespace, and so do the
  editor's tests of the seam."
  (:require [bare-edit.editor :as editor]
            [bare-edit.model :as model]
            [bare-edit.protocol :as p]
            [bare-edit.spar.steps :as spar]
            [bare-edit.steps :as steps]
            [clojure.set :as set]))

(defonce ^{:private true
           :doc "The text and form ranges of each editor state read so far, by the state.
  An editor state is an immutable value, so what is read from it never changes, and a tab
  that did not change is not read again. It is a weak map, so a state no tab holds any
  more is let go."}
  read-states
  (js/WeakMap.))

(defn- read-state
  "The text and top-level form ranges of the editor state `state`, as `{:text :forms}`."
  [state]
  (or (.get read-states state)
      (let [v {:text (editor/text state) :forms (editor/forms state)}]
        (.set read-states state v)
        v)))

(defn- open-files
  "The open files of the state `s`, as `{path {:text :language :repl :forms}}`.
  Of two buffers on one path, the one with the lowest id is taken."
  [s]
  (reduce (fn [m [_ {:buffer/keys [path state]}]]
            (if (and (string? path) state (not (contains? m path)))
              (assoc m path (assoc (read-state state) :language (model/language-of path) :repl (p/kind-for path)))
              m))
          {}
          (sort-by key (:buffers s))))

(defn- active
  "The active tab of the state `s`, as `{:path :selection [from to]}`, or `nil`."
  [s]
  (let [{:buffer/keys [path state]} (get-in s [:buffers (:active s)])]
    (when (and (string? path) state)
      (let [sel (.. state -selection -main)]
        {:path path :selection [(.-from sel) (.-to sel)]}))))

(def ^:private evaluation-keys
  "The keys of a results entry that BareSpar's evaluation takes, each with its key there."
  {:entry/path :path :entry/form :form :entry/text-hash :text-hash :entry/status :status
   :entry/value :value :entry/out :out :entry/err :err :entry/message :message
   :entry/experiment :experiment})

(defn evaluation
  "The results entry `entry` as BareSpar's evaluation, or `nil` without one.
  It is `{:path :repl :form :text-hash :status :value :out :err :message}`, with
  `:experiment` for an experiment's run. `:text-hash` is the `hash` of the file's text
  when it was evaluated."
  [entry]
  (some-> entry
          (select-keys (keys evaluation-keys))
          (set/rename-keys evaluation-keys)
          (assoc :repl (p/kind-for (:entry/path entry)))))

(defn view
  "The editor in the state `s` as BareSpar sees it, a value.
  It is `{:open :active :paths :connected? :last-evaluation}`, see [[evaluation]]."
  [s]
  {:open            (open-files s)
   :active          (active s)
   :paths           (:paths s)
   :connected?      (steps/connected? s)
   :last-evaluation (evaluation (first (filter #(and (= :eval (:entry/kind %)) (not= :running (:entry/status %)))
                                               (:results s))))})

(defn- translated
  "The event `event` in BareSpar's terms.
  A `[:spar/evaluated entry]` gets BareSpar's [[evaluation]] of the entry."
  [event]
  (if (= :spar/evaluated (first event))
    [:spar/evaluated (evaluation (second event))]
    event))

(defn tab-of
  "The id of the tab that holds the file `path` in the state `s`, or `nil`.
  Of two tabs on one path, it is the one with the lowest id."
  [s path]
  (first (sort (steps/buffer-ids-for s path))))

(defn document-text
  "The text of the document of BareSpar's session in the state `s`, or `nil`.
  It is the text of the [[tab-of]] its path, or `nil` when no tab holds it."
  [s]
  (when-let [path (get-in s [:spar :session :path])]
    (some-> (get-in s [:buffers (tab-of s path) :buffer/state]) read-state :text)))

(defn- run-effect
  "Returns the result `r` with BareSpar's effect `fx` done, as the editor's changes and effects.
  An effect it does not know throws."
  [{s :state :as r} fx]
  (let [more (rest fx)]
    (case (first fx)
      :send     (let [[op args keep] more] (steps/send r op args keep))
      :run      (let [[{:keys [path ns code limits timeout text-hash experiment]}] more]
                  (steps/send-with-entry r :eval {:path path :ns ns :line 1 :code code :limits limits :timeout timeout}
                                         {:entry/kind :eval :entry/path path :entry/line 1 :entry/form code
                                          :entry/text-hash text-hash :entry/experiment experiment}))
      :toast    (let [[type text] more] (steps/toast r type text))
      :ask      (steps/change r steps/ask (first more))
      :withdraw (steps/change r update :questions #(filterv (fn [q] (not= (first more) (:kind q))) %))
      :create-document
      (let [[path language text] more
            r (steps/change r steps/add-buffer {:buffer/path path :buffer/disk p/absent-file
                                                :buffer/state (editor/new-state text language)})]
        (steps/save-buffer r (get-in r [:state :active])))
      :save     (let [id (tab-of s (first more))]
                  (cond-> r (some-> (get-in s [:buffers id]) steps/unsaved?) (steps/save-buffer id)))
      :edit     (let [[path edits] more]
                  (if-let [id (tab-of s path)]
                    (steps/change r update-in [:buffers id :buffer/state] editor/with-edits edits)
                    r))
      :select   (let [[path from to] more]
                  (if-let [id (tab-of s path)]
                    (steps/change r #(-> % (assoc :active id) (update-in [:buffers id :buffer/state] editor/with-selection from to)))
                    r))
      :open     (let [[path line] more]
                  (cond line            (steps/open-at r path line)
                        (tab-of s path) (steps/change r assoc :active (tab-of s path))
                        :else           (steps/step r [:open-file path])))
      :focus    (update r :fx conj [:focus-assistant])
      (throw (ex-info (str "BareSpar's effect is not known: " (pr-str fx)) {:effect fx})))))

(defmethod steps/step ::steps/spar [{s :state :as r} event]
  ;; BareSpar's step gets three values and gives back its value and its effects
  (let [done (spar/step {:spar (:spar s) :view (view s) :fx []} (translated event))]
    (reduce run-effect (assoc-in r [:state :spar] (:spar done)) (:fx done))))
