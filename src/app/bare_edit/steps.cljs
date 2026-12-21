(ns bare-edit.steps
  "What happens on each event, as pure functions from a state to a new state and effects.
  A step takes a result, `{:state s :fx []}`, and an event, a vector, and returns the
  result with the new state and the effects to run, as data, see [[effect-kinds]].
  [[bare-edit.app/dispatch!]] stores the state once and then runs the effects, so a step
  never touches the atom, the socket or the page."
  (:require [bare-edit.editor :as editor]
            [bare-edit.model :as model]
            [bare-edit.protocol :as p]
            [bare-edit.search :as search]
            [bare-edit.settings :as settings]
            [bare-edit.spar.assistants :as assistants]
            [clojure.set :as set]
            [clojure.string :as str]))

(defn spar-name?
  "Whether `k` is a keyword in the `spar` namespace, which names what is BareSpar's."
  [k]
  (and (keyword? k) (= "spar" (namespace k))))

(declare step)

(def initial-state
  "The state when the page loads, before the connection opens.
  `:conn` is `:connecting`, `:open`, `:reconnecting` or `:closed`, `:results` is newest
  first, see [[add-entry]], and `:palette` is `{:kind :query}` when open."
  {:conn :connecting
   :reconnects 0
   :config nil
   :project nil
   :read-only? false
   :repl {}
   :next-id 1
   :next-buffer 1
   :pending {}
   :paths []
   :unreadable []
   :expanded []
   :buffers {}
   :tabs []
   :active nil
   :reopen nil
   :questions []
   :palette nil
   :find nil
   :results []
   :results-open? true
   :unfolded #{}
   :spar {}
   :settings-problems []})

(def effect-kinds
  "Every kind of effect a step can return, as the first element of the effect.
  They are `[:send request]`, `[:toast type message]`, `[:focus-editor]`, `[:edit id]`,
  `[:goto line]`, `[:completed token candidates]`, `[:focus-find]`,
  `[:find-in-editor id query]`, `[:reveal-hit]`, `[:focus-assistant]` and `[:reconnect ms]`."
  #{:send :toast :focus-editor :edit :goto :completed :focus-find :find-in-editor :reveal-hit
    :focus-assistant :reconnect})

(def after-sync
  "The kinds of effect that run after the editor's view is synced with the state.
  Syncing to a new buffer focuses the editor, so these come after it."
  #{:focus-assistant})

(def reconnect-delays-ms
  "How long the page waits before each try to connect again, in milliseconds, in order.
  Together they outlast the server's wait, [[bare-edit.protocol/close-wait-ms]]. After the
  last, the page gives up."
  (vec (concat [0 250 500] (repeat (+ 10 (quot p/close-wait-ms 1000)) 1000))))

;; ── Results ─────────────────────────────────────────────────────────────────

(defn result
  "A result holding the state `s` and no effects yet."
  [s]
  {:state s :fx []})

(defn change
  "Returns the result `r` with `f` and `args` applied to its state, as in `update`."
  [r f & args]
  (apply update r :state f args))

(defn toast
  "Returns the result `r` with a toast of `type` showing `message` added to its effects."
  [r type message]
  (update r :fx conj [:toast type message]))

(defn connected?
  "Whether the state `s` has an open connection to the server."
  [s]
  (= :open (:conn s)))

(defn next-request-id
  "The id that the next request sent from the state `s` gets, see [[send]]."
  [s]
  (:next-id s))

(defn send
  "Returns the result `r` with a request for the operation `op` with `args` to send.
  It is kept in `:pending` until its reply. `local` are keys kept with it and never sent,
  such as a save's `:then`. Without a connection, a toast says so instead."
  ([r op args] (send r op args nil))
  ([{s :state :as r} op args local]
   (if-not (connected? s)
     (toast r :error (if (= :reconnecting (:conn s))
                       "Reconnecting to bareedit. Try again in a moment."
                       "Not connected to bareedit. Restart it to keep editing."))
     (let [req (p/request op (next-request-id s) args)]
       (-> r
           (change #(-> %
                        (update :next-id inc)
                        (assoc-in [:pending (:id req)] (merge req local))))
           (update :fx conj [:send req]))))))

;; ── Buffers ─────────────────────────────────────────────────────────────────

(defn loading?
  "Whether the buffer `b` still waits for its file, so it has no `:buffer/disk` yet."
  [b]
  (not (contains? b :buffer/disk)))

(defn buffer-text
  "The text of a buffer, from the editor state in its `:buffer/state`, or `\"\"` while it loads."
  [{:buffer/keys [state]}]
  (if state (editor/text state) ""))

(defn unsaved?
  "Whether the buffer `b` has text that differs from the disk. A loading buffer has none."
  [{:buffer/keys [state disk] :as b}]
  (and (not (loading? b))
       (not (editor/same-text? state (:file/text disk)))))

(defn buffer-ids-for
  "The ids of the buffers in the state `s` that hold the file `path`."
  [s path]
  (keep (fn [[id b]] (when (= path (:buffer/path b)) id)) (:buffers s)))

(def path-questions
  "The kinds of question whose `:path` the developer types, see [[ask]]."
  #{:new-file :rename :delete :spar/new-document})

(defn question-problem
  "Why the path typed in `question`, the first in the state `s`, cannot be used, or `nil`.
  The answer is a sentence, see [[bare-edit.model/path-problem]]."
  [s {:keys [kind buffer path language]}]
  (or (if (= :delete kind) (model/place-problem path) (model/path-problem path))
      (let [to (model/normalize-path path)]
        (or (when (and language (not= language (model/language-of to)))
              (str "The file must be " (str/capitalize (name language)) "."))
            (case kind
              :spar/new-document
              (when (or (some #{to} (:paths s)) (seq (buffer-ids-for s to)))
                "A file with that path exists. Choose another, or open it and start again to continue it.")
              :rename
              (when (not= to (get-in s [:buffers buffer :buffer/path]))
                (cond (some #{to} (:paths s))       "A file with that path exists."
                      (seq (buffer-ids-for s to))   "That file is open in a tab."))
              nil)))))

(defn unsaved-in
  "The paths among `paths` that a buffer in the state `s` holds with unsaved changes, as a set."
  [s paths]
  (set (for [path paths
             id   (buffer-ids-for s path)
             :when (unsaved? (get-in s [:buffers id]))]
         path)))

(defn never-saved?
  "Whether the buffer `b` holds a file that was never written to disk."
  [b]
  (= :absent (get-in b [:buffer/disk :file/version])))

(defn deletion-in
  "What deleting `place`, a normalized path, would remove in the state `s`.
  It is [[bare-edit.model/deletion]], except where the tree shows nothing at `place` and a
  buffer holds it as a file never saved. That one is of the kind `:never-saved`, with the
  ids of those buffers as `:deletion/buffers`."
  [s place]
  (let [{:deletion/keys [kind] :as d} (model/deletion place (:paths s))
        new-ids (filterv #(never-saved? (get-in s [:buffers %])) (buffer-ids-for s place))]
    (if (and (= :unlisted kind) (seq new-ids))
      (assoc d :deletion/kind :never-saved :deletion/buffers new-ids)
      d)))

(defn deleted-text
  "The toast after `place` was deleted with the files `files`."
  [place files]
  (let [n (count files)]
    (case (:deletion/kind (model/deletion place files))
      :file     (str "Deleted " (model/file-name place) ".")
      :folder   (str "Deleted " place " and its " (model/files-text n) ".")
      :unlisted (str "Deleted " place "."))))

(defn- rename-buffers
  "Returns the state `s` with every buffer of the file `from` holding the file `to`.
  The buffers keep their text and history, and take the language of `to`."
  [s from to]
  (let [language (model/language-of to)
        moved    (fn [b] (cond-> (assoc b :buffer/path to)
                           (and (:buffer/state b) (not= language (model/language-of from)))
                           (update :buffer/state editor/with-language language)))]
    (reduce #(update-in %1 [:buffers %2] moved) s (buffer-ids-for s from))))

(defn busy?
  "Whether, in the state `s`, a save, a rename or a delete of the file `path` waits for its reply."
  [s path]
  (some #(case (:op %)
           :save   (= path (:path %))
           :rename (= path (:from %))
           :delete (some #{path} (:files %))
           false)
        (vals (:pending s))))

(defn- busy-toast
  "Returns the result `r` with a toast saying a save, rename or delete of `path` still waits."
  [r path]
  (toast r :info (str "Still saving, renaming or deleting " (model/file-name path) ".")))

(defn blocked?
  "Whether the state `s` has a question open, so commands wait until it is answered."
  [s]
  (boolean (seq (:questions s))))

(defn ask
  "Returns the state `s` with `question` added to the end of the queue of open questions.
  A question is a map with a `:kind`: `:close`, `:disk-change`, `:new-file`, `:rename`,
  `:delete`, `:confirm-delete`, `:spar/new-document` or `:spar/experiment`. One of the
  same kind about the same buffer and experiment replaces the one there. Asking closes an
  open palette."
  [s question]
  (let [about (juxt :kind :buffer :experiment)
        same? #(= (about %) (about question))]
    (-> s
        (assoc :palette nil)
        (update :questions (fn [qs] (if (some same? qs)
                                      (mapv #(if (same? %) question %) qs)
                                      (conj qs question)))))))

(defn close-buffer
  "Returns the state `s` without the buffer `id`, its tab and the questions about it.
  When it was the active tab, the tab in its place, or else the one before, becomes active."
  [s id]
  (let [tabs (vec (remove #{id} (:tabs s)))
        i    (.indexOf (:tabs s) id)]
    (-> s
        (update :buffers dissoc id)
        (update :questions #(filterv (fn [q] (not= id (:buffer q))) %))
        (assoc :tabs tabs)
        (update :active #(if (= % id) (get tabs (min i (dec (count tabs)))) %)))))

(defn with-disk
  "Returns the buffer `b` with `disk`, the file `{:file/text :file/version}`, as its text and disk.
  An open buffer takes the text as one undoable change."
  [{:buffer/keys [state path] :as b} {:file/keys [text] :as disk}]
  (assoc b :buffer/disk disk
           :buffer/state (if state
                           (editor/replaced state text)
                           (editor/new-state text (model/language-of path)))))

(defn apply-disk
  "Returns the state `s` after the buffer `id` meets `disk`, the file as read.
  A file read without its text has the version the buffer holds.
  See [[bare-edit.model/disk-action]]."
  [s id disk]
  (let [b (get-in s [:buffers id])]
    (if (loading? b)
      (cond-> s (contains? disk :file/text) (assoc-in [:buffers id] (with-disk b disk)))
      (case (model/disk-action (unsaved? b) (get-in b [:buffer/disk :file/version]) (:file/version disk))
        :none         s
        :reload       (assoc-in s [:buffers id] (with-disk b disk))
        :ask          (ask s {:kind :disk-change :buffer id :disk disk})
        :close        (close-buffer s id)
        :mark-deleted (update-in s [:buffers id] assoc :buffer/disk p/absent-file :buffer/deleted? true)))))

;; ── The results column ──────────────────────────────────────────────────────

(def max-results
  "How many entries the results column keeps. Older ones are dropped."
  100)

(defn add-entry
  "Returns the state `s` with `entry` at the top of the results column.
  An entry has a `:entry/id` and a `:entry/kind`, `:eval`, `:doc` or `:out`. An `:eval`
  has `:entry/path`, `:entry/line`, `:entry/form` and `:entry/text-hash`, and
  `:entry/experiment` for an experiment's run. A `:doc` has
  `:entry/path` and `:entry/sym`. Its `:entry/status` is `:running` while its request waits,
  and the reply adds the keys of [[reply-keys]]. Only the newest [[max-results]] are kept."
  [s entry]
  (update s :results #(into [entry] (take (dec max-results)) %)))

(defn show-results
  "Returns the state `s` with the results column shown."
  [s]
  (assoc s :results-open? true))

(defn entry-of
  "The results entry `id` in the state `s`, or `nil` when it is not there."
  [s id]
  (some #(when (= id (:entry/id %)) %) (:results s)))

(defn update-entry
  "Returns the state `s` with `f` and `args` applied to the results entry `id`, if it is there."
  [s id f & args]
  (update s :results (fn [rs] (mapv #(if (= id (:entry/id %)) (apply f % args) %) rs))))

(defn record-repl
  "Returns the state `s` with what an evaluation of the file at `path` says about its REPL.
  `reply` gives the `:status` and the `:message`, kept per session kind under `:repl`."
  [s path {:keys [status message]}]
  (if-let [kind (p/kind-for path)]
    (assoc-in s [:repl kind] {:status status :message message})
    s))

(defn send-with-entry
  "Returns the result `r` with a request for `op` with `args` to send, and `entry` for it.
  The entry is `:running` with the request's id, see [[add-entry]] and [[record-repl]]."
  [{s :state :as r} op args entry]
  (if (connected? s)
    (-> r
        (send op args)
        (change #(cond-> (-> % (add-entry (assoc entry :entry/id (:next-id s) :entry/status :running)) show-results)
                   (#{:eval :load-file} op) (record-repl (:path args) {:status :running}))))
    (send r op args)))

(defn- active-buffer
  "The active buffer of the state `s`, when it is loaded, or `nil`."
  [s]
  (let [b (get-in s [:buffers (:active s)])]
    (when-not (loading? b) b)))

(def ^:private settings-refusal
  "The toast for a command that works on project files only, run on the settings file."
  [:toast :info "The settings file is not in the project, so it is not renamed or evaluated."])

(defn- project-only
  "Returns the result `r` after `f`, or with a toast when the active tab is the settings file."
  [{s :state :as r} f]
  (if (model/settings? (:buffer/path (active-buffer s)))
    (update r :fx conj settings-refusal)
    (f r)))

(defn evaluate
  "Returns the result `r` with the form that `form-at` finds in the active buffer evaluated.
  `form-at` takes an `EditorState` and gives `{:code :line}` or `nil`. The form runs in
  the buffer's namespace."
  [{s :state :as r} form-at]
  (let [{:buffer/keys [path state] :as b} (active-buffer s)]
    (if-let [{:keys [code line]} (some-> b :buffer/state form-at)]
      (send-with-entry r :eval {:path path :ns (model/ns-of (editor/text state)) :line line :code code}
                       {:entry/kind :eval :entry/path path :entry/line line :entry/form code
                        :entry/text-hash (hash (editor/text state))})
      r)))

(defn newest-running
  "The id of the newest evaluation in the state `s` that waits for its reply, or `nil`."
  [s]
  (some #(when (and (= :eval (:entry/kind %)) (= :running (:entry/status %))) (:entry/id %))
        (:results s)))

(defn interrupt
  "Returns the result `r` with an interrupt of the evaluation `id` to send.
  Without `id`, it returns `r` as it is."
  [r id]
  (cond-> r id (send :interrupt {:eval id})))

;; ── Actions shared by several events ────────────────────────────────────────

(defn- known-versions
  "The disk version the state `s` holds for each of `paths` whose buffers have all loaded."
  [s paths]
  (into {} (for [path paths
                 :let [bs (map #(get-in s [:buffers %]) (buffer-ids-for s path))]
                 :when (and (seq bs) (not-any? loading? bs) (some? (get-in (first bs) [:buffer/disk :file/version])))]
             [path (get-in (first bs) [:buffer/disk :file/version])])))

(defn read-paths
  "Returns the result `r` with reads of `paths` to send.
  Project files go in one `:read`, with the versions held, and `:settings` in a
  `:read-settings`."
  [{s :state :as r} paths]
  (let [{settings true files false} (group-by model/settings? paths)]
    (cond-> r
      (seq files)    (send :read {:paths (vec files) :known (known-versions s files)})
      (seq settings) (send :read-settings {}))))

(defn- being-read
  "The paths of the state `s` that a read waiting for its reply asks for, as a set.
  The settings file is `:settings`, read by a `:read-settings`."
  [s]
  (set (for [req (vals (:pending s))
             path (case (:op req) :read (:paths req) :read-settings [:settings] nil)]
         path)))

(defn refresh
  "Returns the result `r` with requests for the path list, the open files and the settings.
  A file with a read waiting is left out. Before the connection opens, there is nothing
  to refresh."
  [{s :state :as r}]
  (if-not (connected? s)
    r
    (let [reading (being-read s)
          paths (->> (vals (:buffers s)) (map :buffer/path) (remove reading) distinct vec)]
      (-> (send r :paths {})
          (cond-> (seq paths) (read-paths paths))
          (send :config {})))))

(defn save-buffer
  "Returns the result `r` with a save of the buffer `id` to send.
  `then`, `[:close-tab id]` or `[:load]`, runs once the save succeeds. A save of a [[busy?]]
  file is refused with a toast."
  ([r id] (save-buffer r id nil))
  ([{s :state :as r} id then]
   (let [{:buffer/keys [path disk] :as b} (get-in s [:buffers id])]
     (cond
       (or (nil? b) (loading? b)) r
       (busy? s path)             (busy-toast r path)
       (model/settings? path)     (send r :save-settings {:text (buffer-text b) :version (:file/version disk)}
                                        (cond-> {:path :settings} then (assoc :then then)))
       :else (send r :save {:path path :text (buffer-text b) :version (:file/version disk)}
                   (when then {:then then}))))))

(defn close-tab
  "Returns the result `r` with the tab of the buffer `id` closed.
  A buffer with unsaved changes asks first."
  [{s :state :as r} id]
  (if-let [b (get-in s [:buffers id])]
    (if (unsaved? b)
      (change r ask {:kind :close :buffer id})
      (change r close-buffer id))
    r))

(defn step-tab
  "Returns the state `s` with the tab `delta` places from the active one made active.
  The tabs wrap around at either end."
  [s delta]
  (let [{:keys [tabs active]} s]
    (if (seq tabs)
      (assoc s :active (nth tabs (mod (+ delta (.indexOf tabs active)) (count tabs))))
      s)))

;; ── Commands ───────────────────────────────────────────────────────────────

(def command-groups
  "The groups of the command palette, in the order it shows them, each with its header."
  [{:id :file      :label "File"}
   {:id :tabs      :label "Tabs"}
   {:id :repl      :label "REPL"}
   {:id :results   :label "Results"}
   {:id :edit      :label "Edit"}
   {:id :structure :label "Structure"}
   {:id :explore   :label "Assistant"}
   {:id :settings  :label "Settings"}])

(def group-labels
  "The header of each group in [[command-groups]], by its id."
  (into {} (map (juxt :id :label)) command-groups))

(def group-order
  "The place of each group in [[command-groups]], by its id, from 0."
  (into {} (map-indexed (fn [i g] [(:id g) i])) command-groups))

(def commands
  "The editor's commands, as plain data.
  Each has an `:id`, a `:label` and optional `:keys`. One with a `:group` shows in the
  command palette, one with `:scope :editor` acts only while the editor has the focus, and
  one with `:clojure true` works on Clojure forms only. Each assistant adds its Start, from
  [[bare-edit.spar.assistants/assistants]], and one Exit ends whichever is open."
  (vec (concat
   [{:id :file-palette      :group :file      :label "Go to file"              :keys "Mod-p"}
    {:id :new-file          :group :file      :label "New file"}
    {:id :rename-file       :group :file      :label "Rename file"             :keys "F2"}
    {:id :delete-file       :group :file      :label "Delete file or folder"}
    {:id :save              :group :file      :label "Save"                    :keys "Mod-s"}
    {:id :save-all          :group :file      :label "Save all"                :keys "Mod-Alt-s"}
    {:id :refresh-file-tree :group :file      :label "Refresh file tree"}
    {:id :close-tab         :group :tabs      :label "Close tab"               :keys "Alt-w"}
    {:id :next-tab          :group :tabs      :label "Next tab"                :keys "Alt-]"}
    {:id :prev-tab          :group :tabs      :label "Previous tab"            :keys "Alt-["}
    {:id :eval-form         :group :repl      :label "Evaluate form"           :keys "Mod-Enter"       :scope :editor}
    {:id :eval-top-form     :group :repl      :label "Evaluate top-level form" :keys "Mod-Shift-Enter" :scope :editor}
    {:id :eval-file         :group :repl      :label "Evaluate file"           :keys "Mod-Alt-Enter"}
    {:id :save-and-load     :group :repl      :label "Save and load file"      :keys "Mod-Shift-s"}
    {:id :interrupt         :group :repl      :label "Interrupt evaluation"    :keys "Mod-."}
    {:id :show-docs         :group :repl      :label "Show docs"               :keys "Mod-i"           :scope :editor}
    {:id :go-to-definition  :group :repl      :label "Go to definition"        :keys "F12"             :scope :editor}
    {:id :find-dependencies :group :repl      :label "Find dependencies"        :keys "Shift-F12"      :scope :editor}
    {:id :clear-results     :group :results   :label "Clear results"}
    {:id :toggle-results    :group :results   :label "Toggle results column"   :keys "Alt-r"}
    {:id :find              :group :edit      :label "Find and replace"        :keys "Mod-f"}
    {:id :find-in-project   :group :edit      :label "Find in project"         :keys "Mod-Shift-f"}
    {:id :find-next         :group :edit      :label "Find next"               :keys ["F3" "Mod-g"]}
    {:id :find-previous     :group :edit      :label "Find previous"           :keys ["Shift-F3" "Mod-Shift-g"]}
    {:id :select-next-occurrence :group :edit :label "Select next occurrence"  :keys "Mod-d"           :scope :editor}
    {:id :toggle-comment    :group :edit      :label "Toggle comment"          :keys "Mod-/"           :scope :editor}
    {:id :show-completions  :group :edit      :label "Show completions"        :keys "Ctrl-Space"      :scope :editor}
    {:id :reindent          :group :edit      :label "Reindent the current form"                       :scope :editor :clojure true}
    {:id :slurp-forward     :group :structure :label "Slurp forward"           :keys "Ctrl-Shift-0"    :scope :editor :clojure true}
    {:id :slurp-backward    :group :structure :label "Slurp backward"          :keys "Ctrl-Shift-9"    :scope :editor :clojure true}
    {:id :barf-forward      :group :structure :label "Barf forward"            :keys "Ctrl-Shift-]"    :scope :editor :clojure true}
    {:id :barf-backward     :group :structure :label "Barf backward"           :keys "Ctrl-Shift-["    :scope :editor :clojure true}
    {:id :unwrap            :group :structure :label "Unwrap"                  :keys "Alt-s"           :scope :editor :clojure true}
    {:id :kill              :group :structure :label "Kill to end of form"     :keys "Ctrl-k"          :scope :editor :clojure true}
    {:id :expand-selection  :group :structure :label "Expand selection"        :keys "Alt-ArrowUp"     :scope :editor :clojure true}
    {:id :shrink-selection  :group :structure :label "Shrink selection"        :keys "Alt-ArrowDown"   :scope :editor :clojure true}]
   (for [a (keys assistants/assistants)]
     {:id (keyword "spar" (str "start-" (name a))) :start a :group :explore :label (assistants/start-title a)})
   [{:id :spar/review-this          :group :explore :label "Review this"}
    {:id :spar/what-next            :group :explore :label "What next"}
    {:id :spar/suggest-next-step    :group :explore :label "Suggest next step"}
    {:id :spar/review-changes       :group :explore :label "Review changes"}
    {:id :spar/review-document      :group :explore :label "Review whole document"}
    {:id :spar/find-blind-spots     :group :explore :label "Find blind spots"}
    {:id :spar/show-principles      :group :explore :label "Show the design principles"}
    {:id :spar/exit                 :group :explore :label assistants/exit-title}
    {:id :open-settings             :group :settings :label "Open settings"}
    {:id :command-palette                            :label "Show all commands" :keys ["Mod-Shift-p" "F1"]}
    {:id :close                                      :label "Close the palette or the find bar, or keep one selection" :keys "Escape"}])))

(defn command-dispatch
  "The value [[run-command]] dispatches `command` on.
  It is `::editor` for a command the editor runs, `::spar` for BareSpar's, and else its `:id`."
  [_r command]
  (cond
    (editor/command? (:id command)) ::editor
    (spar-name? (:id command))      ::spar
    :else                           (:id command)))

(defmulti run-command
  "Returns the result `r` after running `command`, dispatched by [[command-dispatch]]."
  command-dispatch)

(def clojure-only
  "The ids of the commands that work on Clojure forms only.
  A file in another language refuses them with a toast."
  (into #{} (comp (filter :clojure) (map :id)) commands))

(defmethod run-command ::editor [{s :state :as r} {:keys [id]}]
  (let [{:buffer/keys [state path]} (get-in s [:buffers (:active s)])]
    (cond
      ;; on the editor only when it shows a loaded buffer
      (nil? state)                                             r
      (and (clojure-only id) (not= :clojure (model/language-of path)))
      (toast r :info "This command works in Clojure files only.")
      :else                                                    (update r :fx conj [:edit id]))))

(defmethod run-command :save      [r _] (if-let [id (:active (:state r))] (save-buffer r id) r))
(defmethod run-command :close-tab [r _] (if-let [id (:active (:state r))] (close-tab r id) r))
(defmethod run-command :next-tab  [r _] (change r step-tab 1))
(defmethod run-command :prev-tab  [r _] (change r step-tab -1))

(defmethod run-command :save-all [{s :state :as r} _]
  (reduce save-buffer r (for [id (:tabs s) :when (unsaved? (get-in s [:buffers id]))] id)))

(def command-by-name
  "The [[commands]] by the name of their `:id`, as a palette item gives it back."
  (into {} (map (juxt (comp name :id) identity)) commands))

(defn- close-palette
  "Returns the result `r` with the palette closed and the editor given the focus."
  [r]
  (-> r (change assoc :palette nil) (update :fx conj [:focus-editor])))

(defn- open-palette
  "Returns the result `r` with the palette of `kind` open, with an empty query.
  One open already stays as it is."
  [{s :state :as r} kind]
  (if (= kind (get-in s [:palette :kind]))
    r
    (change r assoc :palette {:kind kind :query ""})))

(defn- close-dependencies
  "Returns the result `r` with the dependencies closed and the editor given the focus."
  [r]
  (-> r (change assoc :dependencies nil) (update :fx conj [:focus-editor])))

(defmethod run-command :file-palette    [r _] (open-palette r :files))
(defmethod run-command :command-palette [r _] (open-palette r :commands))

(defmethod run-command :close [{s :state :as r} _]
  (cond (:palette s) (close-palette r)
        (:find s)    (-> r (change assoc :find nil) (update :fx conj [:focus-editor]))
        ;; CodeMirror's own Escape for this is in a keymap the editor does not load
        (some-> (active-buffer s) :buffer/state editor/several-selections?)
        (update r :fx conj [:edit :single-selection])
        :else        r))

(defmethod run-command :new-file [{s :state :as r} _]
  (change r ask {:kind :new-file
                 :path (model/folder-of (get-in s [:buffers (:active s) :buffer/path]))}))

(defmethod run-command :rename-file [r _]
  (project-only r (fn [{s :state :as r}]
                    (if-let [{:buffer/keys [path]} (active-buffer s)]
                      (change r ask {:kind :rename :buffer (:active s) :path path})
                      r))))

(defmethod run-command :delete-file [{s :state :as r} _]
  (let [path (:buffer/path (active-buffer s))]
    (change r ask {:kind :delete :path (if (string? path) path "")})))

(defmethod run-command :refresh-file-tree [r _] (send r :paths {}))

(defmethod run-command :eval-form      [r _] (project-only r #(evaluate % editor/form-at)))
(defmethod run-command :eval-top-form  [r _] (project-only r #(evaluate % editor/top-level-form-at)))
(defmethod run-command :interrupt      [r _] (interrupt r (newest-running (:state r))))
(defmethod run-command :clear-results  [r _] (change r assoc :results [] :unfolded #{}))
(defmethod run-command :toggle-results [r _] (change r update :results-open? not))

(defn- load-text
  "Returns the result `r` with `text`, the text of the file `path`, loaded into the REPL."
  [r path text]
  (send-with-entry r :load-file {:path path :text text}
                   {:entry/kind :eval :entry/path path :entry/line 1
                    :entry/form (str "(load-file \"" path "\")") :entry/text-hash (hash text)}))

(defmethod run-command :eval-file [r _]
  (project-only r (fn [{s :state :as r}]
                    (if-let [{:buffer/keys [path state]} (active-buffer s)]
                      (load-text r path (editor/text state))
                      r))))

(def load-refusals
  "The toast for save and load in a file it does not load, by the file's session kind."
  {:cljs [:toast :info "shadow-cljs reloads .cljs files when they are saved, so Save works."]
   nil   [:toast :info "Save and load works in .clj and .cljc files."]})

(defmethod run-command :save-and-load [r _]
  (project-only r (fn [{s :state :as r}]
                    (let [{:buffer/keys [path] :as b} (active-buffer s)
                          id                         (when b (:active s))
                          kind                       (p/kind-for path)]
                      (cond (nil? id)       r
                            (not= :clj kind) (update r :fx conj (load-refusals kind))
                            :else           (save-buffer r id [:load]))))))

(defn- lookup-args
  "The arguments of a `:lookup` of the symbol at the cursor in `buffer`, or `nil`."
  [{:buffer/keys [path state]}]
  (when-let [sym (some-> state editor/symbol-at)]
    {:path path :sym sym :ns (model/ns-of (editor/text state))}))

(def definition-refusal
  "The toast for go to definition in a file that is not Clojure."
  [:toast :info "Go to definition works in .clj and .cljc files."])

(def dependencies-refusal
  "The toast for find dependencies in a file that is not Clojure or ClojureScript."
  [:toast :info "Find dependencies works in .clj, .cljc and .cljs files."])

(defmethod run-command :go-to-definition [{s :state :as r} _]
  (let [{:keys [path] :as args} (lookup-args (active-buffer s))]
    (cond (nil? args)                   r
          (not= :clj (p/kind-for path)) (update r :fx conj definition-refusal)
          :else                         (send r :lookup args {:to-definition true}))))

(defmethod run-command :show-docs [r _]
  (project-only r (fn [{s :state :as r}]
                    (if-let [{:keys [path sym] :as args} (lookup-args (active-buffer s))]
                      (send-with-entry r :lookup args {:entry/kind :doc :entry/path path :entry/sym sym})
                      r))))

(defmethod run-command :find-dependencies [{s :state :as r} _]
  (let [{:keys [path] :as args} (lookup-args (active-buffer s))]
    (cond
      (nil? args) r
      (nil? (p/kind-for path)) (update r :fx conj dependencies-refusal)
      :else (send r :dependencies args))))

;; ── Replies ─────────────────────────────────────────────────────────────────

(defmulti on-reply
  "Returns the result `r` after `reply`, which answers the request `req`.
  It is dispatched on the request's `:reply-as`, or else its `:op`. A reply that is
  BareSpar's goes to it, see [[spar-name?]]."
  (fn [_r req _reply] (let [k (or (:reply-as req) (:op req))] (if (spar-name? k) ::spar k))))

(defmethod on-reply :default [r _req {:keys [status message]}]
  (cond-> r (not= :ok status) (toast :error message)))

(defmethod on-reply :config [{s :state :as r} _req {:keys [status config spar problems message]}]
  ;; the settings are asked for on every refresh, so their problems show only when they change
  (if (= :ok status)
    (reduce #(toast %1 :warning %2)
            (-> r (change assoc :config config :settings-problems problems) (step [:spar/settings spar]))
            (when (not= problems (:settings-problems s)) problems))
    (toast r :error message)))

(defmethod on-reply :project [r _req {:keys [status name read-only]}]
  (cond-> r (= :ok status) (change assoc :project name :read-only? (true? read-only))))

(defn unreadable-text
  "The message for `folders`, the project-relative folders the path list could not read.
  It names at most three, and `\".\"` is the project folder itself."
  [folders]
  (let [n     (count folders)
        shown (take 3 folders)
        more  (- n (count shown))]
    (if (= ["."] folders)
      "Could not read the project folder."
      (str "Could not read " (if (= 1 n) "the folder " (str n " folders: "))
           (str/join ", " shown) (when (pos? more) (str " and " more " more")) ". "
           (if (= 1 n) "It is" "They are") " left out of the file tree."))))

(declare reopen)

(defmethod on-reply :paths [r _req {:keys [status paths unreadable message]}]
  (if (= :ok status)
    (-> (change r assoc :paths paths :unreadable unreadable)
        (cond-> (and (seq unreadable) (not= unreadable (get-in r [:state :unreadable])))
          (toast :warning (unreadable-text unreadable)))
        reopen)
    (toast r :error message)))

(defn- loaded-gotos
  "Returns the result `r` with the cursor moved in each buffer that loaded with a `:buffer/goto`."
  [{s :state :as r}]
  (reduce (fn [r [id {:buffer/keys [goto]}]]
            (cond-> (change r update-in [:buffers id] dissoc :buffer/goto)
              (= id (:active s)) (update :fx conj [:goto goto])))
          r
          (for [[id b] (:buffers s) :when (and (:buffer/goto b) (not (loading? b)))] [id b])))

(defn- disk-read
  "Returns the result `r` after a read of `paths` from disk, with `status` and `message`.
  On `:ok`, `files` maps each path to the file `{:file/text :file/version}`. Otherwise
  the tabs still loading one of `paths` close, with a toast."
  [r paths status files message]
  (if (= :ok status)
    (-> r
        (change (fn [s] (reduce (fn [s [path disk]]
                                  (reduce #(apply-disk %1 %2 disk) s (buffer-ids-for s path)))
                                s files)))
        loaded-gotos)
    (-> r
        (change (fn [s] (reduce close-buffer s (for [path paths
                                                     id   (buffer-ids-for s path)
                                                     :when (loading? (get-in s [:buffers id]))]
                                                 id))))
        (toast :error message))))

(defmethod on-reply :read [r {:keys [paths]} {:keys [status files message]}]
  (disk-read r paths status files message))

(defmethod on-reply :read-settings [r _req {:keys [status file message]}]
  ;; a file still to create shows every setting with the default preset's value
  (let [file (cond-> file (= :absent (:file/version file)) (assoc :file/text (settings/default-text)))]
    (disk-read r [:settings] status {:settings file} message)))

(def ^:private reply-keys
  "The keys of an evaluation's or a lookup's reply, each with the results entry key it becomes."
  {:status :entry/status :out :entry/out :err :entry/err :value :entry/value
   :message :entry/message :info :entry/info})

(defn- fill-entry
  "Returns the result `r` with `reply` added to the results entry of the same id.
  The reply's keys become the entry's, see [[reply-keys]]."
  [r reply]
  (change r update-entry (:id reply) merge
          (set/rename-keys (select-keys reply (keys reply-keys)) reply-keys)))

(defn- evaluated
  "Returns the result `r` after `reply` to the evaluation of the file at `path`.
  BareSpar then gets `[:spar/evaluated entry]`."
  [r path reply]
  (let [r (-> r (fill-entry reply) (change record-repl path reply))]
    (step r [:spar/evaluated (entry-of (:state r) (:id reply))])))

(defmethod on-reply :eval      [r {:keys [path]} reply] (evaluated r path reply))
(defmethod on-reply :load-file [r {:keys [path]} reply] (evaluated r path reply))
(declare open-at)

(defn- definition-reply
  "Returns the result `r` after `reply`, nREPL's lookup of the symbol `sym`, for go to definition.
  A definition in a project file opens it at its line, and anything else is a toast."
  [{s :state :as r} sym {:keys [status message info]}]
  (let [plain (model/source-path (:file info))
        line  (parse-long (str (:line info)))
        found (model/definition plain (model/path-index (:paths s)))]
    (cond
      (not= :ok status)  (toast r :error message)
      (empty? info)      (toast r :info (str sym " is not loaded. Evaluate its namespace first."))
      (:path found)      (open-at r (:path found) (or line 1))
      (:ambiguous found) (toast r :info (str plain " could be " (str/join " or " (:ambiguous found)) "."))
      :else              (toast r :info (str sym " is defined in " (or plain "an unknown file")
                                             (when line (str ", line " line)) ", outside the project.")))))

(defmethod on-reply :lookup [r {:keys [to-definition sym]} reply]
  (if to-definition (definition-reply r sym reply) (fill-entry r reply)))

(defn- dependencies-reply
  "Returns the result `r` after `reply`, with the dependencies of `sym` shown."
  [r sym {:keys [status message dependencies]}]
  (if (not= :ok status)
    (toast r :error message)
    (change r assoc :dependencies {:dependencies/sym   sym
                                   :dependencies/found dependencies})))

(defmethod on-reply :dependencies [r {:keys [sym]} reply]
  (dependencies-reply r sym reply))

(defmethod on-reply :completions [r {:keys [token]} {:keys [status candidates]}]
  ;; any status but :ok answers nil, so the editor offers the words of the file instead
  (update r :fx conj [:completed token (when (= :ok status) candidates)]))

(defmethod on-reply :interrupt [r _req {:keys [status message]}]
  (cond-> r message (toast (if (= :ok status) :info :error) message)))

(defmethod on-reply :rename [r {:keys [from to]} {:keys [status message]}]
  (case status
    :ok       (-> r
                  (change rename-buffers from to)
                  (step [:spar/renamed from to])
                  (send :paths {})
                  (toast :info (str "Renamed " (model/file-name from) " to " (model/file-name to) ".")))
    ;; the read then says what is on disk: changed, or gone
    :conflict (-> r (toast :error message) (read-paths [from]))
    (toast r :error message)))

(defmethod on-reply :delete [{s :state :as r} {:keys [path files]} {:keys [status message]}]
  (case status
    :ok       (-> r
                  (change (fn [s] (reduce close-buffer s (mapcat #(buffer-ids-for s %) files))))
                  (send :paths {})
                  (toast :info (deleted-text path files)))
    ;; part of it may be gone, so the tree and the open files are read again to show what is left
    (-> r
        (toast :error message)
        (send :paths {})
        (read-paths (filter #(seq (buffer-ids-for s %)) files)))))

(defn- refresh-project
  "Returns the result `r` with the project searched again for the find bar's query.
  Only the reply to the newest search counts."
  [{s :state :as r}]
  (let [{:keys [scope query]} (:find s)]
    (if (and (= :project scope) (not (search/blank? query)))
      (-> r
          (change assoc-in [:find :results :searching] (:next-id s))
          (send :search {:query query}))
      r)))

(defn- with-saved
  "Returns the buffer `b` after a save wrote `disk`, the file, to its path."
  [b disk]
  (-> b (assoc :buffer/disk disk) (dissoc :buffer/deleted?)))

(defn- saved
  "Returns the result `r` after a save of `text` to `path`, sent with the version `sent-version`.
  `then` is the save's follow-up, and `status`, `version` and `message` come from the
  reply. A conflict reads the file again."
  [r {:keys [path text then] sent-version :version} {:keys [status version message]}]
  (case status
    ;; the disk now holds the text that was sent, which may differ from the buffer's text
    :ok       (let [[follow-up id] then
                    r (change r (fn [s] (reduce #(update-in %1 [:buffers %2] with-saved {:file/text text :file/version version})
                                                s (buffer-ids-for s path))))]
                (cond-> r
                  ;; a save that created the file adds it to the path list
                  (and (= :absent sent-version) (not (model/settings? path))) (send :paths {})
                  ;; through close-tab, which asks again if text was typed after the save went out
                  (= :close-tab follow-up) (close-tab id)
                  (= :load follow-up)      (load-text path text)))
    :conflict (read-paths r [path])
    (toast r :error message)))

(defmethod on-reply :save [r req reply] (saved r req reply))

(defmethod on-reply :save-settings [r req {:keys [status] :as reply}]
  ;; a saved settings file changes the look and the folders shown at once
  (cond-> (saved r req reply)
    (= :ok status) (-> (send :config {}) (send :paths {}))))

(defmethod on-reply :search [{s :state :as r} _req {:keys [id status matches more message]}]
  ;; only the reply to the newest search counts, see refresh-project
  (if (= id (get-in s [:find :results :searching]))
    (change r assoc-in [:find :results :found] (if (= :ok status) {:matches matches :more more} {:problem message}))
    r))

;; ── Events ──────────────────────────────────────────────────────────────────

(defmulti on-event
  "Returns the result `r` after `event`, a message the server sent unasked.
  It is dispatched on the event's `:event`. BareSpar's go to it, see [[spar-name?]]."
  (fn [_r event] (let [k (:event event)] (if (spar-name? k) ::spar k))))

(defmethod on-event :default [r _event] r)

(defmethod on-event :out [r {:keys [text]}]
  (change r (fn [s] (-> s
                        (update :next-id inc)
                        (add-entry {:entry/id (:next-id s) :entry/kind :out :entry/out text})
                        show-results))))

(defmulti step
  "Returns the result `r` after `event`, dispatched on the event's first element.
  An event named in the `spar` namespace is BareSpar's and is dispatched as `::spar`, whose
  method `bare-edit.spar-host` defines."
  (fn [_r event] (if (spar-name? (first event)) ::spar (first event))))

(defmethod run-command ::spar [r command] (step r [:spar/command command]))

(defmethod on-reply ::spar [r req reply] (step r [:spar/reply req reply]))

(defmethod on-event ::spar [r event] (step r [:spar/event event]))

(defn- reconnect
  "Returns the result `r` with the next try to connect again, or with the page given up.
  The tries follow [[reconnect-delays-ms]]."
  [{s :state :as r}]
  (if-let [ms (get reconnect-delays-ms (:reconnects s))]
    (-> r
        (change #(-> % (assoc :conn :reconnecting) (update :reconnects inc)))
        (update :fx conj [:reconnect ms]))
    (-> r
        (change assoc :conn :closed :reconnects 0)
        (toast :error "Disconnected from bareedit. Restart it to keep editing."))))

(defmethod step :connected [{s :state :as r} _]
  ;; the refresh asks for the settings, and the project's name is asked for until it arrives
  (cond-> (-> r (change assoc :conn :open :reconnects 0) refresh)
    (nil? (:project s))          (send :project {})
    (= :reconnecting (:conn s))  (toast :info "Reconnected to bareedit.")))

(defmethod step :disconnected [{s :state :as r} _]
  (-> r
      ;; the editor's completion requests still waiting are answered, with the file's words
      (update :fx into (for [req (vals (:pending s)) :when (= :completions (:op req))]
                         [:completed (:token req) nil]))
      ;; no reply comes any more, so no entry may stay running
      (change (fn [s] (-> s
                          ;; nothing is known about the REPLs until the next evaluation
                          (assoc :pending {} :repl {})
                          (update :results (fn [rs] (mapv #(cond-> % (= :running (:entry/status %))
                                                             (assoc :entry/status :unavailable
                                                                    :entry/message "Disconnected before the reply came."))
                                                          rs))))))
      (step [:spar/disconnected])
      (reconnect)))

(defmethod step :page-config [r [_ config]]
  (change r assoc :config config))

(defmethod step :focus [r _]
  (refresh r))

(defmethod step :message [r [_ text]]
  (let [msg (p/decode text)]
    (case (p/kind msg)
      :reply (if-let [req (get-in r [:state :pending (:id msg)])]
               (-> r (change update :pending dissoc (:id msg)) (on-reply req msg))
               r)
      :event (on-event r msg)
      r)))

(defn add-buffer
  "Returns the state `s` with `buffer` given the next id and opened in a new, active tab.
  A buffer is `{:buffer/path :buffer/state :buffer/disk}`, where `:buffer/disk` is the file
  `{:file/text :file/version}` as last read or saved. A buffer has `:buffer/state` and
  `:buffer/disk` both or neither, and one with neither is [[loading?]].
  `:buffer/deleted?` and `:buffer/goto` are there only while they apply."
  [s buffer]
  (let [id (:next-buffer s)]
    (-> s
        (update :next-buffer inc)
        (assoc-in [:buffers id] buffer)
        (update :tabs conj id)
        (assoc :active id))))

(defn- open-path
  "Returns the result `r` with `path` in the active tab, its own or a new one that loads it."
  [{s :state :as r} path]
  (if-let [id (first (buffer-ids-for s path))]
    (change r assoc :active id)
    (-> r
        (change add-buffer {:buffer/path path})
        (read-paths [path]))))

(defmethod run-command :open-settings [r _] (open-path r :settings))

(defn open-tabs
  "The tabs open in the state `s`, as `{:open-tabs/paths :open-tabs/active}`.
  The paths are in the order of the tabs, and the active one is `nil` when no tab is."
  [s]
  {:open-tabs/paths  (mapv #(get-in s [:buffers % :buffer/path]) (:tabs s))
   :open-tabs/active (get-in s [:buffers (:active s) :buffer/path])})

(defn- reopen
  "Returns the result `r` with the tabs its state keeps under `:reopen` opened again.
  A path the project no longer holds, or one already open, is left out. The tab that was
  active is active again when it opened, and otherwise the last one reopened is."
  [{s :state :as r}]
  (if-let [{:open-tabs/keys [paths active]} (:reopen s)]
    (let [held   (set (:paths s))
          wanted (->> paths
                      (filter #(or (model/settings? %) (held %)))
                      (remove #(seq (buffer-ids-for s %)))
                      distinct)]
      (-> r
          (change #(-> (reduce (fn [s path] (add-buffer s {:buffer/path path})) % wanted)
                       (assoc :reopen nil)))
          (read-paths wanted)
          (change #(if-let [id (first (buffer-ids-for % active))] (assoc % :active id) %))))
    r))

(defmethod step :reopen-tabs [r [_ remembered]]
  ;; kept until the path list arrives, so only files that still exist open
  (let [paths (:open-tabs/paths remembered)]
    (if (sequential? paths)
      (change r assoc :reopen {:open-tabs/paths  (vec paths)
                               :open-tabs/active (:open-tabs/active remembered)})
      r)))

(defmethod step :open-file [{s :state :as r} [_ path]]
  (if (some #{path} (:paths s))
    (open-path r path)
    r))                                            ; a folder in the tree

(defmethod step :select-tab [r [_ id]]
  (change r assoc :active id))

(defmethod step :close-tab [r [_ id]]
  (close-tab r id))

(defmethod step :expand [r [_ expanded]]
  (change r assoc :expanded expanded))

(defmethod step :command [r [_ command]]
  (if (blocked? (:state r))
    r
    (run-command r (merge (command-by-name (some-> (:id command) name)) command))))

(defmethod step :editor-state [r [_ old new]]
  ;; stored in the buffer holding the state the transaction started from; when none does (it
  ;; closed, or disk replaced its text), the edit is dropped and the view gets the buffer's
  ;; state back
  (change r (fn [s]
              (if-let [id (some (fn [[id b]] (when (identical? old (:buffer/state b)) id)) (:buffers s))]
                (assoc-in s [:buffers id :buffer/state] new)
                s))))

(defn- rename-file
  "Returns the result `r` with the file of the buffer `id` renamed to `to`.
  A [[busy?]] file is refused with a toast. A file never saved takes the new path at once."
  [{s :state :as r} id to]
  (let [{:buffer/keys [path disk] :as b} (get-in s [:buffers id])]
    (cond
      (= to path)        r
      (busy? s path)     (busy-toast r path)
      (never-saved? b)   (-> r (change rename-buffers path to) (step [:spar/renamed path to]))
      :else              (send r :rename {:from path :to to :version (:file/version disk)}))))

(defn- delete-place
  "Returns the result `r` with `place`, a file or folder, deleted, see [[deletion-in]].
  A file never saved just closes. A [[busy?]] file is refused with a toast."
  [{s :state :as r} place]
  (let [{:deletion/keys [kind files buffers]} (deletion-in s place)
        waiting (first (filter #(busy? s %) files))]
    (cond
      (= :never-saved kind) (-> r
                                (change #(reduce close-buffer % buffers))
                                (toast :info (str "Closed " (model/file-name place) ", which was never saved.")))
      waiting               (busy-toast r waiting)
      :else                 (send r :delete {:path place :files files :known (known-versions s files)}))))

(defn- new-file
  "Returns the result `r` with a tab for `path`, a file that need not exist yet.
  A path not in the project opens an empty buffer, which the first save creates."
  [{s :state :as r} path]
  (if (or (seq (buffer-ids-for s path)) (some #{path} (:paths s)))
    (open-path r path)
    (change r add-buffer {:buffer/path path :buffer/disk p/absent-file
                          :buffer/state (editor/new-state "" (model/language-of path))})))

(defmulti answer
  "Returns the result `r` after `choice` answered `question`, which is no longer open.
  It is dispatched on the question's `:kind`, see [[ask]]."
  (fn [_r question _choice] (let [k (:kind question)] (if (spar-name? k) ::spar k))))

(defmethod answer ::spar [r question choice] (step r [:spar/answered question choice]))

(defmethod answer :new-file [r {:keys [path]} choice]
  (case choice
    :create (new-file r path)
    :cancel r))

(defmethod answer :rename [r {:keys [buffer path]} choice]
  (case choice
    :rename (rename-file r buffer path)
    :cancel r))

(defmethod answer :delete [r {:keys [path]} choice]
  (case choice
    :next   (change r ask {:kind :confirm-delete :path path})
    :cancel r))

(defmethod answer :confirm-delete [r {:keys [path]} choice]
  (case choice
    :delete (delete-place r path)
    :cancel r))

(defmethod answer :close [r {:keys [buffer]} choice]
  (case choice
    :save    (save-buffer r buffer [:close-tab buffer])
    :discard (change r close-buffer buffer)
    :cancel  r))

(defmethod answer :disk-change [r {:keys [buffer disk]} choice]
  (change r update-in [:buffers buffer]
          (fn [b] (case choice
                    :keep (assoc b :buffer/disk disk)
                    :take (with-disk b disk)))))

(defmethod step :answer [{s :state :as r} [_ choice]]
  (let [question (first (:questions s))]
    (cond
      (nil? question) r
      ;; a path with a problem keeps its question open
      (and (#{:create :rename :start :next} choice) (question-problem s question)) r
      ;; a typed path is answered in the form the path list uses, once for every dialog
      :else (answer (change r update :questions #(vec (rest %)))
                    (cond-> question (path-questions (:kind question)) (update :path model/normalize-path))
                    choice))))

(defmethod step :question-path [{s :state :as r} [_ text]]
  (if (path-questions (:kind (first (:questions s))))
    (change r assoc-in [:questions 0 :path] text)
    r))

(defmethod step :palette-query [{s :state :as r} [_ text]]
  (if (:palette s) (change r assoc-in [:palette :query] text) r))

(defmethod step :palette-pick [{s :state :as r} [_ id]]
  (let [kind (get-in s [:palette :kind])]
    (if (or (nil? kind) (blocked? s))
      r
      ;; the pick runs with the palette closed; the editor gets the focus first, unless the
      ;; pick opened a palette, as "Go to file" does
      (let [r (case kind
                :files    (open-path (change r assoc :palette nil) id)
                :commands (if-let [c (command-by-name id)]
                            (run-command (change r assoc :palette nil) c)
                            r))]
        (cond-> r
          (nil? (get-in r [:state :palette])) (update :fx #(into [[:focus-editor]] %)))))))

(defmethod step :palette-close [{s :state :as r} _]
  (if (:palette s) (close-palette r) r))

(defmethod step :interrupt [r [_ id]]
  (interrupt r id))

(defmethod step :unfold [r [_ id]]
  (change r update :unfolded #(if (% id) (disj % id) (conj % id))))

(defmethod step :open-location [r [_ path line]]
  (open-at r path line))

(defmethod step :jump-to [{s :state :as r} [_ id]]
  (let [{:entry/keys [path line]} (entry-of s id)
        open-id                   (first (buffer-ids-for s path))]
    (cond
      (nil? path) r
      open-id     (cond-> (change r assoc :active open-id)
                    line (update :fx conj [:goto line]))
      :else       (step r [:open-file path]))))

(defmethod step :complete [{s :state :as r} [_ {:keys [prefix token]}]]
  (let [{:buffer/keys [path state]} (active-buffer s)]
    (if (and state (= :clj (p/kind-for path)) (connected? s))
      (send r :completions {:prefix prefix :ns (model/ns-of (editor/text state))} {:token token})
      (update r :fx conj [:completed token nil]))))

(defmethod step :close-dependencies [{s :state :as r} _]
  (if (:dependencies s) (close-dependencies r) r))

;; ── Find ────────────────────────────────────────────────────────────────────

(def find-defaults
  "The find bar when it first opens.
  `:scope` is `:file` or `:project`, `:query` the query, see [[bare-edit.search/query?]],
  and `:results` the project's search, or `nil`, with `:searching`, `:found`, `:selected`
  and `:folded`."
  {:scope :file :query search/blank-query :replacement "" :results nil})

(defn find-query
  "The query of the find bar in the state `s`, whose matches the editor marks, or `nil`.
  It is `nil` when the bar is closed."
  [s]
  (get-in s [:find :query]))

(defn- search-project
  "Returns the result `r` with the project's results dropped and searched for again."
  [r]
  (refresh-project (change r update :find dissoc :results)))

(defn- open-find
  "Returns the result `r` with the find bar open on `scope`, and its query field focused.
  Text selected on one line becomes the query."
  [{s :state :as r} scope]
  (let [old      (:find s)
        selected (some-> (active-buffer s) :buffer/state editor/selected-text)
        f        (cond-> (assoc (or old find-defaults) :scope scope)
                   selected (assoc-in [:query :query/text] selected))
        r        (-> r (change assoc :find f) (update :fx conj [:focus-find]))]
    (if (or (not= (:query f) (:query old))
            (not= scope (:scope old))
            (nil? (:results f)))
      (search-project r)
      (refresh-project r))))

(defn open-at
  "Returns the result `r` with `path` in the active tab and the cursor at `line`.
  A file that still loads gets the line once it has loaded."
  [{s :state :as r} path line]
  (if-let [id (first (sort (buffer-ids-for s path)))]
    (if (loading? (get-in s [:buffers id]))
      (change r #(-> % (assoc :active id) (assoc-in [:buffers id :buffer/goto] line)))
      (-> r (change assoc :active id) (update :fx conj [:goto line])))
    (-> r
        (change add-buffer {:buffer/path path :buffer/goto line})
        (read-paths [path]))))

(defn- match-id
  "The name of `match`, a match of a project search, as `{:match/path :match/line}`."
  [match]
  (select-keys match [:match/path :match/line]))

(defn selected-index
  "The index of the selected match among the matches found in `results`, or `nil`."
  [{:keys [found selected]}]
  (when selected
    (first (keep-indexed (fn [i m] (when (= selected (match-id m)) i)) (:matches found)))))

(defn- select-match
  "Returns the result `r` with the match `i` of the project search selected and shown."
  [{s :state :as r} i]
  (if-let [{:match/keys [path] :as m} (get-in s [:find :results :found :matches i])]
    (-> r
        (change update-in [:find :results] #(-> % (assoc :selected (match-id m)) (update :folded disj path)))
        (update :fx conj [:reveal-hit]))
    r))

(defn- open-match
  "Returns the result `r` with the match `i` of the project search selected and opened at its line."
  [{s :state :as r} i]
  (if-let [{:match/keys [path line]} (get-in s [:find :results :found :matches i])]
    (-> r (select-match i) (open-at path line))
    r))

(defn- index-after
  "The index of the match `delta` places from the selected one in `results`, or `nil`.
  It wraps around at either end."
  [results delta]
  (let [n (count (get-in results [:found :matches]))]
    (when (pos? n)
      (mod (+ (or (selected-index results) (if (pos? delta) -1 0)) delta) n))))

(defn- select-step
  "Returns the result `r` with the match `delta` places from the selected one selected."
  [{s :state :as r} delta]
  (if-let [i (index-after (get-in s [:find :results]) delta)] (select-match r i) r))

(defn- find-in-editor
  "Returns the result `r` with the find command `id` to run on the active buffer, if any."
  [{s :state :as r} id]
  (let [{:keys [query replacement]} (:find s)]
    (cond-> r
      (active-buffer s) (update :fx conj [:find-in-editor id query replacement]))))

(defn- find-step
  "Returns the result `r` with the find bar moved `delta`, 1 or -1, matches on.
  A closed bar opens on the file."
  [{s :state :as r} delta]
  (let [f (:find s)
        i (index-after (:results f) delta)]
    (cond
      (nil? f)               (open-find r :file)
      (= :file (:scope f))   (find-in-editor r (if (pos? delta) :next-match :previous-match))
      i                      (open-match r i)
      :else                  r)))

(def find-keys
  "The keys of the find bar's query field that the find bar acts on, not the field."
  #{"Enter" "ArrowUp" "ArrowDown"})

(defn- find-key
  "Returns the result `r` after the key `k` of [[find-keys]] in the query field, `shift?` held.
  Enter goes to the next match and Shift-Enter to the previous. In the project, Enter opens
  the selected match, or the first, and the arrow keys select one without opening it. In
  the file the arrow keys select the next or the previous match, as Enter does."
  [{s :state :as r} k shift?]
  (let [{:keys [scope results]} (:find s)
        project?                (= :project scope)]
    (case k
      "Enter"     (cond shift?   (find-step r -1)
                        project? (if (index-after results 1) (open-match r (or (selected-index results) 0)) r)
                        :else    (find-step r 1))
      "ArrowDown" (if project? (select-step r 1) (find-step r 1))
      "ArrowUp"   (if project? (select-step r -1) (find-step r -1))
      r)))

(defmethod run-command :find            [r _] (open-find r :file))
(defmethod run-command :find-in-project [r _] (open-find r :project))
(defmethod run-command :find-next       [r _] (find-step r 1))
(defmethod run-command :find-previous   [r _] (find-step r -1))

(defmethod step :find-set [{s :state :as r} [_ k v]]
  (cond-> r
    (and (:find s) (contains? search/blank-query k)) (-> (change assoc-in [:find :query k] v)
                                                        search-project)))

(defmethod step :find-replacement [{s :state :as r} [_ text]]
  (cond-> r
    (:find s) (change assoc-in [:find :replacement] text)))

(defmethod step :find-open [r [_ i]]
  (open-match r i))

(defmethod step :find-select [r [_ delta]]
  (select-step r delta))

(defmethod step :find-key [r [_ k shift?]]
  (find-key r k shift?))

(defmethod step :find-fold [{s :state :as r} [_ path]]
  (cond-> r
    (get-in s [:find :results]) (change update-in [:find :results :folded]
                                        #(if (contains? % path) (disj % path) (conj (or % #{}) path)))))

(defmethod step :find-edit [{s :state :as r} [_ id]]
  (cond-> r
    (= :file (get-in s [:find :scope])) (find-in-editor id)))

;; ── After each event ────────────────────────────────────────────────────────

(defn- disk-moved?
  "Whether the project on disk changed between the states `old` and `new`, as far as known."
  [old new]
  (let [versions (fn [s] (into {} (for [b (vals (:buffers s)) :when (:buffer/disk b)]
                                    [(:buffer/path b) (get-in b [:buffer/disk :file/version])])))
        before   (versions old)]
    (or (not= (:paths old) (:paths new))
        (some (fn [[path v]] (and (contains? before path) (not= v (before path))))
              (versions new)))))

(defn advance
  "Returns the result `r` after `event`: the [[step]], and what follows from the change.
  BareSpar then observes its files, as `[:spar/observe by]`, `by` `:developer` after an
  edit in the editor and `:disk` otherwise. The project's matches are searched again when
  the disk moved."
  [{old :state :as r} event]
  (let [{s :state :as r} (-> (step r event)
                             (step [:spar/observe (if (= :editor-state (first event)) :developer :disk)]))]
    (cond-> r
      (and (get-in s [:find :results :found]) (disk-moved? old s)) refresh-project)))
