(ns bare-edit.page
  "The page, as hiccup, as a pure function of the state and a `dispatch` function.
  Every handler calls `dispatch` with an event vector, so a test can render the page from a
  state value and check which event each control sends."
  (:require [bare-edit.editor :as editor]
            [bare-edit.keys :as keymap]
            [bare-edit.model :as model]
            [bare-edit.protocol :as p]
            [bare-edit.search :as search]
            [bare-edit.spar-host :as spar-host]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.pane :as pane]
            [bare-edit.steps :as steps]
            [clojure.string :as str]))

(defn- button
  "An `x-button` of `variant` showing `label` that calls `on-click`."
  [variant label on-click]
  [:x-button {:variant variant :on-click on-click} label])

(defn- path-dialog
  "The dialog that asks for the path of `question`, showing its `problem`, if any.
  `options` is a map of the dialog's `:title`, and the `:label` of its main button with the
  `:choice` it answers. It may hold a `:note` above the path, and an `:other` button as
  `{:label :choice}`, before the main one. Typing calls `dispatch` with `[:question-path text]`."
  [{:keys [path]} problem dispatch {:keys [title label choice note other]}]
  (let [answer (fn [choice] (fn [_] (dispatch [:answer choice])))]
    [:x-modal {:open true :label title :size "sm" :on-x-modal-dismiss (answer :cancel)}
     [:div {:slot "header"} title]
     (when note [:p note])
     [:x-form-field {:label "Path in the project" :value path :error (or problem "")
                     :on-x-form-field-input (fn [^js e] (dispatch [:question-path (.. e -detail -value)]))
                     :on-keydown (fn [^js e]
                                   (when (= "Enter" (.-key e))
                                     (.preventDefault e)
                                     (dispatch [:answer choice])))}]
     [:div {:slot "footer" :class "actions"}
      (button "secondary" "Cancel" (answer :cancel))
      (when other
        (button "secondary" (:label other) (answer (:choice other))))
      [:x-button {:variant "primary" :disabled (boolean problem) :on-click (answer choice)} label]]]))

(def max-listed
  "How many files the dialog that confirms a delete lists by name."
  10)

(defn delete-label
  "The label of the button that deletes, for a deletion of `kind` with `n` files."
  [kind n]
  (case kind
    :file     "Delete file"
    :folder   (str "Delete " (model/files-text n))
    (:unlisted :never-saved) "Delete"))

(defn- delete-dialog
  "The dialog that confirms deleting `path`, in the state `s`, with what it removes.
  Its buttons call `dispatch` with `[:answer :cancel]` or `[:answer :delete]`."
  [s {:keys [path]} dispatch]
  (let [{:deletion/keys [kind files]} (steps/deletion-in s path)
        unsaved (steps/unsaved-in s files)
        n       (count files)
        listed  (take max-listed files)
        answer  (fn [choice] (fn [_] (dispatch [:answer choice])))]
    [:x-modal {:open true :label "Delete" :size "sm" :on-x-modal-dismiss (answer :cancel)}
     [:div {:slot "header"} (str "Delete " path "?")]
     [:p (case kind
           :file        "The file is deleted."
           :folder      (str "The folder is deleted with the " (model/files-text n) " in it:")
           :unlisted    "No file in the tree is there. If it is an empty folder, it is deleted."
           :never-saved (str path " was never saved. Its tab closes, and its text is lost."))]
     (when (= :folder kind)
       [:ul {:class "deleted-files"}
        (for [f listed] [:li f (when (unsaved f) " (unsaved)")])
        (when (> n max-listed) [:li (str "and " (- n max-listed) " more")])])
     (when (seq unsaved)
       [:p (if (= :file kind)
             "It has unsaved changes, which are lost too."
             (str "Unsaved changes in " (model/files-text (count unsaved)) " are lost too."))])
     [:p "This cannot be undone."]
     [:div {:slot "footer" :class "actions"}
      (button "secondary" "Cancel" (answer :cancel))
      (button "danger" (delete-label kind n) (answer :delete))]]))

(defn question-view
  "The dialog for the first open question in the state `s`, or `nil` when there is none.
  Each button calls `dispatch` with `[:answer choice]`."
  [s dispatch]
  (let [{:keys [kind buffer] :as question} (first (:questions s))
        file   (model/file-name (get-in s [:buffers buffer :buffer/path] ""))
        answer (fn [choice] (fn [_] (dispatch [:answer choice])))]
    (case kind
      :disk-change
      [:x-modal {:open true :label "Changed on disk" :size "sm"
                 :on-x-modal-dismiss (fn [^js e] (.preventDefault e))}
       [:div {:slot "header"} (str file " changed on disk")]
       [:p "It has unsaved changes here too. Keep your version or take the one on disk?"]
       [:div {:slot "footer" :class "actions"}
        (button "secondary" "Take disk" (answer :take))
        (button "primary" "Keep mine" (answer :keep))]]

      :close
      [:x-modal {:open true :label "Unsaved changes" :size "sm"
                 :on-x-modal-dismiss (answer :cancel)}
       [:div {:slot "header"} (str "Save " file "?")]
       [:p "It has unsaved changes."]
       [:div {:slot "footer" :class "actions"}
        (button "secondary" "Cancel" (answer :cancel))
        (button "danger" "Discard" (answer :discard))
        (button "primary" "Save" (answer :save))]]

      :new-file
      (path-dialog question (steps/question-problem s question) dispatch
                   {:title "New file" :label "Create" :choice :create})

      :rename
      (path-dialog question (steps/question-problem s question) dispatch
                   {:title (str "Rename " file) :label "Rename" :choice :rename})

      :delete
      (path-dialog question (steps/question-problem s question) dispatch
                   {:title "Delete a file or folder" :label "Next" :choice :next})

      :confirm-delete
      (delete-dialog s question dispatch)

      :spar/new-document
      (let [passed-over (:passed-over question)]
        (path-dialog question (steps/question-problem s question) dispatch
                     (cond-> {:title  (assistants/start-title (:assistant question))
                              :label  "Start"
                              :choice :start}
                       passed-over (assoc :label "Start new"
                                          :note  (documents/passed-over-text (assistants/document (:assistant question))
                                                                             passed-over)
                                          :other {:label  (str "Continue " (model/file-name passed-over))
                                                  :choice :continue}))))

      :spar/experiment
      (pane/experiment-dialog (:spar s) (:experiment question) [:answer])

      nil)))

(def palette-size
  "How many files the file palette shows at most."
  50)

(defn palette-items
  "The items of the open palette in the state `s`, as data for `x-command-palette`.
  The file palette holds the best paths for the query, in rank order. The command palette
  holds every command that has a group, group by group, with its keys. A read-only project
  shows no assistant commands."
  [{:keys [palette paths read-only?]}]
  (case (:kind palette)
    :files    (for [p (model/rank-paths paths (:query palette) palette-size)]
                {:id p :label p})
    :commands (for [{:keys [id label group] spec :keys} (->> steps/commands
                                                             (filter :group)
                                                             (remove #(and read-only? (= :explore (:group %))))
                                                             (sort-by (comp steps/group-order :group)))]
                (cond-> {:id (name id) :label label :group (steps/group-labels group)}
                  spec (assoc :shortcut (keymap/shortcut spec))))
    nil))

(def palette-texts
  "The label and placeholder of each kind of palette."
  {:files    {:label "Go to file" :placeholder "File name or namespace"}
   :commands {:label "Commands"   :placeholder "Command"}})

(defn palette-view
  "The open palette for the state `s`, whose choices call `dispatch`, or `nil` when none is open.
  It is a view of the state: its own pick and close are sent to `dispatch`."
  [{:keys [palette] :as s} dispatch]
  (when palette
    [:x-command-palette
     {:key (:kind palette) :open true :close-on-escape "false"
      :filter (if (= :files (:kind palette)) "none" "default")
      :label (get-in palette-texts [(:kind palette) :label])
      :placeholder (get-in palette-texts [(:kind palette) :placeholder])
      :prop/items (palette-items s)
      :on-x-command-palette-query-change (fn [^js e] (dispatch [:palette-query (.. e -detail -query)]))
      :on-x-command-palette-select-request (fn [^js e]
                                             (.preventDefault e)
                                             (dispatch [:palette-pick (.. e -detail -item -id)]))
      :on-x-command-palette-close-request (fn [^js e]
                                            (.preventDefault e)
                                            (dispatch [:palette-close]))}]))

(defn- icon-button
  "A small ghost `x-button` showing `label`, named `title`, that calls `on-click`."
  [label title on-click]
  [:x-button {:variant "ghost" :size "sm" :title title :aria-label title :on-click on-click} label])

(defn- command-click
  "A click handler that runs the command named `command` through `dispatch`."
  [command dispatch]
  (fn [_] (dispatch [:command (steps/command-by-name command)])))

(defn- option
  "A checkbox labelled `label` for the option `k` of the find bar's query `q`.
  A change calls `dispatch` with `[:find-set k checked]`. `title` is its tooltip, or `nil`."
  [q k label title dispatch]
  [:x-checkbox {:class "option" :title (or title "") :checked (boolean (get q k))
                :on-x-checkbox-change-request (fn [^js e]
                                                (.preventDefault e)
                                                (dispatch [:find-set k (.. e -detail -nextChecked)]))}
   label])

(defn- count-text
  "The words for `n` of `noun`, such as \"14 matches\", `more?` saying there were more than shown."
  [n noun more?]
  (let [nouns (if (= "match" noun) "matches" (str noun "s"))]
    (cond (zero? n) (str "No " nouns)
          (= 1 n)   (str "1 " noun)
          :else     (str (when more? "First ") n " " nouns))))

(defn- position-text
  "The position `at` among `n` of `noun`, from 0, as \"3 of 14\", or [[count-text]] with no `at`.
  `more?` says there were more than `n`."
  [at n noun more?]
  (if at (str (inc at) " of " n (when more? "+")) (count-text n noun more?)))

(defn find-status
  "What the find bar says beside its query in the state `s`.
  It is the query's problem, or where the selection is among the matches, or their count."
  [{:keys [find buffers active pending]}]
  (let [{:keys [scope query results]} find
        found                         (:found results)
        problem                       (:problem (search/pattern query))]
    (cond
      (search/blank? query)        ""
      problem                      problem
      (= :file scope)              (if-let [st (get-in buffers [active :buffer/state])]
                                     (let [{n :count i :at} (editor/match-position st query)]
                                       (position-text i n "match" false))
                                     "")
      (:problem found)             (:problem found)
      found                        (position-text (steps/selected-index results) (count (:matches found)) "line" (:more found))
      (contains? pending (:searching results)) "Searching…"
      :else                        "")))

(defn match-groups
  "The matches of a project search grouped by file, in order, as `[path in-file]` pairs.
  Each of `in-file` is `[i match]`, with the match's index among all the `matches`."
  [matches]
  (->> (map-indexed vector matches)
       (partition-by (comp :match/path second))
       (map (fn [in-file] [(:match/path (second (first in-file))) in-file]))))

(defn summary
  "The line over the matches of a project search that found `found`, `{:matches :more}`."
  [{:keys [matches more]}]
  (let [files (count (match-groups matches))]
    (str "In project: " (count-text (count matches) "line" more)
         (when (pos? files) (str " in " files (if (= 1 files) " file" " files"))))))

(defn- marked
  "The line `text` with the matches of `re` in `mark` elements, or as it is for no `re`."
  [re text]
  (if re
    (let [ranges (search/line-ranges re text)
          ends   (concat [0] (mapcat identity ranges) [(count text)])]
      (for [[i [from to]] (map-indexed vector (partition 2 1 ends))
            :when (< from to)]
        (if (odd? i) [:mark (subs text from to)] (subs text from to))))
    [text]))

(defn- matches-view
  "The matches in `results`, a search of the project for the query `q`, grouped by file.
  Clicks on a file's header and on a match call `dispatch`."
  [q {:keys [found folded] :as results} dispatch]
  (let [at (steps/selected-index results)
        re (:pattern (search/pattern q))]
    [:div {:class "find-hits"}
     (for [[path in-file] (match-groups (:matches found))
           :let [folded? (contains? folded path)]]
       [:div {:class "hit-file"}
        [:div {:class "hit-head" :on-click (fn [_] (dispatch [:find-fold path]))}
         [:span {:class "fold"} (if folded? "▸" "▾")]
         [:span {:class "hit-name"} (model/file-name path)]
         [:span {:class "hit-folder"} (model/folder-of path)]
         [:span {:class "fill"}]
         [:span {:class "hit-count"} (str (count in-file))]]
        (when-not folded?
          (for [[i {:match/keys [line excerpt]}] in-file]
            [:div {:class (if (= i at) "hit at" "hit") :on-click (fn [_] (dispatch [:find-open i]))}
             [:span {:class "hit-line"} (str line)]
             [:span {:class "hit-text"} (marked re excerpt)]]))])]))

(defn- query-keys
  "The handler of keys in the find bar's query field, which calls `dispatch`.
  A key of [[bare-edit.steps/find-keys]] goes to the find bar as `[:find-key key shift?]`."
  [dispatch]
  (fn [^js e]
    (when (steps/find-keys (.-key e))
      (.preventDefault e)
      (dispatch [:find-key (.-key e) (.-shiftKey e)]))))

(defn find-bar
  "The find bar for the state `s`, whose controls call `dispatch`, or `nil` when it is closed.
  See [[bare-edit.steps/find-defaults]]."
  [{:keys [find] :as s} dispatch]
  (when find
    (let [{:keys [scope query replacement results]} find
          found    (:found results)
          project? (= :project scope)]
      [:div {:class "find-bar"}
       [:div {:class "find-row"}
        [:x-search-field {:id "find-query" :value (:query/text query) :autocomplete "off"
                          :placeholder (if project? "Find in project" "Find in file")
                          :debounce (if project? "250" "0")
                          :on-x-search-field-input (fn [^js e] (dispatch [:find-set :query/text (.. e -detail -value)]))
                          :on-keydown (query-keys dispatch)}]
        [:span {:class "find-status"} (find-status s)]
        (icon-button "↑" "Previous match (Shift-F3)" (command-click "find-previous" dispatch))
        (icon-button "↓" "Next match (F3)" (command-click "find-next" dispatch))
        (icon-button "✕" "Close (Escape)" (command-click "close" dispatch))]
       [:div {:class "find-options"}
        (option query :query/match-case? "Match case" nil dispatch)
        (option query :query/whole-word? "Whole word" nil dispatch)
        (option query :query/regexp? "Regular expression"
                "JavaScript's rules in the file, Java's in the project" dispatch)
        [:span {:class "fill"}]
        (when (and project? found (not (:problem found)))
          [:span {:class "find-summary"} (summary found)])]
       (if project?
         (when (seq (:matches found)) (matches-view query results dispatch))
         [:div {:class "find-row"}
          [:x-form-field {:id "find-replacement" :value replacement :placeholder "Replace with"
                          :on-x-form-field-input (fn [^js e] (dispatch [:find-replacement (.. e -detail -value)]))}]
          [:x-button {:variant "secondary" :size "sm" :on-click (fn [_] (dispatch [:find-edit :replace-match]))}
           "Replace"]
          [:x-button {:variant "secondary" :size "sm" :on-click (fn [_] (dispatch [:find-edit :replace-all]))}
           "Replace all"]])])))

(defn dependencies-view
  "The floating panel with the dependencies in the state `s`, or `nil` when none are shown.
  `dispatch` takes the event that closes it."
  [s dispatch]
  (when-let [{:dependencies/keys [sym found]} (:dependencies s)]
    (let [title (str "Dependencies of " sym)]
      [:x-floating-panel
       {:open true
        :closable true
        :label title
        :style (str "--x-floating-panel-width: 22rem;"
                 "--x-floating-panel-left: calc(100vw - 22rem - 1rem);"
                 "--x-floating-panel-top: 3rem;")
        :on-x-floating-panel-dismiss-request (fn [_] (dispatch [:close-dependencies]))}
       [:div {:slot "header"} title]
       (if (seq found)
         [:ul
          (for [{:dependency/keys [path line]} found]
            [:li (str path ":" line)])]
         [:p "No dependencies found."])])))

(def fold-lines
  "How many lines of a value or of output a folded results entry shows."
  8)

(defn folded
  "The text `text` cut to its first [[fold-lines]] lines, unless `expanded?`.
  Returns `[shown cut?]`, where `cut?` says whether lines were left out."
  [text expanded?]
  (let [lines (str/split-lines (str text))]
    (if (or expanded? (<= (count lines) fold-lines))
      [(str text) false]
      [(str/join "\n" (take fold-lines lines)) true])))

(defn- code-view
  "The Clojure text `text`, highlighted, in a `pre` of `class`."
  [class text]
  [:pre {:class class}
   (for [[piece cls] (editor/highlighted text)]
     (if cls [:span {:class cls} piece] piece))])

(def status-marks
  "The mark in a results entry's header for each status."
  {:running "…" :ok "✓" :error "✗" :interrupted "■" :unavailable "!" :no-runtime "!" :conflict "!"})

(defn entry-title
  "The heading of the results entry `entry`, after its status mark."
  [{:entry/keys [kind path line form sym]}]
  (case kind
    :eval (str (model/file-name path) ":" line "  " (model/form-head form 50))
    :doc  (str "Docs: " sym)
    :out  "Output"))

(def ^:private path-index
  "The index of the path list given, see [[bare-edit.model/path-index]], kept for the same list."
  (let [last-answer (atom nil)]
    (fn [paths]
      (let [[seen grouped] @last-answer]
        (if (identical? seen paths)
          grouped
          (let [grouped (model/path-index paths)]
            (reset! last-answer [paths grouped])
            grouped))))))

(defn- linked
  "The text `text` with each source location in it that names a file of `paths` as a link.
  A click on a link calls `dispatch` with `[:open-location path line]`."
  [text paths dispatch]
  (for [piece (model/source-pieces text)]
    (if-let [path (and (map? piece)
                       (:path (model/definition (:file piece) (path-index paths))))]
      [:span {:class "location" :title (str "Open " path)
              :on-click (fn [_] (dispatch [:open-location path (:line piece)]))}
       (:text piece)]
      (if (map? piece) (:text piece) piece))))

(defn- entry-body
  "The body of the results entry `entry` for the project's `paths`, whose controls call `dispatch`.
  Long text is folded, see [[folded]], unless `expanded?`."
  [{:entry/keys [id kind status out err value message info sym]} expanded? paths dispatch]
  (let [[out out-cut?]     (folded out expanded?)
        [value value-cut?] (folded value expanded?)
        cut?               (or out-cut? value-cut?)]
    [:div {:class "entry-body"}
     (when (seq out) [:pre {:class "out"} (linked out paths dispatch)])
     (when (seq err) [:pre {:class "err"} (linked err paths dispatch)])
     (case status
       :running [:x-button {:variant "secondary" :size "sm" :on-click (fn [_] (dispatch [:interrupt id]))}
                 "Interrupt"]
       :ok      (case kind
                  :eval (code-view "value" value)
                  :doc  (if (seq info)
                          [:div {:class "doc"}
                           [:code (str (:ns info) (when (:ns info) "/") (:name info))]
                           (when-let [args (:arglists-str info)] (code-view "value" args))
                           (when-let [doc (:doc info)] [:pre {:class "out"} doc])]
                          [:div {:class "message"} (str "No docs for " sym ".")])
                  nil)
       nil      nil
       [:div {:class "message"} message])
     (when (or cut? expanded?)
       [:x-button {:variant "ghost" :size "sm" :on-click (fn [_] (dispatch [:unfold id]))}
        (if expanded? "Show less" "Show all")])]))

(defn entry-view
  "The results entry `entry`, shown in full when `expanded?`, whose controls call `dispatch`.
  A click on its header calls `dispatch` with `[:jump-to id]` when it has code to go to.
  `paths` are the project's paths, for the links in its output."
  [{:entry/keys [id status path] :as entry} expanded? paths dispatch]
  [:div {:class "entry"}
   [:div (if path
           {:class "entry-head jumps" :on-click (fn [_] (dispatch [:jump-to id]))}
           {:class "entry-head"})
    [:span {:class (str "mark " (some-> status name))} (get status-marks status "")]
    [:span {:class "title"} (entry-title entry)]]
   (entry-body entry expanded? paths dispatch)])

(defn results-view
  "The results column for the state `s`, whose controls call `dispatch`: a bar and the entries."
  [{:keys [results unfolded paths]} dispatch]
  [:div {:class "results"}
   [:div {:class "bar results-bar"}
    [:span "Results"]
    [:x-button {:variant "ghost" :size "sm"
                :on-click (fn [_] (dispatch [:command (steps/command-by-name "clear-results")]))}
     "Clear"]]
   (if (seq results)
     [:div {:class "entries"} (for [e results] (entry-view e (contains? unfolded (:entry/id e)) paths dispatch))]
     [:div {:class "empty"} "Evaluate a form to see its result here."])])

(defn tab-label
  "The tab text for the buffer `b`: its file name, marked when deleted or unsaved."
  [b]
  (str (model/file-name (:buffer/path b))
       (cond (:buffer/deleted? b) " (deleted)"
             (steps/unsaved? b)   " ●")))

(defn tab-view
  "The tab of the buffer `b`, whose id is `id`, with its [[tab-label]] and a button that closes it.
  A click on the button calls `dispatch` with `[:close-tab id]`, and does not select the tab."
  [id {:buffer/keys [path] :as b} dispatch]
  [:x-tab {:value (str id) :variant "underline" :size "sm"}
   [:span {:class "tab-name"} (tab-label b)]
   [:span {:class "tab-close" :role "button" :title "Close tab"
           :aria-label (str "Close " (model/file-name path))
           :on-click (fn [^js e] (.stopPropagation e) (dispatch [:close-tab id]))}
    "×"]])

(def tab-bar-class
  "The class of the bar of open files, by which the app finds it to scroll it."
  "tab-bar")

(def tab-bar-selector
  "The CSS selector of the bar of open files."
  (str "." tab-bar-class))

(def brand
  "The editor's name in the style of the BareDOM logo: `<BareEdit>`, with blue brackets."
  [:span {:class "brand"} [:span {:class "bracket"} "<"] "BareEdit" [:span {:class "bracket"} ">"]])

(def kind-names
  "The name of each session kind, as the status bar shows it."
  {:clj "Clojure" :cljs "ClojureScript"})

(def conn-states
  "What the status bar shows for each state of the connection: its words and its tone.
  The tone, `ok`, `busy`, `bad` or `idle`, is the class that colours the dot."
  {:connecting   {:words "connecting"   :tone "busy"}
   :open         {:words "connected"    :tone "ok"}
   :reconnecting {:words "reconnecting" :tone "busy"}
   :closed       {:words "disconnected" :tone "bad"}})

(def repl-states
  "What the status bar shows for the last status heard from a REPL: its words and its tone.
  `nil` is a REPL that has not been used."
  {nil          {:words "not used yet"  :tone "idle"}
   :running     {:words "busy"          :tone "busy"}
   :ok          {:words "ready"         :tone "ok"}
   :error       {:words "ready"         :tone "ok"}
   :interrupted {:words "ready"         :tone "ok"}
   :no-runtime  {:words "no JS runtime" :tone "bad"}
   :unavailable {:words "unavailable"   :tone "bad"}})

(defn status-bar
  "The bar under the panes for the state `s`, whose palette button calls `dispatch`."
  [{:keys [project read-only? conn repl buffers active]} dispatch]
  (let [{:buffer/keys [path state]} (get buffers active)
        [line col]           (some-> state editor/cursor-position)]
    [:div {:class "status-bar"}
     [:span {:class "project"} (or project "")]
     (when read-only? [:span {:class "read-only"} "read-only"])
     (let [{:keys [words tone]} (conn-states conn)]
       [:span {:class (str "dot " tone)} words])
     (for [kind [:clj :cljs]
           :let [{:keys [status message]} (get repl kind)
                 {:keys [words tone]}     (repl-states status)]]
       [:span {:class (str "dot " tone) :title (or message "")}
        (str (kind-names kind) ": " words)])
     [:span {:class "fill"}]
     [:span {:class "kind"} (or (kind-names (p/kind-for path))
                                (model/language-names (some-> path model/language-of))
                                "")]
     [:span {:class "cursor"} (if line (str "Ln " line ", Col " col) "")]
     [:x-button {:variant "ghost" :size "sm" :title "Show all commands (Mod-Shift-p or F1)"
                 :on-click (fn [_] (dispatch [:command (steps/command-by-name "command-palette")]))}
      "Commands"]]))

(def tree-json
  "Returns the `x-tree` items for the path list `paths`, as JSON, kept for the same list."
  (let [last-result (atom [nil "[]"])]
    (fn [paths]
      (let [[k v] @last-result]
        (if (= k paths)
          v
          (let [v (js/JSON.stringify (clj->js (model/tree-items paths)))]
            (reset! last-result [paths v])
            v))))))

(defn root-font-size
  "The font size of the page's root for the look and feel `config`, as CSS.
  It is `:ui-font-size` in pixels, or `\"\"` for the browser's default. The interface is sized
  in `rem`, so this one size scales it."
  [{:keys [ui-font-size]}]
  (if ui-font-size (str ui-font-size "px") ""))

(defn font-style
  "The inline style that gives an element the code fonts of the look and feel `config`.
  It sets `--x-font-family-mono` when `config` names a font, and `--x-font-size-base` to
  `:font-size` in pixels, or else `medium`."
  [{:keys [font-family font-size]}]
  (str (when font-family (str "--x-font-family-mono:" font-family ";"))
       "--x-font-size-base:" (if font-size (str font-size "px") "medium") ";"))

(defn ruler-style
  "The inline style that places the editor's guide line for the look and feel `config`.
  It sets `--ruler` to `:ruler`, or the default of [[bare-edit.protocol/ruler-columns]], in
  `ch`. With `:ruler false` it is empty."
  [{:keys [ruler]}]
  (let [column (if (nil? ruler) (:default p/ruler-columns) ruler)]
    (if column (str "--ruler:" column "ch;") "")))

(defn syntax-style
  "The CSS that sets the theme's syntax colours to the look and feel's `syntax` overrides.
  `syntax` holds a map of token to colour for each mode, `:light` and `:dark`."
  [{:keys [light dark]}]
  (let [rule (fn [mode colours]
               (when (seq colours)
                 (str "@media (prefers-color-scheme: " mode "){.app{"
                      (apply str (for [[token colour] (sort colours)]
                                   (str "--x-color-syntax-" (name token) ":" colour ";")))
                      "}}")))]
    (str (rule "light" light) (rule "dark" dark))))

(defn page
  "The page, as hiccup, for the state `s`, whose controls call `dispatch` with events.
  The results column and the assistant pane are always on the page, so the editor never
  moves, and each takes no room while it is closed."
  [{:keys [tabs buffers active paths expanded conn results-open? config spar] :as s} dispatch]
  (let [active-b   (get buffers active)
        fonts      (font-style config)
        {:keys [bar? open? position]} (pane/layout spar)]
    [:x-theme {:preset (:preset config) :class "app"}
     [:x-split-pane {:position "22" :class "panes"}
      [:div {:slot "start" :class "files"}
       [:div {:class "bar files-bar"} brand]
       [:div {:class "tree"}
        [:x-tree {:label "Files" :selection "leaf" :guides true
                  :items (tree-json paths)
                  :expanded (js/JSON.stringify (clj->js expanded))
                  :selected (js/JSON.stringify (clj->js (if (and active-b (not (model/settings? (:buffer/path active-b))))
                                                           [(:buffer/path active-b)]
                                                           [])))
                  :on-x-tree-toggle (fn [^js e] (dispatch [:expand (vec (.. e -detail -nextExpanded))]))
                  :on-x-tree-select (fn [^js e] (dispatch [:open-file (.. e -detail -id)]))}]]]
      [:x-split-pane {:slot "end" :class (if results-open? "inner" "inner closed")
                      :position (if results-open? "62" "100") :disabled (not results-open?)}
      [:div {:slot "start" :class "main"}
       ;; the split is always on the page, so the editor never moves; without an open pane
       ;; the pane takes no room
       [:x-split-pane {:class (if open? "editor-split" "editor-split closed") :orientation "vertical"
                       :position (if open? (str position) "100") :disabled (not open?)
                       :on-x-split-pane-resize-end (fn [^js e] (dispatch [:spar/position (.. e -detail -position)]))}
        [:div {:slot "start" :class "editor-area"}
         ;; the tab bar shows even with no tabs, so its line meets the results bar's
         [:x-tabs {:class (str "bar " tab-bar-class) :value (str active) :label "Open files"
                   :on-value-change-request (fn [^js e]
                                              (.preventDefault e)
                                              (dispatch [:select-tab (js/parseInt (.. e -detail -value))]))}
          (for [id tabs]
            (tab-view id (get buffers id) dispatch))]
         ;; hidden while the active file loads, so nothing typed lands in the previous file's text
         [:div {:id "editor" :data-keep true
                :style (str fonts (ruler-style config) (when (steps/loading? active-b) "display:none"))}]
         ;; render matches children by position, so the message and the find bar come after
         ;; the editor, each in a fixed slot: one that came before would move the editor's
         ;; place, and the editor would be rebuilt
         [:div {:class "slot"}
          (when (empty? tabs)
            [:div {:class "empty"} (if (= conn :closed) "Disconnected. Restart bareedit." "Open a file from the tree.")])]
         [:div {:class "slot"} (find-bar s dispatch)]]
        [:div {:slot "end" :class "spar-pane" :style fonts} (when open? (pane/pane-view spar (spar-host/document-text s) editor/highlighted))]]
       [:div {:class "slot"} (when bar? (pane/bar-view spar))]]
      [:div {:slot "end" :class "results-pane" :style fonts} (when results-open? (results-view s dispatch))]]]
     (status-bar s dispatch)
     ;; render matches children by position, so each overlay has a fixed slot and one
     ;; appearing never moves another; the toaster keeps its toasts (:data-keep)
     [:x-toaster {:id "toaster" :data-keep true}]
     [:div {:class "slot"} (question-view s dispatch)]
     [:div {:class "slot"} (palette-view s dispatch)]
     [:div {:class "slot"} (dependencies-view s dispatch)]
     [:style {:class "syntax"} (syntax-style (:syntax config))]]))
