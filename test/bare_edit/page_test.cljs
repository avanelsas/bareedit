(ns bare-edit.page-test
  "Tests the page as a value, rendered from a state with no browser.
  Each control is checked by the event its handler dispatches."
  (:require [bare-edit.editor :as editor]
            [bare-edit.page :as page]
            [bare-edit.search :as search]
            [bare-edit.spar.session :as session]
            [bare-edit.steps :as steps]
            [clojure.test :refer [deftest is testing]]))

(defn- elements
  [h tag]
  (filter #(and (vector? %) (= tag (first %)))
          (tree-seq #(or (vector? %) (seq? %)) #(if (vector? %) (rest %) (seq %)) h)))

(defn- text
  [h]
  (apply str (filter string? (tree-seq #(or (vector? %) (seq? %)) seq h))))

(defn- editor-style
  "The style of the editor's element in the hiccup `h`."
  [h]
  (some #(when (= "editor" (:id (second %))) (:style (second %))) (elements h :div)))

(defn- tab-names
  "The name shown on each tab in the hiccup `h`, without its close button."
  [h]
  (for [tab (elements h :x-tab)]
    (text (filter #(= "tab-name" (:class (second %))) (elements tab :span)))))

(defn- render
  "The page for the state `s`, with a `dispatch` that records events in `events`."
  [s events]
  (page/page s #(swap! events conj %)))

(def state
  "A state with `src/a.clj` open, loaded and edited, and `src/b.clj` open but still loading."
  (-> steps/initial-state
      (assoc :conn :open :paths ["src/a.clj" "src/b.clj"] :tabs [1 2] :active 1)
      (assoc-in [:buffers 1] {:buffer/path "src/a.clj" :buffer/disk {:file/text "(ns a)" :file/version "v1"}
                              :buffer/state (editor/new-state "(ns a) 1")})
      (assoc-in [:buffers 2] {:buffer/path "src/b.clj"})))

(deftest tabs-and-tree
  (let [events (atom [])
        h      (render state events)]
    (is (= ["a.clj ●" "b.clj"] (tab-names h)))
    (testing "a tab's close button closes it, and does not select it"
      (let [stopped (atom false)]
        ((:on-click (second (first (filter #(= "tab-close" (:class (second %))) (elements h :span)))))
         #js {:stopPropagation #(reset! stopped true)})
        (is @stopped)
        (is (= [[:close-tab 1]] @events))
        (reset! events [])))
    (testing "the tree has a header with the editor's name"
      (is (= "<BareEdit>" (text (filter #(= "bar files-bar" (:class (second %))) (elements h :div))))))
    (testing "selecting a file in the tree opens it"
      ((:on-x-tree-select (second (first (elements h :x-tree)))) #js {:detail #js {:id "src/b.clj"}})
      (is (= [[:open-file "src/b.clj"]] @events)))
    (testing "the editor shows the active buffer, and hides while the active one loads"
      (is (= "--x-font-size-base:medium;--ruler:80ch;" (editor-style h)))
      (is (= "--x-font-size-base:medium;--ruler:80ch;display:none" (editor-style (render (assoc state :active 2) events)))))))

(deftest question-dialogs
  (testing "no question, no dialog"
    (is (empty? (elements (render state (atom [])) :x-modal))))
  (testing "the close question names the file, and each button answers it"
    (let [events (atom [])
          h      (render (steps/ask state {:kind :close :buffer 1}) events)]
      (is (re-find #"Save a\.clj\?" (text (elements h :x-modal))))
      (doseq [b (elements (elements h :x-modal) :x-button)] ((:on-click (second b)) nil))
      (is (= [[:answer :cancel] [:answer :discard] [:answer :save]] @events))))
  (testing "only the first question shows"
    (let [s (-> state
                (steps/ask {:kind :disk-change :buffer 1 :disk {:file/text "x" :file/version "v2"}})
                (steps/ask {:kind :close :buffer 1}))
          h (render s (atom []))]
      (is (= 1 (count (elements h :x-modal))))
      (is (= ["Take disk" "Keep mine"] (map text (elements (elements h :x-modal) :x-button)))))))

(deftest the-delete-dialog-says-what-goes
  (let [events  (atom [])
        confirm (fn [s path] (elements (render (steps/ask s {:kind :confirm-delete :path path}) events) :x-modal))]
    (testing "a folder lists its files, marks the unsaved ones, and its button counts them"
      (let [h (confirm state "src")]
        (is (re-find #"Delete src\?" (text h)))
        (is (= ["src/a.clj (unsaved)" "src/b.clj"] (map text (elements h :li))))
        (is (re-find #"Unsaved changes in 1 file are lost too\." (text h)))
        (is (= ["Cancel" "Delete 2 files"] (map text (elements h :x-button))))
        (doseq [b (elements h :x-button)] ((:on-click (second b)) nil))
        (is (= [[:answer :cancel] [:answer :delete]] @events))))
    (testing "a long list ends with how many more"
      (let [many (assoc state :paths (mapv #(str "src/f" % ".clj") (range 12)))]
        (is (= "and 2 more" (text (last (elements (confirm many "src") :li)))))))
    (testing "a file names itself, and a path with no file says what happens"
      (is (= "Delete file" (text (last (elements (confirm state "src/b.clj") :x-button)))))
      (is (re-find #"If it is an empty folder" (text (confirm state "src/empty")))))
    (testing "a file never saved says its text is lost"
      (let [s (-> state
                  (assoc-in [:buffers 3] {:buffer/path "src/n.clj" :buffer/disk {:file/text "" :file/version :absent}
                                          :buffer/state (editor/new-state "typed")})
                  (update :tabs conj 3))]
        (is (re-find #"src/n\.clj was never saved\. Its tab closes, and its text is lost\." (text (confirm s "src/n.clj"))))))))

(defn- fake-event
  "A DOM event stand-in with `detail`, which records a call to `preventDefault` in `prevented`."
  [detail prevented]
  #js {:detail (clj->js detail) :preventDefault #(reset! prevented true)})

(deftest the-palette-is-a-view-of-the-state
  (let [events    (atom [])
        prevented (atom false)
        el        (first (elements (render (assoc state :palette {:kind :commands :query ""}) events)
                                   :x-command-palette))]
    (testing "a pick is refused to the palette and dispatched, so the state alone closes it"
      ((:on-x-command-palette-select-request (second el)) (fake-event {:item {:id "save"}} prevented))
      (is @prevented)
      (is (= [[:palette-pick "save"]] @events)))
    (testing "a close is refused to the palette and dispatched"
      (reset! events []) (reset! prevented false)
      ((:on-x-command-palette-close-request (second el)) (fake-event {} prevented))
      (is @prevented)
      (is (= [[:palette-close]] @events)))))

(defn- click
  "Calls the `:on-click` of the element `el`, a hiccup vector."
  [el]
  ((:on-click (second el)) nil))

(deftest the-dependencies-panel
  (let [events (atom [])
        view   #(page/dependencies-view (assoc state :dependencies %) (fn [e] (swap! events conj e)))
        found  [{:dependency/path "src/c.clj" :dependency/line 3}
                {:dependency/path "src/d.cljs" :dependency/line 12}]
        h      (view {:dependencies/sym "foo" :dependencies/found found})]
    (testing "with no dependencies, there is no panel"
      (is (nil? (view nil))))
    (testing "the panel names the symbol, in its header and as its label"
      (is (re-find #"Dependencies of foo" (text (elements h :div))))
      (is (= "Dependencies of foo" (:label (second h)))))
    (testing "each dependency is one item, with its file and line"
      (is (= ["src/c.clj:3" "src/d.cljs:12"] (map text (elements h :li)))))
    (testing "with none found, the panel says so"
      (let [h2 (view {:dependencies/sym "foo" :dependencies/found []})]
        (is (empty? (elements h2 :li)))
        (is (re-find #"No dependencies found" (text h2)))))
    (testing "a close is dispatched, so the state alone closes the panel"
      ((:on-x-floating-panel-dismiss-request (second h)) nil)
      (is (= [[:close-dependencies]] @events)))))

(deftest result-entries
  (let [events (atom [])
        entry  {:entry/id 7 :entry/kind :eval :entry/path "src/a.clj" :entry/line 3 :entry/form "(+ 1 2)" :entry/status :ok :entry/out "hi\n" :entry/value "3"}
        h      (page/entry-view entry false [] #(swap! events conj %))]
    (testing "the header names the file, the line and the form"
      (is (= "src/a.clj" (:entry/path entry)))
      (is (re-find #"a\.clj:3  \(\+ 1 2\)" (text h))))
    (testing "the output comes before the value"
      (is (re-find #"hi\n.*3" (text h))))
    (testing "a click on the header jumps to the code"
      (click (first (filter #(= "entry-head jumps" (:class (second %))) (elements h :div))))
      (is (= [[:jump-to 7]] @events))))
  (testing "a running entry has an interrupt button"
    (let [events (atom [])
          h      (page/entry-view {:entry/id 7 :entry/kind :eval :entry/path "a.clj" :entry/line 1 :entry/form "x" :entry/status :running}
                                  false [] #(swap! events conj %))]
      (click (first (elements h :x-button)))
      (is (= [[:interrupt 7]] @events))))
  (testing "an entry that failed shows its message"
    (is (re-find #"boom" (text (page/entry-view {:entry/id 1 :entry/kind :eval :entry/path "a.clj" :entry/line 1 :entry/form "x"
                                                 :entry/status :error :entry/message "boom"} false [] identity)))))
  (testing "docs show the name, the arglists and the doc"
    (is (re-find #"clojure.core/map.*\[f coll\].*Returns"
                 (text (page/entry-view {:entry/id 1 :entry/kind :doc :entry/sym "map" :entry/status :ok
                                          :entry/info {:ns "clojure.core" :name "map" :arglists-str "([f coll])"
                                                        :doc "Returns a lazy sequence."}}
                                         false [] identity))))))

(deftest links-in-output
  (let [events (atom [])
        err    "Execution error (ArithmeticException) at demo.core/boom (core.clj:4).\nDivide by zero\n"
        h      (page/entry-view {:entry/id 2 :entry/kind :eval :entry/path "src/a.clj" :entry/line 1 :entry/form "(boom 1)"
                                 :entry/status :error :entry/message "The evaluation threw" :entry/err err
                                 :entry/out "\tat clojure.lang.Numbers.divide(Numbers.java:190)\n"}
                                false ["src/a.clj" "src/demo/core.clj"] #(swap! events conj %))
        links  (filter #(= "location" (:class (second %))) (elements h :span))]
    (testing "a location in a project file is a link, and one outside stays text"
      (is (= ["core.clj:4"] (map text links)))
      (is (re-find #"Numbers\.java:190" (text h))))
    (testing "the text reads as before"
      (is (re-find #"at demo\.core/boom \(core\.clj:4\)\.\nDivide by zero" (text h))))
    (testing "a click opens the file at the line"
      (click (first links))
      (is (= [[:open-location "src/demo/core.clj" 4]] @events)))))

(deftest folding-long-results
  (let [long-value (apply str (interpose "\n" (range 20)))]
    (is (= [(apply str (interpose "\n" (range page/fold-lines))) true] (page/folded long-value false)))
    (is (= [long-value false] (page/folded long-value true)))
    (is (= ["1" false] (page/folded "1" false)))
    (testing "a folded entry has a button that shows it all"
      (let [events (atom [])
            h      (page/entry-view {:entry/id 4 :entry/kind :eval :entry/path "a.clj" :entry/line 1 :entry/form "x" :entry/status :ok
                                     :entry/value long-value}
                                    false [] #(swap! events conj %))]
        (click (last (elements h :x-button)))
        (is (= [[:unfold 4]] @events))))
    (testing "an unfolded entry shows it all, with a button that folds it again"
      (let [h (page/entry-view {:entry/id 4 :entry/kind :eval :entry/path "a.clj" :entry/line 1 :entry/form "x" :entry/status :ok
                                :entry/value long-value}
                               true [] identity)]
        (is (re-find #"19" (text h)))
        (is (= "Show less" (text (last (elements h :x-button)))))))))

(deftest the-results-column
  (testing "it shows when open, and takes no room when closed"
    (let [open-h   (render (steps/add-entry state {:id 1 :kind :out :out "x"}) (atom []))
          closed-h (render (assoc state :results-open? false) (atom []))]
      (is (seq (elements open-h :x-button)))
      (is (= "100" (some #(when (= "inner closed" (:class (second %))) (:position (second %)))
                         (elements closed-h :x-split-pane))))
      (testing "and the editor stays on the page either way"
        (is (= "--x-font-size-base:medium;--ruler:80ch;" (editor-style closed-h)))))))

(deftest the-look-and-feel
  (testing "the x-theme picks its own preset until the look and feel arrives"
    (is (nil? (:preset (second (render state (atom [])))))))
  (let [h (render (assoc state :config {:preset "ocean" :font-family "Menlo, monospace" :font-size 14}) (atom []))]
    (testing "then it is the user's"
      (is (= "ocean" (:preset (second h)))))
    (testing "the fonts go on the editor and the results column only, the guide line on the editor"
      (is (= "--x-font-family-mono:Menlo, monospace;--x-font-size-base:14px;--ruler:80ch;" (editor-style h)))
      (is (= "--x-font-family-mono:Menlo, monospace;--x-font-size-base:14px;"
             (some #(when (= "results-pane" (:class (second %))) (:style (second %)))
                   (elements h :div))))
      (is (nil? (:style (second h)))))
    (testing "a font the file does not name is not set, and code without a size takes the browser's"
      (is (= "--x-font-size-base:12px;" (page/font-style {:font-size 12})))
      (is (= "--x-font-size-base:medium;" (page/font-style {}))))))

(deftest the-guide-line
  (is (= "--ruler:80ch;" (page/ruler-style {})))
  (is (= "--ruler:100ch;" (page/ruler-style {:ruler 100})))
  (is (= "" (page/ruler-style {:ruler false}))))

(deftest the-interface-size
  (is (= "18px" (page/root-font-size {:ui-font-size 18})))
  (is (= "" (page/root-font-size {})))
  (is (= "" (page/root-font-size nil))))

(deftest the-status-bar
  (let [events (atom [])
        s      (assoc state :project "demo" :repl {:clj {:status :no-runtime :message "No runtime."}})
        bar    (page/status-bar s #(swap! events conj %))]
    (is (= "democonnectedClojure: no JS runtimeClojureScript: not used yetClojureLn 1, Col 1Commands" (text bar)))
    (testing "a read-only project says so after its name"
      (is (= "demoread-onlyconnected" (subs (text (page/status-bar (assoc s :read-only? true) identity)) 0 22))))
    (testing "a REPL's message is its tooltip"
      (is (= "No runtime." (some #(when (= "dot bad" (:class (second %))) (:title (second %)))
                                 (elements bar :span)))))
    (testing "the button opens the command palette"
      (click (first (elements bar :x-button)))
      (is (= [[:command (steps/command-by-name "command-palette")]] @events)))))

(deftest the-rename-dialog
  (let [events (atom [])
        h      (render (steps/ask state {:kind :rename :buffer 1 :path "src/b.clj"}) events)
        modal  (elements h :x-modal)]
    (testing "it names the file, and says why a path cannot be used"
      (is (re-find #"Rename a\.clj" (text modal)))
      (is (= "A file with that path exists." (:error (second (first (elements modal :x-form-field)))))))
    (testing "its button is off while there is a problem"
      (is (:disabled (second (last (elements modal :x-button))))))
    (testing "typing goes to the question"
      ((:on-x-form-field-input (second (first (elements modal :x-form-field)))) #js {:detail #js {:value "src/c.clj"}})
      (is (= [[:question-path "src/c.clj"]] @events)))))

(deftest the-command-palette-is-grouped
  (let [items (page/palette-items (assoc state :palette {:kind :commands :query ""}))
        runs  (map first (partition-by identity (map :group items)))]
    (testing "the groups come in their order, each once"
      (is (= (map :label steps/command-groups) runs)))
    (testing "a group keeps the order of the command list"
      (is (= ["Go to file" "New file" "Rename file" "Delete file or folder" "Save" "Save all" "Refresh file tree"]
             (map :label (filter #(= "File" (:group %)) items)))))
    (testing "a command with keys shows them, and one without shows none"
      (let [item (fn [label] (first (filter #(= label (:label %)) items)))]
        (is (= "Mod+S" (:shortcut (item "Save"))))
        (is (not (contains? (item "New file") :shortcut)))))
    (testing "commands outside the palette are left out"
      (is (not-any? #(= "command-palette" (:id %)) items)))))

(deftest syntax-colour-overrides
  (testing "each mode's colours apply only in that mode"
    (is (= (str "@media (prefers-color-scheme: light){.app{--x-color-syntax-keyword:#a626a4;}}"
                "@media (prefers-color-scheme: dark){.app{--x-color-syntax-keyword:#c678dd;"
                "--x-color-syntax-string:#98c379;}}")
           (page/syntax-style {:light {:keyword "#a626a4"} :dark {:string "#98c379" :keyword "#c678dd"}}))))
  (testing "no overrides, no CSS"
    (is (= "" (page/syntax-style nil)))
    (is (= "" (page/syntax-style {:light {}}))))
  (testing "the page carries the overrides"
    (is (= (page/syntax-style {:dark {:tag "teal"}})
           (text (elements (render (assoc state :config {:syntax {:dark {:tag "teal"}}}) (atom [])) :style))))))

(deftest the-find-bar
  (is (nil? (page/find-bar state identity)))
  (let [events (atom [])
        in-file (assoc state :find (assoc-in steps/find-defaults [:query :query/text] "a"))
        h       (render in-file events)]
    (testing "in the file it counts the matches and can replace"
      (is (= "1 match" (page/find-status in-file)))
      (is (seq (elements h :x-form-field))))
    (testing "typing sets the query"
      ((:on-x-search-field-input (second (first (elements h :x-search-field)))) #js {:detail #js {:value "ns"}})
      (is (= [[:find-set :query/text "ns"]] @events))))
  (let [events  (atom [])
        found   {:matches [{:match/path "src/b.clj" :match/line 4 :match/excerpt "(defn f [])"}] :more true}
        project (assoc state :find (-> steps/find-defaults (assoc :scope :project :results {:found found})
                                         (assoc-in [:query :query/text] "defn")))
        h       (render project events)]
    (is (= "1 line" (page/find-status project)) "the project counts lines")
    (is (= "In project: 1 line in 1 file" (page/summary found)))
    (is (empty? (elements h :x-form-field)))
    (testing "the matches are grouped by file, with the query marked"
      (is (= "▾b.cljsrc/1" (text (first (filter #(= "hit-head" (:class (second %))) (elements h :div))))))
      (is (= [[:mark "defn"]] (elements h :mark))))
    (testing "a click on a line opens it, and on a file's header folds it"
      (let [hit  (first (filter #(= "hit" (:class (second %))) (elements h :div)))
            head (first (filter #(= "hit-head" (:class (second %))) (elements h :div)))]
        (is (= "4(defn f [])" (text hit)))
        ((:on-click (second hit)) nil)
        ((:on-click (second head)) nil)
        (is (= [[:find-open 0] [:find-fold "src/b.clj"]] @events)))))
  (testing "the position among the matches"
    (let [found {:matches (mapv (fn [n] {:match/path "a" :match/line n :match/excerpt "x"}) (range 1 15)) :more false}]
      (is (= "3 of 14" (page/find-status (assoc state :find (assoc steps/find-defaults :scope :project
                                                                    :query (assoc search/blank-query :query/text "x")
                                                                    :results {:found found
                                                                              :selected {:match/path "a" :match/line 3}})))))))
  (testing "a broken regular expression says so"
    (is (= "The regular expression is not valid."
           (page/find-status (assoc state :find (assoc steps/find-defaults :query (assoc search/blank-query :query/text "(" :query/regexp? true))))))))

(deftest barespar-on-the-page
  (let [page-of #(page/page (assoc steps/initial-state :spar %) (fn [_]))
        divs (fn [h cls] (filter #(= cls (:class (second %))) (elements h :div)))
        split (fn [h] (second (first (filter #(= "vertical" (:orientation (second %))) (elements h :x-split-pane)))))
        open {:session (session/start :exploration "docs/exploration.md" "# Exploration\n")}]
    (testing "with a session, the pane sits in the split under the editor, and its bar below"
      (let [h (page-of open)]
        (is (seq (divs h "spar")))
        (is (seq (divs h "spar-bar")))
        (is (not (:disabled (split h))))))
    (testing "minimized, the pane takes no room and its split cannot be dragged, but the bar stays"
      (let [h (page-of (assoc open :pane {:minimized? true}))]
        (is (= "100" (:position (split h))))
        (is (:disabled (split h)))
        (is (empty? (divs h "spar")))
        (is (seq (divs h "spar-bar")))))
    (testing "without a session, there is no bar, and the pane takes no room"
      (let [h (page-of {})]
        (is (empty? (divs h "spar-bar")))
        (is (= "100" (:position (split h)))))))
  (testing "a read-only project lists no assistant commands"
    (let [labels #(set (map :label (page/palette-items (assoc % :palette {:kind :commands :query ""}))))]
      (is (contains? (labels steps/initial-state) "Start exploration assistant"))
      (is (not (contains? (labels (assoc steps/initial-state :read-only? true)) "Start exploration assistant")))))
  (testing "the new-document dialog says why the open document was not continued, and offers to continue it"
    (let [s (assoc steps/initial-state :questions [{:kind :spar/new-document :assistant :spec :path "docs/spec.md"
                                                    :language :markdown :passed-over "notes/idea.md"}])
          modal (text (first (elements (page/page s (fn [_])) :x-modal)))]
      (is (re-find #"notes/idea\.md does not have the sections of a spec\. Continue it as a spec, or start a new one\." modal))
      (is (re-find #"Continue idea\.md" modal))
      (is (re-find #"Start new" modal))))
  (testing "with no document passed over, the dialog offers only to start"
    (let [s (assoc steps/initial-state :questions [{:kind :spar/new-document :assistant :spec :path "docs/spec.md"
                                                    :language :markdown}])
          modal (text (first (elements (page/page s (fn [_])) :x-modal)))]
      (is (not (re-find #"Continue" modal)))
      (is (re-find #"Start" modal)))))
