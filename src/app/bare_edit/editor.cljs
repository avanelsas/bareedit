(ns bare-edit.editor
  "The CodeMirror 6 editor for Clojure, with Markdown, HTML, CSS, JSON, JavaScript and text.
  There is one view; each buffer holds its own immutable `EditorState`, and the view shows
  the active buffer's. The theme and highlighting use BareDOM's `--x-*` colour tokens, so
  dark mode follows the BareDOM theme."
  (:require ["@codemirror/autocomplete" :refer [autocompletion closeBrackets completeAnyWord
                                                completionKeymap startCompletion]]
            ["@codemirror/commands" :refer [history historyKeymap indentMore insertNewlineAndIndent
                                            standardKeymap toggleComment]]
            ["@codemirror/lang-css" :refer [css]]
            ["@codemirror/lang-html" :refer [html]]
            ["@codemirror/lang-javascript" :refer [javascript]]
            ["@codemirror/lang-json" :refer [json]]
            ["@codemirror/lang-markdown" :refer [markdown markdownLanguage]]
            ["@codemirror/language" :refer [bracketMatching HighlightStyle syntaxHighlighting
                                            syntaxTree]]
            ["@codemirror/state" :refer [Compartment EditorState RangeSetBuilder StateEffect StateField]]
            ["@codemirror/search" :refer [selectNextOccurrence]]
            ["@codemirror/view" :refer [Decoration drawSelection EditorView keymap lineNumbers ViewPlugin
                                        WidgetType]]
            ["@lezer/highlight" :refer [highlightTree tags]]
            [bare-edit.search :as search]
            [clojure.string :as str]
            [nextjournal.clojure-mode :as cm-clj]
            [nextjournal.clojure-mode.commands :as commands]
            [nextjournal.clojure-mode.extensions.close-brackets :as close-brackets]
            [nextjournal.clojure-mode.extensions.eval-region :as eval-region]
            [nextjournal.clojure-mode.extensions.formatting :as formatting]
            [nextjournal.clojure-mode.extensions.selection-history :as sel-history]))

(def ^:private line-indent
  "The space before the text of each line, which the guide line counts its column from."
  "6px")

(def theme
  "The editor's look, from BareDOM's colour and font tokens.
  It covers the text and every CodeMirror surface the editor shows: the completion popup
  and the matches of the find bar, so all of them follow the BareDOM theme in light and dark mode. A dashed guide line marks the column in
  `--ruler`, drawn over the lines, and none shows without it."
  (.theme EditorView
          (clj->js {"&"                          {:height "100%" :color "var(--x-color-text)"
                                                  :backgroundColor "var(--x-color-bg)"}
                    ".cm-scroller"               {:fontFamily "var(--x-font-family-mono, monospace)"
                                                  :fontSize "var(--x-font-size-base, 14px)"
                                                  :lineHeight "1.5"}
                    ".cm-content"                {:caretColor "var(--x-color-primary)" :position "relative"}
                    ".cm-line"                   {:paddingLeft line-indent}
                    ".cm-content::after"         {:content "\"\"" :position "absolute" :top "0" :bottom "0"
                                                  :left (str "calc(" line-indent " + var(--ruler, -100vw))")
                                                  :borderLeft "1px dashed var(--x-color-border)"
                                                  :pointerEvents "none"}
                    ".cm-cursor"                 {:borderLeftColor "var(--x-color-primary)"}
                    "&.cm-focused"               {:outline "none"}
                    ".cm-gutters"                {:backgroundColor "var(--x-color-bg)"
                                                  :color "var(--x-color-text-muted)" :border "none"}
                    ".cm-lineNumbers .cm-gutterElement" {:padding "0 12px 0 16px" :opacity "0.6"}
                    ".cm-activeLine"             {:backgroundColor "var(--x-color-surface-hover)"}
                    ".cm-selectionBackground, &.cm-focused .cm-selectionBackground"
                    {:backgroundColor "color-mix(in srgb, var(--x-color-primary) 25%, transparent)"}
                    ".cm-matchingBracket"        {:color "var(--x-color-primary)" :fontWeight "bold"
                                                  :backgroundColor "transparent"}
                    ".cm-nonmatchingBracket"     {:color "var(--x-color-danger)"}
                    ".cm-tooltip"                {:backgroundColor "var(--x-color-bg)"
                                                  :color "var(--x-color-text)"
                                                  :border "1px solid var(--x-color-border)"
                                                  :borderRadius "var(--x-radius-md, 6px)"}
                    ".cm-tooltip-autocomplete > ul > li[aria-selected]"
                    {:backgroundColor "color-mix(in srgb, var(--x-color-primary) 30%, transparent)"
                     :color "var(--x-color-text)"}
                    ".cm-completionMatchedText"  {:textDecoration "none" :fontWeight "bold"
                                                  :color "var(--x-color-primary)"}
                    ".cm-searchMatch"            {:backgroundColor "color-mix(in srgb, var(--x-color-warning) 30%, transparent)"}
                    ".cm-searchMatch.cm-searchMatch-selected"
                    {:backgroundColor "color-mix(in srgb, var(--x-color-warning) 60%, transparent)"}
                    ;; suggestions stay neutral: struck grey for old text, an accent tint for new
                    ".cm-sugg-old"               {:textDecoration "line-through"
                                                  :color "var(--x-color-text-muted)"}
                    ".cm-sugg-new"               {:paddingLeft line-indent :whiteSpace "pre-wrap"
                                                  :backgroundColor "color-mix(in srgb, var(--x-color-primary) 10%, transparent)"}
                    ".cm-sugg-chip"              {:color "var(--x-color-primary)" :fontSize "0.85em"
                                                  :marginLeft "0.5ch"}
                    ".cm-sugg-new > .cm-sugg-chip" {:marginLeft "0"}
                    ".cm-sugg-faded"             {:opacity "0.6" :outline "1px dashed var(--x-color-border)"}
                    ".cm-sugg-point"             {:text-decoration "underline wavy var(--x-color-primary)"
                                                  :text-underline-offset "3px"}})))

(def syntax-colours
  "The BareDOM syntax token that colours each kind of Clojure code, as `[tag token]` pairs.
  `tag` is the style tag clojure-mode gives the code, and `token` is one of
  [[bare-edit.protocol/syntax-tokens]]. The symbol in call position and the defining forms,
  such as `defn`, are keywords; the name a form defines is a function; Clojure keywords,
  numbers, booleans and `nil` are constants; docstrings are strings; metadata is a type.
  Other symbols keep the text colour. In Markdown, headings are keywords, links functions,
  code strings, quotes comments, and the marks such as `#` and `*` are tags. In HTML, CSS,
  JSON and JavaScript, tag names are tags, attributes, classes and types are types, and
  properties and called functions are functions."
  [[(.-comment tags)                           :comment]
   [(.-lineComment tags)                       :comment]
   [(.-keyword tags)                           :keyword]
   [(.-definitionKeyword tags)                 :keyword]
   [(.-macroName tags)                         :keyword]
   [(.definition tags (.-variableName tags))   :function]
   [(.-string tags)                            :string]
   [(.-regexp tags)                            :string]
   [(.-emphasis tags)                          :string]
   [(.-atom tags)                              :constant]
   [(.-number tags)                            :constant]
   [(.-bool tags)                              :constant]
   [(.-null tags)                              :constant]
   [(.-meta tags)                              :type]
   ;; Markdown
   [(.-heading tags)                           :keyword]
   [(.-link tags)                              :function]
   [(.-url tags)                               :function]
   [(.-monospace tags)                         :string]
   [(.-quote tags)                             :comment]
   [(.-processingInstruction tags)             :tag]
   [(.-contentSeparator tags)                  :tag]
   ;; HTML, CSS, JSON and JavaScript
   [(.-tagName tags)                           :tag]
   [(.-attributeName tags)                     :type]
   [(.-attributeValue tags)                    :string]
   [(.-propertyName tags)                      :function]
   [(.-className tags)                         :type]
   [(.-labelName tags)                         :type]
   [(.-typeName tags)                          :type]
   [(.-unit tags)                              :constant]
   [(.-color tags)                             :constant]
   [(.-controlKeyword tags)                    :keyword]
   [(.-operatorKeyword tags)                   :keyword]
   [(.-moduleKeyword tags)                     :keyword]
   [(.function tags (.-variableName tags))     :function]
   [(.-documentMeta tags)                      :comment]])

(def token-styles
  "What a syntax token adds to its colour, by token: comments are italic."
  {:comment {:fontStyle "italic"}})

(def highlight-style
  "Syntax colours from the theme's syntax tokens, as a CodeMirror `HighlightStyle`.
  It is built from [[syntax-colours]] and [[token-styles]]. The editor uses it through
  [[highlighting]], and [[highlighted]] uses it for text that is not in the editor. Its CSS
  classes are added to the page when the editor mounts."
  (.define HighlightStyle
           (clj->js (for [[tag token] syntax-colours]
                      (merge {:tag tag :color (str "var(--x-color-syntax-" (name token) ")")}
                             (token-styles token))))))

(def highlighting
  "The editor extension that colours the syntax with [[highlight-style]]."
  (syntaxHighlighting highlight-style))

(def ^:private parsers
  "The parsers that [[highlighted]] reads text with, by language.
  They are clojure-mode's and Markdown's, with the style tags that [[highlight-style]]
  colours."
  {:clojure  (.-parser ^js (cm-clj/syntax))
   :markdown (.-parser ^js markdownLanguage)})

(def max-highlighted
  "How many answers of [[highlighted]] are kept, for each language, before they are dropped."
  500)

(def ^:private highlighted-answers
  "The answers of [[highlighted]] by language, each a `js/Map` from a text to its pieces.
  A text is a value, so its pieces never change. When a map holds [[max-highlighted]]
  answers, it is emptied and fills again with the texts shown."
  {:clojure (js/Map.) :markdown (js/Map.)})

(defn- highlight
  "The pieces of the text `text` in `language`, parsed now, see [[highlighted]]."
  [text language]
  (let [pieces #js []
        pos    (volatile! 0)
        plain  (fn [to] (when (< @pos to) (.push pieces [(subs text @pos to) nil])))]
    (highlightTree (.parse (get parsers language) text) highlight-style
                   (fn [from to cls]
                     (plain from)
                     (.push pieces [(subs text from to) cls])
                     (vreset! pos to)))
    (plain (count text))
    (vec pieces)))

(defn highlighted
  "The pieces of the text `text` in `language`, as `[piece class]` pairs that join to `text`.
  `language` is `:clojure` or `:markdown`, and `:clojure` when not given. `class` is the
  CSS class of [[highlight-style]] for the piece, or `nil` for plain text. The page asks
  this of the same texts on every render, so the answer for a text is kept, see
  [[highlighted-answers]]."
  ([text] (highlighted text :clojure))
  ([text language]
   (let [^js answers (get highlighted-answers language)]
     (or (.get answers text)
         (let [pieces (highlight text language)]
           (when (>= (.-size answers) max-highlighted) (.clear answers))
           (.set answers text pieces)
           pieces)))))

(def ^:private command-keys
  "Keys that CodeMirror's keymaps bind but the editor's commands own.
  On macOS `Ctrl-k` deletes to the line end, but it kills to the end of the form here.
  `Ctrl-Space` is the command that shows completions."
  #{"Ctrl-k" "Ctrl-Space"})

(defn- without-commands
  "The bindings in the keymap `km` whose keys are not in [[command-keys]]."
  [km]
  (.filter km (fn [^js b] (not (or (command-keys (.-key b)) (command-keys (.-mac b)))))))

(defn- bindings-with
  "The bindings of a text-editing layer whose Enter runs `enter` and Tab runs `tab`.
  They are a JS array, in the order they are tried. The keys of the completion popup come
  first: they act only while the popup is open, and otherwise let the key through. Then come Enter and Tab, and CodeMirror's standard keys
  and undo history."
  [enter tab]
  (.concat (without-commands completionKeymap)
           #js [#js {:key "Enter" :run enter}
                #js {:key "Tab" :run tab}]
           (without-commands standardKeymap)
           historyKeymap))

(def ^:private text-bindings
  "The bindings of the text-editing layer of a Clojure file, which indents through clojure-mode.
  Every layer binds the same keys, see [[bindings-with]]."
  (bindings-with commands/enter-and-indent commands/indent))

(def passes-through
  "Keys the text-editing layer binds that also reach the page when they do nothing here.
  Escape closes the completion popup only while it is open. Otherwise it reaches the page,
  which closes the palette or the find bar."
  #{"Escape"})

(defn text-layer-keys
  "Every key the text-editing layer binds, in CodeMirror's key syntax, on macOS when `mac?`.
  The editor's commands use none of them, except those in [[passes-through]], so each key
  has one source."
  [mac?]
  (mapcat (fn [^js b]
            (when-let [k (if mac? (or (.-mac b) (.-key b)) (.-key b))]
              ;; a binding with a `shift` command also binds the key with Shift
              (cond-> [k] (.-shift b) (conj (str "Shift-" k)))))
          (array-seq text-bindings)))

(def text-layer
  "The keys that edit text inside a Clojure file, see [[text-bindings]].
  clojure-mode's balanced-bracket keys come with its close-brackets extension. Editor
  commands, such as save or slurp, are matched by the page instead."
  (.of keymap text-bindings))

(def ^:private plain-layer
  "The keys that edit text in a file that is not Clojure.
  They are the keys of [[text-layer]], with CodeMirror's own indentation on Enter and Tab."
  (.of keymap (bindings-with insertNewlineAndIndent indentMore)))

(def ^:private comment-tokens
  "Tells CodeMirror's toggle comment that a Clojure line comment starts with `;;`."
  (.of (.-languageData EditorState) (fn [] #js [#js {:commentTokens #js {:line ";;"}}])))

(defonce ^{:doc "The function each `EditorView` asks for completions, by view; see [[mount!]].
  A `WeakMap`, so a view that is gone takes its entry with it."}
  completers
  (js/WeakMap.))

(def ^:private symbol-char
  "A regex class that matches one character a Clojure symbol may hold.
  That is anything but whitespace, brackets, quotes and the reader's macro characters."
  "[^\\s()\\[\\]{}\"'`,;@^~\\\\]")

(def ^:private symbol-before
  "The symbol characters before the cursor, the prefix that completions replace."
  (re-pattern (str symbol-char "+")))

(def ^:private symbol-only
  "Text made of symbol characters only, for which a completion list stays valid while typing."
  (re-pattern (str "^" symbol-char "*$")))

(def candidate-types
  "The CodeMirror completion type for each nREPL candidate type, which picks its icon."
  {"function" "function" "macro" "keyword" "special-form" "keyword" "var" "variable"
   "namespace" "namespace" "class" "class" "keyword" "constant" "method" "method"
   "static-method" "method" "field" "property" "static-field" "property"})

(defn completion-options
  "The CodeMirror completion options for nREPL's `candidates`, a list of `{:candidate :type :ns}`.
  Each shows its type as an icon and its namespace beside it."
  [candidates]
  (clj->js (for [{:keys [candidate type ns]} candidates]
             (cond-> {:label candidate :type (get candidate-types type "text")}
               ns (assoc :detail ns)))))

(defn- complete
  "The completion source of the editor, for the `CompletionContext` `ctx`.
  It asks the view's completer, see [[mount!]], with the symbol before the cursor. The
  completer returns a Promise of nREPL's candidates, or of `nil` when the file or the REPL
  gives none; then the words of the open file are offered, as they are with no symbol
  before the cursor."
  [^js ctx]
  (let [completer (some->> (.-view ctx) (.get completers))
        ^js word  (.matchBefore ctx symbol-before)]
    (if (and completer word)
      (.then (completer (.-text word))
             (fn [candidates]
               (if candidates
                 #js {:from (.-from word) :options (completion-options candidates) :validFor symbol-only}
                 (completeAnyWord ctx))))
      (completeAnyWord ctx))))

(defn- matches-between
  "The matches of `re` on the lines of `doc` from line `first-line` to `last-line`, as `[from to]`."
  [^js doc re first-line last-line]
  (for [n (range first-line (inc last-line))
        :let [^js line (.line doc n)]
        [from to] (search/line-ranges re (.-text line))]
    [(+ (.-from line) from) (+ (.-from line) to)]))

(defn- found-in
  "The query `q` with its pattern and its matches in `doc`, or `nil` when `q` is.
  Returns `{:query :pattern :matches}`. `:matches` holds `[from to]` positions in order,
  and `:pattern` is `nil` when the query finds nothing, see [[bare-edit.search/pattern]]."
  [q ^js doc]
  (when q
    (let [re (:pattern (search/pattern q))]
      {:query q :pattern re :matches (if re (vec (matches-between doc re 1 (.-lines doc))) [])})))

(def ^:private set-find
  "The `StateEffect` that gives an editor state the query of the find bar, or `nil`."
  (.define StateEffect))

(def ^:private find-field
  "The `StateField` that holds the find bar's query and its matches in the text, or `nil`.
  The value is that of [[found-in]]. A new query from [[set-find]], or a change to the
  text, finds the matches again, so they always belong to the state that holds them."
  (.define StateField
           #js {:create (fn [_] nil)
                :update (fn [value ^js tr]
                          (let [given (reduce (fn [v ^js e] (if (.is e set-find) [(.-value e)] v))
                                              nil (.-effects tr))]
                            (cond given                        (found-in (first given) (.-newDoc tr))
                                  (and value (.-docChanged tr)) (found-in (:query value) (.-newDoc tr))
                                  :else                        value)))}))

(defn find-of
  "The query of the find bar whose matches `editor-state` holds, or `nil`."
  [^js editor-state]
  (:query (.field editor-state find-field false)))

(defn find-effect
  "The effect that makes an editor state hold and mark the matches of `q`, a query, or none.
  `q` is a query of [[bare-edit.search/query?]]."
  [q]
  (.of set-find q))

(defn- matches-of
  "Every match of the query `q` in `editor-state`, as `[from to]` positions in order.
  They come from the state's find field when it holds `q`, and are found anew otherwise."
  [^js editor-state q]
  (let [held (.field editor-state find-field false)]
    (if (= q (:query held))
      (:matches held)
      (:matches (found-in q (.-doc editor-state))))))

(def ^:private match-mark
  "The look of a match of the find bar's query."
  (.mark Decoration #js {:class "cm-searchMatch"}))

(def ^:private selected-mark
  "The look of the match of the find bar's query that is selected."
  (.mark Decoration #js {:class "cm-searchMatch cm-searchMatch-selected"}))

(defn- match-decorations
  "The marks on the matches of the find bar's query in the part of `view` that shows."
  [^js view]
  (let [^js st  (.-state view)
        ^js vp  (.-viewport view)
        ^js sel (.. st -selection -main)
        shown   (filter (fn [[from to]] (and (<= (.-from vp) from) (<= to (.-to vp))))
                        (:matches (.field st find-field false)))]
    (if (empty? shown)
      (.-none Decoration)
      (let [builder (RangeSetBuilder.)]
        (doseq [[from to] shown]
          (.add builder from to (if (and (= from (.-from sel)) (= to (.-to sel))) selected-mark match-mark)))
        (.finish builder)))))

(def ^:private match-highlighter
  "The extension that marks the matches of the find bar's query, see [[match-decorations]]."
  (.define ViewPlugin
           (fn [view]
             (let [plugin #js {:decorations (match-decorations view)}]
               (set! (.-update plugin)
                     (fn [^js u]
                       (when (or (.-docChanged u) (.-viewportChanged u) (.-selectionSet u)
                                 (not (identical? (.field (.-startState u) find-field false)
                                                  (.field (.-state u) find-field false))))
                         (set! (.-decorations plugin) (match-decorations (.-view u))))))
               plugin))
           #js {:decorations (fn [^js plugin] (.-decorations plugin))}))

;; ── Suggestions ────────────────────────────────────────────────────────

(def ^:private set-suggestions
  "The `StateEffect` that gives an editor state the suggestions it shows, as data."
  (.define StateEffect))

(defn- map-mark
  "The suggestion mark `m` after the changes `changes`, so its range stays on its text.
  Text inserted at either end of a range stays outside it, and an empty range moves past
  text inserted where it is."
  [^js changes {:keys [from to] :as m}]
  (let [from' (.mapPos changes from 1)
        to' (.mapPos changes to (if (= from to) 1 -1))]
    (assoc m :from from' :to (max from' to'))))

(defn- widget
  "A CodeMirror widget whose DOM `build` makes, the same widget as another with `key`."
  [key build]
  (let [^js w (js/Object.create (.-prototype WidgetType))]
    (set! (.-key w) key)
    (set! (.-toDOM w) (fn [] (build)))
    (set! (.-eq w) (fn [^js other] (= key (.-key other))))
    w))

(defn- element
  "A new DOM element of `tag` with the class `cls`, the title `title` and the text `text`."
  [tag cls title text]
  (let [el (js/document.createElement tag)]
    (set! (.-className el) cls)
    (when title (set! (.-title el) title))
    (when text (set! (.-textContent el) text))
    el))

(defn- chip
  "The chip that names the suggestion mark `m` in the text, such as `#12` or `#12 stale`."
  [{:keys [id status why op]}]
  (element "span" "cm-sugg-chip" why
           (str "#" id (case status
                         :stale       (if (= :point op) " changed" " stale")
                         :conflicting " conflict"
                         ""))))

(defn- chip-widget
  "The decoration that shows the chip of the suggestion mark `m` at a position."
  [m]
  (.widget Decoration #js {:widget (widget [:chip m] #(chip m)) :side 1}))

(defn- new-text-widget
  "The decoration that shows the new text of the suggestion mark `m` as a block under its line.
  An add starts with its chip, and the cursor skips the block."
  [{:keys [op text] :as m}]
  (.widget Decoration
           #js {:block true :side 1
                :widget (widget [:new m]
                                (fn []
                                  (let [el (element "div" "cm-sugg-new" nil nil)]
                                    (when (= :add op) (.append el (chip m) " "))
                                    (.append el text)
                                    el)))}))

(def ^:private old-text-mark
  "The look of the text a pending suggestion replaces or deletes: struck through."
  (.mark Decoration #js {:class "cm-sugg-old"}))

(def ^:private faded-mark
  "The look of the text of a conflicting suggestion: faded, with a dashed outline."
  (.mark Decoration #js {:class "cm-sugg-faded"}))

(def ^:private point-mark
  "The look of the code a point of a review is about: underlined, the text left as it is."
  (.mark Decoration #js {:class "cm-sugg-point"}))

(def suggestion-parts
  "The pieces each suggestion draws in the text, by its status and operation.
  `:old` strikes through the text it replaces or deletes, `:point` underlines the code a
  point of a review is about, `:faded` fades its text with a
  dashed outline, `:chip` names it after its text, and `:block` shows its new text under
  the line its range ends on, with the chip at the start for an add. A stale suggestion
  has no range, so it draws only its chip. A status that is not here draws nothing."
  {[:pending :add]         [:block]
   [:pending :replace]     [:old :chip :block]
   [:pending :delete]      [:old :chip]
   [:conflicting :add]     [:chip]
   [:conflicting :replace] [:faded :chip]
   [:conflicting :delete]  [:faded :chip]
   [:stale :add]           [:chip]
   [:stale :replace]       [:chip]
   [:stale :delete]        [:chip]
   [:pending :point]       [:point :chip]
   [:stale :point]         [:chip]})

(defn- part-range
  "The CodeMirror range that draws the piece `part` of the suggestion mark `m` in `doc`.
  Returns `nil` for a piece that marks text when the mark covers none. See
  [[suggestion-parts]]."
  [^js doc {:keys [from to] :as m} part]
  (case part
    :old   (when (< from to) (.range old-text-mark from to))
    :faded (when (< from to) (.range faded-mark from to))
    :point (when (< from to) (.range point-mark from to))
    :chip  (.range (chip-widget m) to)
    :block (.range (new-text-widget m) (.-to (.lineAt doc to)))))

(defn- mark-ranges
  "The decorations of the suggestion mark `m` in `doc`, as CodeMirror ranges.
  They are the pieces [[suggestion-parts]] names for its status and operation."
  [^js doc {:keys [status op] :as m}]
  (keep #(part-range doc m %) (get suggestion-parts [status op])))

(defn- shown
  "The value of [[suggestions-field]] for the suggestion marks `marks` in `doc`.
  It is `{:marks :decorations}`, with the decorations of each mark that fits in `doc`."
  [marks ^js doc]
  {:marks marks
   :decorations (.set Decoration
                      (clj->js (mapcat #(mark-ranges doc %)
                                       (filter #(<= (:to %) (.-length doc)) marks)))
                      true)})

(def ^:private suggestions-field
  "The `StateField` that holds the suggestions an editor state shows, and their decorations.
  Its marks are those that [[set-suggestions]] gave last, mapped through each change of
  the text since, so their ranges stay on their text until the next ones come. The
  decorations are made from the marks, see [[shown]]. They are given to the editor
  directly, not through the view, since an add's block changes the height of the text."
  (.define StateField
           #js {:create  (fn [^js state] (shown [] (.-doc state)))
                :update  (fn [value ^js tr]
                           (let [given (reduce (fn [v ^js e] (if (.is e set-suggestions) [(.-value e)] v))
                                               nil (.-effects tr))
                                 doc (.. tr -state -doc)]
                             (cond given             (shown (first given) doc)
                                   (.-docChanged tr) (shown (mapv #(map-mark (.-changes tr) %) (:marks value)) doc)
                                   :else             value)))
                :provide (fn [field]
                           (.from (.-decorations EditorView) field (fn [value] (:decorations value))))}))

(defn suggestions-of
  "The suggestion marks `editor-state` shows, as the data [[suggestions-effect]] gave it."
  [^js editor-state]
  (:marks (.field editor-state suggestions-field false)))

(defn suggestions-effect
  "The effect that makes an editor state show the suggestion marks `marks`.
  Each is `{:id :op :text :status :from :to}`, with `:why` for one that is not pending,
  see [[bare-edit.assistant.session/marks]]."
  [marks]
  (.of set-suggestions marks))

(defn- select-match
  "The transaction that selects `match`, a `[from to]` pair, in `editor-state` and scrolls to it."
  [^js editor-state match]
  (let [[from to] match]
    (.update editor-state #js {:selection #js {:anchor from :head to} :scrollIntoView true})))

(defn next-match
  "The transaction that selects the next match of the query `q`, or `nil` when there is none.
  It is the first match after the selection of `editor-state`, or else the first in the
  text. `q` is a query of [[bare-edit.search/query?]]."
  [^js editor-state q]
  (let [ms   (matches-of editor-state q)
        ^js sel (.. editor-state -selection -main)
        here [(.-from sel) (.-to sel)]
        m    (or (some #(when (and (>= (first %) (.-to sel)) (not= % here)) %) ms)
                 (first ms))]
    (when m (select-match editor-state m))))

(defn previous-match
  "The transaction that selects the match of `q` before the selection, or `nil` for none.
  It is the last match before the selection of `editor-state`, or else the last in the
  text."
  [^js editor-state q]
  (let [ms (matches-of editor-state q)
        to (.. editor-state -selection -main -from)
        m  (or (last (filter #(<= (second %) to) ms)) (last ms))]
    (when m (select-match editor-state m))))

(defn- replacement-for
  "The text that `replacement` makes of `matched`, a match of the query `q` and its pattern `re`.
  For a regular expression, `$1` in `replacement` stands for the first group, and so on,
  as in JavaScript's `String.replace`."
  [{:keys [regexp]} ^js re replacement matched]
  (if regexp
    (.replace matched (js/RegExp. (.-source re) (str/replace (.-flags re) "g" "")) (str replacement))
    (str replacement)))

(defn replace-match
  "The transaction that replaces the selected match of `q` and selects the next, or `nil`.
  When the selection of `editor-state` is not a match, it selects the next match instead,
  see [[next-match]]. The match becomes `replacement`, see [[replacement-for]]."
  [^js editor-state q replacement]
  (let [re      (:pattern (search/pattern q))
        ^js sel (.. editor-state -selection -main)
        from    (.-from sel)
        to      (.-to sel)]
    (if (some #{[from to]} (matches-of editor-state q))
      (let [text   (replacement-for q re replacement (.sliceDoc editor-state from to))
            ^js tr (.update editor-state #js {:changes #js {:from from :to to :insert text}
                                             :selection #js {:anchor (+ from (count text))}})]
        ;; the next match is found in the text after the change, and the change is reused
        (if-let [^js nxt (next-match (.-state tr) q)]
          (.update editor-state #js {:changes (.-changes tr) :selection (.. nxt -state -selection)
                                     :scrollIntoView true})
          tr))
      (next-match editor-state q))))

(defn replace-all
  "The transaction that replaces every match of `q` in `editor-state` with `replacement`, or `nil`.
  It is `nil` when there are no matches. All the replacements are one change, so one undo
  takes them back."
  [^js editor-state q replacement]
  (let [re (:pattern (search/pattern q))
        ms (matches-of editor-state q)]
    (when (seq ms)
      (.update editor-state
               #js {:changes (clj->js (for [[from to] ms]
                                        {:from from :to to
                                         :insert (replacement-for q re replacement (.sliceDoc editor-state from to))}))}))))

(def find-commands
  "The find bar's commands on the text, by id.
  Each is a function from an `EditorState`, the query and the replacement to a
  `Transaction`, or `nil`. Only the replacing commands use the replacement."
  {:next-match     (fn [st q _] (next-match st q))
   :previous-match (fn [st q _] (previous-match st q))
   :replace-match  replace-match
   :replace-all    replace-all})

(defn run-find!
  "Runs the find command `id` of [[find-commands]] on the `EditorView` `view`.
  The command gets the query `q` and the text `replacement`."
  [^js view id q replacement]
  (some->> ((find-commands id) (.-state view) q replacement) (.dispatch view)))

(defn match-position
  "Where the selection of `editor-state` is among the matches of the query `q`.
  Returns `{:at :count}`: the index of the match the selection is exactly, or `nil` when
  it is none, and how many matches there are."
  [^js editor-state q]
  (let [ms      (matches-of editor-state q)
        ^js sel (.. editor-state -selection -main)
        here    [(.-from sel) (.-to sel)]]
    {:at    (first (keep-indexed (fn [i m] (when (= m here) i)) ms))
     :count (count ms)}))

(defn selected-text
  "The selected text of `editor-state` when it is on one line, or `nil`."
  [^js editor-state]
  (let [^js sel (.. editor-state -selection -main)
        text    (.sliceDoc editor-state (.-from sel) (.-to sel))]
    (when (and (seq text) (not (str/includes? text "\n")))
      text)))

(def extensions
  "The extensions every editor state gets, whatever its language.
  These are line numbers, soft wrapping of long lines, the undo history, several
  selections drawn by CodeMirror, CodeMirror's bracket matching, the find bar's query and
  its marks (see [[match-highlighter]]),
  completion (see [[complete]]), [[highlighting]] and [[theme]].
  CodeMirror's bracket matching replaces clojure-mode's, which crashes on current
  CodeMirror versions."
  #js [(lineNumbers)
       (.-lineWrapping EditorView)
       (history)
       (.of (.-allowMultipleSelections EditorState) true)
       (drawSelection)
       (bracketMatching)
       find-field
       match-highlighter
       suggestions-field
       (autocompletion #js {:override #js [complete] :defaultKeymap false})
       highlighting
       theme])

(defn- standard-editing
  "The extensions of a language that is not Clojure, from `language`, its own extension.
  They are `language` with [[plain-layer]] and CodeMirror's close brackets."
  [language]
  #js [plain-layer language (closeBrackets)])

(def language-extensions
  "The extensions of each language, see [[bare-edit.model/language-of]].
  Clojure gets [[text-layer]], clojure-mode's syntax, close brackets and selection
  history. Nothing reformats while typing; a structural command tidies the lines it
  changed, see [[edit]]. Markdown gets its syntax, which continues a list on Enter, and
  CodeMirror's close brackets, as HTML, CSS, JSON and JavaScript do. HTML colours its
  `<style>` and `<script>` blocks as CSS and JavaScript, and JavaScript allows JSX. Plain
  text gets the keys alone."
  {:clojure    #js [text-layer
                    (cm-clj/syntax)
                    comment-tokens
                    (close-brackets/extension)
                    (sel-history/extension)]
   :markdown   (standard-editing (markdown))
   :html       (standard-editing (html))
   :css        (standard-editing (css))
   :json       (standard-editing (json))
   :javascript (standard-editing (javascript #js {:jsx true}))
   :text       #js [plain-layer]})

(def ^:private language-slot
  "The `Compartment` that holds a state's [[language-extensions]], so they can be swapped."
  (Compartment.))

(defn new-state
  "A new `EditorState` holding `text` in `language`, with an empty undo history.
  `language` is a key of [[language-extensions]], `:clojure` when not given."
  ([text] (new-state text :clojure))
  ([text language]
   (.create EditorState #js {:doc text
                             :extensions #js [extensions
                                              (.of language-slot (get language-extensions language))]})))

(defn with-language
  "The `editor-state` in `language`, a key of [[language-extensions]].
  Its text, selection and undo history stay as they are."
  [^js editor-state language]
  (.-state (.update editor-state
                    #js {:effects (.reconfigure language-slot (get language-extensions language))})))

(defn text
  "The text of `editor-state`, as a string."
  [^js editor-state]
  (.toString (.-doc editor-state)))

(def ^:private same-text-answers
  "The last answer of [[same-text?]] for each editor state, as `#js [text answer]`.
  A state is a value, so the answer for it and a text never changes. The map lets go of a
  state once nothing else holds it."
  (js/WeakMap.))

(defn same-text?
  "Whether the document of `editor-state` is the string `text`.
  The lengths are compared first, so a text of another length costs nothing, and the answer
  is kept per state, so asking again about a state that did not change costs nothing."
  [^js editor-state text]
  (let [kept (.get same-text-answers editor-state)]
    (if (and kept (identical? (aget kept 0) text))
      (aget kept 1)
      (let [doc    (.-doc editor-state)
            answer (and (== (.-length doc) (count text)) (= (.toString doc) text))]
        (.set same-text-answers editor-state #js [text answer])
        answer))))

(defn cursor-position
  "The line and column of the cursor in `editor-state`, as `[line column]`, both from 1."
  [^js editor-state]
  (let [head (.. editor-state -selection -main -head)
        line (.lineAt (.-doc editor-state) head)]
    [(.-number line) (inc (- head (.-from line)))]))

(defn- form-between
  "The text of `state` from `from` to `to`, as `{:code :line}` with the line it starts on.
  Returns `nil` when the text is blank."
  [^js state from to]
  (let [code (.sliceDoc state from to)]
    (when-not (str/blank? code)
      {:code code :line (.-number (.lineAt (.-doc state) from))})))

(defn form-at
  "The form at the cursor in `state`, as `{:code :line}`, or `nil` when there is none.
  It is the selection when there is one. Otherwise it is the form that ends at the cursor,
  or else the innermost form around it, as clojure-mode decides."
  [^js state]
  (when-let [^js r (eval-region/cursor-range state)]
    (form-between state (.-from r) (.-to r))))

(defn- children
  "The child nodes of the syntax node `node`, in order."
  [^js node]
  (take-while some? (iterate #(.-nextSibling ^js %) (.-firstChild node))))

(def ^:private not-forms
  "The names of the syntax nodes in a list that are not forms of it.
  They are its brackets, its operator, line comments and discarded forms, `#_`."
  #{"(" ")" "Operator" "LineComment" "Discard"})

(defn- rich-comment?
  "Whether the syntax node `node` of `state` is a rich comment.
  A rich comment is a list whose operator is the symbol `comment`."
  [^js state ^js node]
  (let [^js operator (second (children node))]
    (and (= "List" (.-name node))
         (some? operator)
         (= "Operator" (.-name operator))
         (= "comment" (.sliceDoc state (.-from operator) (.-to operator))))))

(defn- inside-comment?
  "Whether `pos` is inside the rich comment `node`.
  Inside means past the `comment` symbol and before the closing bracket."
  [^js node pos]
  (let [kids  (children node)
        ^js operator (second kids)
        ^js close    (last kids)]
    (and (> pos (.-to operator))
         (or (not= ")" (.-name close)) (< pos (.-to close))))))

(defn- form-in-comment
  "The form among the children of the rich comment `node` that holds `pos`, or `nil`."
  [^js node pos]
  (some #(when (and (not (not-forms (.-name ^js %))) (<= (.-from ^js %) pos (.-to ^js %))) %)
        (children node)))

(defn top-level-form-at
  "The top-level form at the cursor in `state`, as `{:code :line}`, or `nil` between forms.
  In a rich comment, `(comment ...)`, it is the form inside it that holds the cursor, so its
  forms are evaluated one by one, and `nil` between them. On the `comment` symbol or the
  brackets it is the whole comment."
  [^js state]
  (when-let [^js node (eval-region/top-level-node state)]
    (let [pos (.. state -selection -main -head)]
      (if (and (rich-comment? state node) (inside-comment? node pos))
        (when-let [^js form (form-in-comment node pos)]
          (form-between state (.-from form) (.-to form)))
        (form-between state (.-from node) (.-to node))))))

(defn symbol-at
  "The symbol at the cursor in `state`, or just before it, as a string, or `nil`."
  [^js state]
  (let [pos (.. state -selection -main -head)]
    (some (fn [side]
            (let [^js node (.resolveInner (syntaxTree state) pos side)]
              (when (= "Symbol" (.-name node))
                (.sliceDoc state (.-from node) (.-to node)))))
          [-1 1])))

(defn with-selection
  "Returns `editor-state` with the range `from` to `to` selected, its text unchanged."
  [^js editor-state from to]
  (.-state (.update editor-state #js {:selection #js {:anchor from :head to}})))

(declare top-form-range)

(defn scope-of
  "What a question about the range `from` to `to` of `state` is about, as `{:from :to :text :form}`.
  It is that range when it holds text, else the top-level form at `from`, else the place
  `from` between forms, with no text. `:form` is the text of the top-level form that holds
  the start, which names what the scope is about, or `nil` between forms. It reads only
  the text, not the selection, see [[scope-at]]."
  [^js state from to]
  (let [[tf tt :as top] (top-form-range state from)
        form (when top (.sliceDoc state tf tt))]
    (cond
      (< from to) {:from from :to to :text (.sliceDoc state from to) :form form}
      top         {:from tf :to tt :text form :form form}
      :else       {:from from :to from :text "" :form nil})))

(defn scope-at
  "What a question about code is about in `state`, from its selection, see [[scope-of]].
  It is the selection when there is one, else the top-level form at the cursor, else the
  cursor's place between forms."
  [^js state]
  (let [sel (.. state -selection -main)]
    (scope-of state (.-from sel) (.-to sel))))

(defn- changed-range
  "The part of the string `old` that differs from the string `new`.
  Returns `{:from :to :insert}`, found by skipping the start and the end the two share."
  [old new]
  (let [n      (min (count old) (count new))
        start  (loop [i 0] (if (and (< i n) (= (.charAt old i) (.charAt new i))) (recur (inc i)) i))
        end    (loop [i 0] (if (and (< i (- n start))
                                    (= (.charAt old (- (count old) i 1)) (.charAt new (- (count new) i 1))))
                             (recur (inc i)) i))]
    {:from start :to (- (count old) end) :insert (subs new start (- (count new) end))}))

(defn replaced
  "Returns `editor-state` with its text replaced by `new-text`, as one undoable change.
  Only the part that differs is replaced, so the cursor stays where the text around it is
  unchanged. Undo goes back to the text from before, so a reload from disk can be undone."
  [^js editor-state new-text]
  (let [old (text editor-state)]
    (if (= old new-text)
      editor-state
      (.-state (.update editor-state #js {:changes (clj->js (changed-range old new-text))})))))

(defn with-edits
  "Returns `editor-state` with `edits` made, as one undoable change.
  Each edit is `[from to inserted]`, all in the coordinates of the text before the change,
  in order and not overlapping."
  [^js editor-state edits]
  (.-state (.update editor-state #js {:changes (clj->js (for [[from to inserted] edits]
                                                          {:from from :to to :insert inserted}))})))

(defn- top-form-range
  "The `[from to]` of the top-level form at `pos` in `state`, or `nil` between forms."
  [^js state pos]
  (some (fn [side]
          (loop [^js node (.resolveInner (syntaxTree state) pos side)]
            (cond (nil? node) nil
                  (nil? (.-parent node)) nil
                  (nil? (.. node -parent -parent)) [(.-from node) (.-to node)]
                  :else (recur (.-parent node)))))
        [-1 1]))

(defn- format-lines
  "The transaction that formats the lines of `state` from position `from` to `to`."
  [^js state from to]
  (let [doc     (.-doc state)
        context (formatting/make-indent-context state)
        changes (reduce (fn [changes n]
                          (let [^js line (.line doc n)]
                            (formatting/format-line state context (.-from line) (.-text line) n changes true)))
                        #js []
                        (range (.-number (.lineAt doc from)) (inc (.-number (.lineAt doc to)))))]
    (.update state #js {:changes changes})))

(defn- reindent
  "The transaction that reindents the selection, or the form at the cursor, in `state`.
  Without a selection it reindents the top-level form at the cursor, and returns `nil`
  when the cursor is between forms."
  [^js state]
  (let [^js main (.. state -selection -main)]
    (if (.-empty main)
      (when-let [[from to] (top-form-range state (.-head main))]
        (format-lines state from to))
      (format-lines state (.-from main) (.-to main)))))

(defn- state-command
  "The transaction that CodeMirror's state command `command` makes on `state`, or `nil`."
  [command ^js state]
  (let [made (volatile! nil)]
    (command #js {:state state :dispatch #(vreset! made %)})
    @made))

(defn several-selections?
  "Whether `state` has more than one selection, as select next occurrence makes."
  [^js state]
  (> (.. state -selection -ranges -length) 1))

(def edits
  "The editor commands that change the text or the selection, by command id.
  Each is a function from an `EditorState` to a `Transaction`, or `nil`. A transaction may
  change nothing, when the command does not apply at the cursor. Each is pure except
  `:kill`, which also copies the killed text to the clipboard. `:select-next-occurrence`
  selects the word at the cursor, and then adds the next occurrence of the selection as
  another selection. `:single-selection` keeps only the main selection, which Escape runs
  when there are several, see [[several-selections?]]."
  {:slurp-forward    (commands/slurp 1)
   :slurp-backward   (commands/slurp -1)
   :barf-forward     (commands/barf 1)
   :barf-backward    (commands/barf -1)
   :unwrap           commands/unwrap*
   :kill             commands/kill*
   :expand-selection sel-history/selection-grow*
   :shrink-selection sel-history/selection-return*
   :reindent         reindent
   :select-next-occurrence (partial state-command selectNextOccurrence)
   :single-selection (fn [^js state] (.update state #js {:selection (.asSingle (.-selection state))}))})

(defn edit
  "The transaction that runs the command `id` of [[edits]] on `state`, or `nil`.
  It is `nil` too when the command changes neither the text nor the selection. The lines
  the command changed are tidied by clojure-mode's formatter, and no others."
  [^js state id]
  (when-let [^js tr (when-let [f (edits id)] (f state))]
    (when-not (and (.. tr -changes -empty)
                   (.eq (.-selection state) (.. tr -state -selection)))
      (formatting/format-transaction tr))))

(def view-commands
  "The editor commands that need the view, by command id.
  These are toggle comment and show completions. Each takes the `EditorView`."
  {:toggle-comment   toggleComment
   :show-completions startCompletion})

(defn command?
  "Whether `id` is an editor command, in [[edits]] or [[view-commands]]."
  [id]
  (or (contains? edits id) (contains? view-commands id)))

(defn run-command!
  "Runs the editor command `id` on the `EditorView` `view`."
  [^js view id]
  (if-let [f (view-commands id)]
    (f view)
    (some->> (edit (.-state view) id) (.dispatch view))))

(defn mount!
  "Creates and returns the `EditorView` inside the element `parent`.
  After each update, which may hold several transactions, it calls `on-state` with the
  `EditorState` the first one started from and the new one, so the buffer holding the
  first can store the second. `completer` is a function from a prefix to a Promise of
  candidates or `nil`, which [[complete]] asks. The view uses
  `root: document`, because CodeMirror would otherwise put its styles in the shadow root of
  the BareDOM slot that `parent` sits in, where they do not reach it."
  [parent on-state completer]
  (let [view (EditorView. #js {:parent parent
                               :root js/document
                               :state (new-state "")
                               :dispatchTransactions (fn [^js trs ^js view]
                                                       (let [^js first-tr (aget trs 0)
                                                             start (.-startState first-tr)]
                                                         (.update view trs)
                                                         (on-state start (.-state view))))})]
    (.set completers view completer)
    view))
