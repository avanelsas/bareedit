(ns bare-edit.spar.drive
  "Runs BareSpar's step with plain values, for tests, with no editor.
  A test gives a view as BareEdit would make it, see [[view]], runs events in turn, see
  [[run]], and answers the requests it finds among the effects, see [[request-of]] and
  [[reply-to]]. Between two events, the effects that change what the next event sees are
  applied to the view, as a small editor of data would, see [[next-view]]. What the
  developer does in the editor is a change of the view, see [[edited]], [[at]],
  [[opened]] and [[renamed]]."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.steps :as steps]
            [clojure.string :as str]))

(defn- extension
  "The extension of `path`, after its last dot, or `nil`."
  [path]
  (second (re-find #"\.([^./]+)$" path)))

(defn- forms-of
  "The ranges `[from to]` of the top-level forms of the Clojure text `text`.
  It follows brackets, strings and comments, which is enough for the code these tests
  use, though not for every form a reader takes."
  [text]
  (loop [i 0 depth 0 from nil in-str? false acc []]
    (if (>= i (count text))
      acc
      (let [c (nth text i)]
        (cond
          in-str?           (case c
                              "\\" (recur (+ i 2) depth from true acc)
                              "\"" (recur (inc i) depth from false acc)
                              (recur (inc i) depth from true acc))
          (= c ";")         (recur (or (str/index-of text "\n" i) (count text)) depth from false acc)
          (= c "\"")        (recur (inc i) depth from true acc)
          (#{"(" "[" "{"} c) (recur (inc i) (inc depth) (if (zero? depth) i from) false acc)
          (#{")" "]" "}"} c) (if (= 1 depth)
                              (recur (inc i) 0 nil false (conj acc [from (inc i)]))
                              (recur (inc i) (dec depth) from false acc))
          :else             (recur (inc i) depth from false acc))))))

(defn file
  "The open file `path` holding `text`, as a view has it.
  Its language and REPL follow its extension, as BareEdit's own rules do for the files
  these tests use: `.md` is Markdown, `.clj` Clojure on the Clojure REPL, `.cljs`
  Clojure on the ClojureScript REPL, and any other plain text. A Clojure file has the
  ranges of its top-level forms, as the editor finds them."
  [path text]
  (let [ext (extension path)
        language (case ext "md" :markdown ("clj" "cljs" "cljc" "edn") :clojure :text)]
    {:text     text
     :language language
     :repl     (case ext "clj" :clj "cljs" :cljs nil)
     :forms    (if (= :clojure language) (forms-of text) [])}))

(defn view
  "A view of the editor, from `:open`, `{path text-or-file}`, and `:active`, `[path from to]`.
  A text in `:open` is made a file, see [[file]]. `:paths` are the project's paths, the
  open ones when not given. The server is connected unless `:connected?` is `false`.
  `:last-evaluation` is the latest evaluation that ended, or none."
  [{:keys [open active paths connected? last-evaluation]}]
  {:open            (into {} (for [[path v] open] [path (if (string? v) (file path v) v)]))
   :active          (when-let [[path from to] active] {:path path :selection [from (or to from)]})
   :paths           (or paths (vec (keys open)))
   :connected?      (not (false? connected?))
   :last-evaluation last-evaluation})

(def settled
  "BareSpar's value once the server's settings arrived, with no session."
  {:settings fixtures/settings})

(defn context
  "The context of a step: BareSpar's value `spar`, the view `v` and no effects."
  ([v] (context settled v))
  ([spar v] {:spar spar :view v :fx []}))

(defn- opening
  "The view `v` with the file `path` holding `text` open in a tab, active, and in the project."
  [v path text]
  (-> v
      (assoc-in [:open path] (file path text))
      (update :paths #(vec (distinct (conj (vec %) path))))
      (assoc :active {:path path :selection [0 0]})))

(defn next-view
  "The view `v` after the effects `fx`, as the editor would show it to the next event.
  A document made is open and active. A file opened or selected is made active, and an
  edit is made in its file's text, only when the file is open: the editor does nothing
  with an edit or a selection otherwise, and opens a closed file from disk, which this
  view has not got. Any other effect leaves the view as it is."
  [v fx]
  (reduce (fn [v [kind & more]]
            (case kind
              :create-document (let [[path _ text] more]
                                 (opening v path text))
              :edit            (let [[path edits] more]
                                 (if-let [{:keys [text]} (get-in v [:open path])]
                                   (assoc-in v [:open path] (file path (anchors/apply-edits text edits)))
                                   v))
              :open            (let [[path] more]
                                 (cond-> v
                                   (get-in v [:open path]) (assoc :active {:path path :selection [0 0]})))
              :select          (let [[path from to] more]
                                 (cond-> v
                                   (get-in v [:open path]) (assoc :active {:path path :selection [from to]})))
              v))
          v
          fx))

(defn- observed
  "The context `ctx` after BareSpar observes the files it watches, as made `by`.
  Its effects are kept, and the observation's added."
  [ctx by]
  (let [done (steps/step (assoc ctx :fx []) [:spar/observe by])]
    (update done :fx #(into (:fx ctx) %))))

(defn run
  "The context after `events`, run in turn from the context `ctx`.
  Each event starts with no effects, as BareEdit gives it, and the view the next event
  sees is the one the effects made, see [[next-view]]. After each event BareSpar
  observes the files it watches, as BareEdit has it do after every event but an edit in
  the editor, see [[edited]]. The result holds the effects of the last event."
  [ctx & events]
  (reduce (fn [c e]
            (let [done (steps/step (assoc c :fx []) e)]
              (observed (assoc done :view (next-view (:view c) (:fx done))) :disk)))
          ctx
          events))

(defn edited
  "The context `ctx` after the first `from` in the file `path` is replaced by `to`.
  The edit is made `by` the developer, as typing in the editor, or by the disk, and
  BareSpar observes it as made by them, as it observes after an edit in BareEdit. It
  throws when the file does not hold `from`, so a test never goes on without its edit."
  ([ctx path from to] (edited ctx path from to :developer))
  ([ctx path from to by]
   (let [text (get-in ctx [:view :open path :text])]
     (when-not (and text (str/includes? text from))
       (throw (ex-info (str path " does not hold " (pr-str from) ".") {:path path :from from})))
     (-> ctx
         (assoc-in [:view :open path] (file path (str/replace-first text from to)))
         (assoc :fx [])
         (observed by)))))

(defn at
  "The context `ctx` with the cursor at the start of the first `marker` in the active file.
  It throws when the file does not hold `marker`."
  [ctx marker]
  (let [path (get-in ctx [:view :active :path])
        pos (some-> (get-in ctx [:view :open path :text]) (str/index-of marker))]
    (when-not pos
      (throw (ex-info (str path " does not hold " (pr-str marker) ".") {:path path :marker marker})))
    (assoc-in ctx [:view :active] {:path path :selection [pos pos]})))

(defn opened
  "The context `ctx` after the file `path`, holding `text`, opens in a tab and is active.
  BareSpar observes the files it watches then, as after any event in BareEdit. It throws
  when the file is open already."
  [ctx path text]
  (when (get-in ctx [:view :open path])
    (throw (ex-info (str path " is open already.") {:path path})))
  (-> ctx
      (update :view opening path text)
      (assoc :fx [])
      (observed :disk)))

(defn renamed
  "The context `ctx` after the file `from` is renamed `to`, as BareEdit tells BareSpar."
  [ctx from to]
  (let [rename #(if (= from %) to %)]
    (-> ctx
        (update :view (fn [v] (-> v
                                  (update :open #(into {} (for [[p f] %] [(rename p) f])))
                                  (update :paths (partial mapv rename))
                                  (cond-> (:active v) (update-in [:active :path] rename)))))
        (run [:spar/renamed from to]))))

(defn requests
  "The requests among the effects of `ctx`, as BareEdit keeps them for their replies.
  Each is the request's keys, with `:op` and the keys it keeps, which are never sent."
  [ctx]
  (for [[kind op args keep] (:fx ctx) :when (= :send kind)]
    (merge (assoc args :op op) keep)))

(defn request-of
  "The latest request for the operation `op` among the effects of `ctx`, or `nil`."
  [ctx op]
  (last (filter #(= op (:op %)) (requests ctx))))

(defn reply-to
  "The event that answers the request `req` with `status` and the reply keys `extra`."
  [req status extra]
  [:spar/reply req (assoc extra :status status)])

(defn event
  "The event of the server's event `kind` for the call `call`, holding `extra`."
  [call kind extra]
  [:spar/event (assoc extra :event kind :call call)])

(def reply-usage
  "The tokens each reply of [[ended]] used."
  {:input 4 :output 10})

(def reply-sent
  "The request each reply of [[ended]] says was sent, as the provider got it."
  {:model "m"})

(defn ended
  "The event that ends the call of the request `req` well, with the reply's value `value`.
  It used [[reply-usage]] and sent [[reply-sent]]. The answer holds the provider's own
  data `provider-data` when given, as a reply with thinking does."
  ([req value] (ended req value nil))
  ([req value provider-data]
   (reply-to req :ok {:value value :asked {:role :user :texts []}
                      :answered (cond-> {:role :assistant :text "{}"}
                                  provider-data (assoc :provider-data provider-data))
                      :usage reply-usage :stop-reason :end :sent reply-sent})))

(defn talked
  "The context after the message `text` from `ctx`, and a reply with `value` to its call.
  The reply's move and text arrive as events first, and its suggestion too when it has one.
  Its answer holds the provider's own data `provider-data` when given, see [[ended]]. It
  throws when the message sends no call, as when it waits for a reply that runs."
  ([ctx text value] (talked ctx text value nil))
  ([ctx text value provider-data]
   (let [c (run ctx [:spar/send text])
         req (or (request-of c :spar/call)
                 (throw (ex-info (str "The message " (pr-str text) " sent no call.") {:notes (get-in c [:spar :session :notes])})))
         call (:call req)]
     (apply run c
            (concat [(event call :spar/move {:move (or (:move value) "ask")})
                     (event call :spar/text {:text (str (:text value))})]
                    (when-let [sugg (:suggestion value)]
                      [(event call :spar/suggestion-follows {})
                       (event call :spar/suggestion {:suggestion sugg})])
                    [(ended req value provider-data)])))))

(defn session
  "The session in the context `ctx`, or `nil`."
  [ctx]
  (get-in ctx [:spar :session]))

(defn notes
  "The kinds of the notes of the session in the context `ctx`."
  [ctx]
  (mapv :kind (:notes (session ctx))))

(defn last-note
  "The latest note of the session in the context `ctx`, without its `:t`."
  [ctx]
  (dissoc (last (:notes (session ctx))) :t))

(defn effects-of
  "The effects of the kind `kind` among the effects of `ctx`."
  [ctx kind]
  (filter #(= kind (first %)) (:fx ctx)))

(defn text-of
  "The text of the file `path` in the view of the context `ctx`."
  [ctx path]
  (get-in ctx [:view :open path :text]))

(defn includes?
  "Whether the text of the file `path` in the view of `ctx` holds `s`."
  [ctx path s]
  (str/includes? (str (text-of ctx path)) s))
