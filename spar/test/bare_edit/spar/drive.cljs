(ns bare-edit.spar.drive
  "Runs BareSpar's step with plain values, for tests, with no editor.
  Between two events, the effects that change what the next one sees are applied to the view,
  see [[next-view]]."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.steps :as steps]
            [clojure.string :as str]))

(defn- extension
  [path]
  (second (re-find #"\.([^./]+)$" path)))

(defn- forms-of
  "The ranges `[from to]` of the top-level forms of the Clojure text `text`.
  It reads brackets, strings and comments, which is enough for the code these tests use."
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
  Its language and REPL follow its extension, and a Clojure file has its form ranges."
  [path text]
  (let [ext (extension path)
        language (case ext "md" :markdown ("clj" "cljs" "cljc" "edn") :clojure :text)]
    {:text     text
     :language language
     :repl     (case ext "clj" :clj "cljs" :cljs nil)
     :forms    (if (= :clojure language) (forms-of text) [])}))

(defn view
  "A view of the editor from `:open`, `{path text-or-file}`, and `:active`, `[path from to]`.
  `:paths` are the open ones unless given, the server is connected unless `:connected?` is
  `false`, and `:last-evaluation` is none unless given."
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
  [v path text]
  (-> v
      (assoc-in [:open path] (file path text))
      (update :paths #(vec (distinct (conj (vec %) path))))
      (assoc :active {:path path :selection [0 0]})))

(defn next-view
  "The view `v` after the effects `fx`, as the editor shows it to the next event.
  Only a file that is open is edited, selected or opened."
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
  "The context `ctx` after BareSpar observes the files, as changed `by`, with its effects kept."
  [ctx by]
  (let [done (steps/step (assoc ctx :fx []) [:spar/observe by])]
    (update done :fx #(into (:fx ctx) %))))

(defn run
  "The context after `events`, run in turn from the context `ctx`.
  Each event sees the view the effects before it made, and BareSpar observes after each, as
  after an event in BareEdit. The result holds the effects of the last event."
  [ctx & events]
  (reduce (fn [c e]
            (let [done (steps/step (assoc c :fx []) e)]
              (observed (assoc done :view (next-view (:view c) (:fx done))) :disk)))
          ctx
          events))

(defn edited
  "The context `ctx` after the first `from` in the file `path` is replaced by `to`.
  The edit is made `by` `:developer`, the default, or `:disk`. It throws when the file does
  not hold `from`."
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
  "The context `ctx` after the file `path`, holding `text`, opens and is active.
  It throws when the file is open already."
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
  "The requests among the effects of `ctx`, each with its `:op` and the keys kept for its reply."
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
  It used [[reply-usage]], sent [[reply-sent]], and its answer holds `provider-data` when given."
  ([req value] (ended req value nil))
  ([req value provider-data]
   (reply-to req :ok {:value value :asked {:role :user :texts []}
                      :answered (cond-> {:role :assistant :text "{}"}
                                  provider-data (assoc :provider-data provider-data))
                      :usage reply-usage :stop-reason :end :sent reply-sent})))

(defn talked
  "The context after the message `text` from `ctx`, and a reply with `value` to its call.
  Its answer holds `provider-data` when given. It throws when the message sends no call."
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
