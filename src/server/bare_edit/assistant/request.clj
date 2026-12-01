(ns bare-edit.assistant.request
  "Building a request to the model from a recipe and the parts of a call, as pure functions.
  What a call holds is data in `resources/assistant/`: the recipes, the reply schemas, the
  wording of each part, and the system prompts. A recipe is found by the assistant, then
  the role of the call. One builder makes every request. It never branches on a
  kind or a role, so a new kind of call is a new recipe, not new code."
  (:require [bare-edit.assistant.lenses :as lenses]
            [bare-edit.assistant.principles :as principles]
            [bare-edit.assistant.threads :as threads]
            [bare-edit.assistants :as assistants]
            [bare-edit.documents :as documents]
            [bare-edit.plan :as plan]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(defn- resource-text
  "The text of the file `name` in `resources/assistant/`."
  [name]
  (slurp (io/resource (str "assistant/" name))))

(defn load-data
  "The data that requests are built from: `{:recipes :schemas :parts :prompts}`.
  `:recipes` is keyed by the assistant, then the role of the call. `:prompts` maps
  each file a recipe's prompt is made of to its text, and each lens's prompt, see
  [[bare-edit.assistant.lenses/lenses]]."
  []
  (let [recipes (edn/read-string (resource-text "recipes.edn"))]
    {:recipes recipes
     :schemas (edn/read-string (resource-text "schemas.edn"))
     :parts   (edn/read-string (resource-text "parts.edn"))
     :prompts (into {} (for [file (concat (for [by-role (vals recipes)
                                                {:keys [prompt]} (vals by-role)
                                                file prompt
                                                :when (string? file)]
                                            file)
                                          (map :prompt lenses/lenses))]
                         [file (resource-text file)]))}))

(defn prompt-text
  "The system prompt of a call of `recipe` with `parts`, before its markers are filled in.
  It is made of the entries of the recipe's `:prompt`, in order, each trimmed, joined by a
  blank line. A file name gives that file's text from `prompts`. `:ref/lens` gives the
  prompt of the lens the `:lens` part names, see [[bare-edit.assistant.lenses/lenses]].
  `:ref/principles` gives the design principles at the stage `stage`, see
  [[bare-edit.assistant.principles/block]]."
  [recipe parts stage prompts]
  (str/join "\n\n" (for [entry (:prompt recipe)]
                      (str/trim (cond (= :ref/principles entry) (principles/block stage)
                                      (= :ref/lens entry) (get prompts (:prompt (lenses/lens (keyword (:lens parts)))))
                                      :else (get prompts entry))))))

(defn schema
  "The reply schema named `schema-name` in `schemas`, for the call `call`.
  `call` holds the `:kind` of document, the `:stage` of the work and the `:lens` of a
  review of code, each when the call has one. Every reference is filled in:
  `:ref/headings` becomes the section headings of the kind's template, `:ref/checks` its
  readiness checks, `:ref/labels` the names a point of a review at the stage may give, see
  [[bare-edit.assistant.principles/labels]], `:ref/principles` the names of the design
  principles, see [[bare-edit.assistant.principles/names]], `:ref/whys` the names of the entries of the
  lens, see [[bare-edit.assistant.lenses/names]], and any other `:ref/name` the schema of
  that name."
  [schemas schema-name {:keys [kind stage lens] :as call}]
  (walk/prewalk (fn [x]
                  (cond
                    (= x :ref/headings) (documents/headings kind)
                    (= x :ref/checks) (documents/checks kind)
                    (= x :ref/labels) (principles/labels stage)
                    (= x :ref/principles) (principles/names)
                    (= x :ref/whys) (lenses/names lens)
                    (and (keyword? x) (= "ref" (namespace x))) (schema schemas (keyword (name x)) call)
                    :else x))
                (get schemas schema-name)))

(defn schema-name
  "The name of the reply schema for a call of `recipe` with `parts`.
  It is the recipe's `:schema`, unless its `:schema-by` names another for the value of a
  part, as `{:part :level :schemas {\"Code\" :coding-code-reply}}`."
  [recipe parts]
  (let [{:keys [part schemas]} (:schema-by recipe)]
    (or (get schemas (get parts part)) (:schema recipe))))

(defn system-prompt
  "The system prompt `text` for the call `call`, its markers filled in.
  `call` is as for [[schema]]. `{{SECTIONS}}` becomes the kind's sections, see
  [[bare-edit.documents/sections-text]], `{{CHECKS}}` its readiness checks, see
  [[bare-edit.documents/checks-text]], `{{PRACTICES}}` the practices of the stage, see
  [[bare-edit.assistant.principles/practices-text]], `{{LEVELS}}` the levels of a coding
  chat, see [[bare-edit.assistant.threads/levels-text]], `{{STEP}}` how a plan's step is
  written, see [[bare-edit.plan/example-step]], `{{STATUSES}}` the statuses a step can have,
  and `{{ASKS}}` the entries of the lens that its prompt lists, see
  [[bare-edit.assistant.lenses/asks-text]]."
  [text {:keys [kind stage lens]}]
  (-> text
      (str/replace "{{SECTIONS}}" (documents/sections-text kind))
      (str/replace "{{CHECKS}}" (documents/checks-text kind))
      (str/replace "{{PRACTICES}}" (principles/practices-text stage))
      (str/replace "{{LEVELS}}" (threads/levels-text))
      (str/replace "{{STEP}}" (plan/step-text plan/example-step))
      (str/replace "{{STATUSES}}" (plan/statuses-text))
      (str/replace "{{ASKS}}" (if lens (lenses/asks-text lens) ""))))

(defn fill
  "The wording `template` with each `{name}` filled in from `values`.
  The value is the one under the keyword `name`. A name with no value becomes empty text."
  [template values]
  (str/replace template #"\{([a-z-]+)\}" (fn [[_ k]] (str (get values (keyword k) "")))))

(defn- fixed?
  "Whether the wording `template` has no `{name}` to fill in."
  [template]
  (not (re-find #"\{[a-z-]+\}" template)))

(defn- evaluation-values
  "The values an evaluation `e` fills its wording with.
  Its keywords become names, and its `:older`, `true`, `false` or `:unknown`, becomes the
  attribute that says so, or nothing."
  [e]
  (-> e
      (update :repl #(name (or % :clj)))
      (update :status #(name (or % :ok)))
      (update :older #(case %
                        true     " older=\"true\""
                        :unknown " older=\"unknown\""
                        ""))))

(defn part-text
  "The text of the part `k` with the value `v`, worded by `wording`.
  Returns `nil` to leave the part out. A part whose wording has nothing to fill in is
  always there. A `nil` value, and an empty list of files, leave a part out. `:result` is
  `{:id :status}`. `:focus` holds its `:lines` as `[from to]`, worded as `3-6`, or `7` for
  one line. `:files` and `:deps` are lists of `{:path :text}`, each worded with
  `:file`. `:evaluations` is a list of maps, each worded with `:evaluation`, see
  [[evaluation-values]]. `:pending` is a list of `{:id :op :section :text}`, each worded with
  `:pending-item`, or `:no-pending` when it is empty. Any other map fills the names of its
  wording."
  [wording k v]
  (let [template (get wording k)]
    (cond
      (fixed? template) template
      (nil? v)          nil
      :else
      (case k
        :result  (fill template (update v :status name))
        :focus   (fill template (update v :lines #(apply threads/lines-text %)))
        (:files :deps) (when (seq v)
                         (str/join "\n\n" (map #(fill (:file wording) %) v)))
        :evaluations   (when (seq v)
                         (str/join "\n\n" (map #(fill (:evaluation wording) (evaluation-values %)) v)))
        :pending (fill template {:pending (if (seq v)
                                            (str/join "\n" (map #(fill (:pending-item wording)
                                                                       (update % :op name))
                                                                v))
                                            (:no-pending wording))})
        (fill template (if (map? v) v {k v}))))))

(defn asked
  "The newest turn of a call, from the values in `parts`, worded by `wording`.
  Returns `{:role :user :texts}`, with one text for each of the parts `names` that is
  there, in order."
  [names parts wording]
  {:role  :user
   :texts (vec (for [k names
                     :let [text (part-text wording k (get parts k))]
                     :when text]
                 text))})

(defn message
  "The API message of the turn `turn`, as the talk holds it.
  A developer's turn, `{:role :user :texts}`, gives one text block for each text. A reply,
  `{:role :assistant :text :provider-data}`, gives the content blocks its provider data
  holds, exactly as the API returned them, or one text block with its text when it has
  none. That text is the whole text of the reply, so a reply that came as several text
  blocks goes as one."
  [{:keys [role texts text provider-data]}]
  (case role
    :user      {:role "user" :content (mapv (fn [t] {:type "text" :text t}) texts)}
    :assistant {:role "assistant" :content (or (:content provider-data) [{:type "text" :text text}])}))

(defn missing
  "The parts that the recipe `recipe` names and `parts` lacks, as keywords.
  A part whose wording in `wording` has nothing to fill in needs no value. `:talk` is
  needed when the recipe sends the earlier turns."
  [recipe parts wording]
  (vec (concat (for [k (:parts recipe)
                     :when (and (not (fixed? (get wording k))) (not (contains? parts k)))]
                 k)
               (for [k (:prefix recipe)
                     :when (not (contains? parts k))]
                 k))))

(defn- cache-mark
  "The cache marker for the time `ttl` the settings name, `\"5m\"` or `\"1h\"`."
  [ttl]
  (cond-> {:type "ephemeral"} (= "1h" ttl) (assoc :ttl "1h")))

(defn build
  "The request for a call of the assistant `assistant`, in the role `role`.
  The recipe is the one `data` holds for that assistant and role, and `parts` are the
  values of the call. The schema and the prompt are filled from the assistant's kind of
  document. `settings` are the assistant's settings, and `data` is what [[load-data]]
  gives. Returns
  `{:body :asked}`: the body to send, and the newest turn, see [[asked]], which later
  calls send again. Returns `{:missing [...]}` when `parts` lacks a part the recipe names.
  `:talk` in `parts` holds the earlier turns, each made into its message, see [[message]]."
  [assistant role parts {:keys [model effort cache-ttl]} {:keys [recipes schemas prompts] :as data}]
  (let [recipe (get-in recipes [assistant role])
        call {:kind  (assistants/document assistant)
              :stage (assistants/stage assistant)
              :lens  (some-> (:lens parts) keyword lenses/lens)}
        wording (:parts data)
        lacking (missing recipe parts wording)]
    (if (seq lacking)
      {:missing lacking}
      (let [newest (asked (:parts recipe) parts wording)
            mark (cache-mark cache-ttl)]
        {:asked newest
         :body {:model         model
                :max_tokens    64000
                :stream        true
                :output_config {:effort effort
                                :format {:type "json_schema" :schema (schema schemas (schema-name recipe parts) call)}}
                :fallbacks     "default"
                :cache_control mark
                :system        [{:type "text"
                                 :text (system-prompt (prompt-text recipe parts (:stage call) prompts) call)
                                 :cache_control mark}]
                :messages      (conj (mapv message (mapcat #(get parts %) (:prefix recipe)))
                                     (message newest))}}))))
