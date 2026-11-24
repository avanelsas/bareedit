(ns bare-edit.assistant.request
  "Building a request to the model from a recipe and the parts of a call, as pure functions.
  What a call holds is data in `resources/assistant/`: the recipes, the reply schemas, the
  wording of each part, and the system prompts. One builder makes every request. It never
  branches on the name of a recipe, so a new kind of call is a new recipe, not new code."
  (:require [bare-edit.exploration :as exploration]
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
  `:prompts` maps each recipe's prompt file to its text."
  []
  (let [recipes (edn/read-string (resource-text "recipes.edn"))]
    {:recipes recipes
     :schemas (edn/read-string (resource-text "schemas.edn"))
     :parts   (edn/read-string (resource-text "parts.edn"))
     :prompts (into {} (for [{:keys [prompt]} (vals recipes)] [prompt (resource-text prompt)]))}))

(defn schema
  "The reply schema named `schema-name` in `schemas`, with every reference filled in.
  `:ref/headings` becomes the section headings of the template, and `:ref/edit` and
  `:ref/point` the schemas of the same name."
  [schemas schema-name]
  (walk/prewalk (fn [x]
                  (cond
                    (= x :ref/headings) exploration/headings
                    (and (keyword? x) (= "ref" (namespace x))) (schema schemas (keyword (name x)))
                    :else x))
                (get schemas schema-name)))

(defn system-prompt
  "The system prompt `text` with its `{{SECTIONS}}` marker filled in.
  The marker becomes the template's sections, see [[bare-edit.exploration/sections-text]]."
  [text]
  (str/replace text "{{SECTIONS}}" (exploration/sections-text)))

(defn fill
  "The wording `template` with each `{name}` filled in from `values`.
  The value is the one under the keyword `name`. A name with no value becomes empty text."
  [template values]
  (str/replace template #"\{([a-z-]+)\}" (fn [[_ k]] (str (get values (keyword k) "")))))

(defn- fixed?
  "Whether the wording `template` has no `{name}` to fill in."
  [template]
  (not (re-find #"\{[a-z-]+\}" template)))

(defn part-text
  "The text of the part `k` with the value `v`, worded by `wording`.
  Returns `nil` to leave the part out. A part whose wording has nothing to fill in is always there. A `nil` value, and an
  empty list of files, leave a part out. `:result` is `{:id :status}`, `:files` is a list
  of `{:path :text}`, and `:pending` is a list of `{:id :op :section :text}`, each worded
  with `:pending-item`, or `:no-pending` when it is empty."
  [wording k v]
  (let [template (get wording k)]
    (cond
      (fixed? template) template
      (nil? v)          nil
      :else
      (case k
        :result  (fill template (update v :status name))
        :files   (when (seq v)
                   (str/join "\n\n" (map #(fill (:file wording) %) v)))
        :pending (fill template {:pending (if (seq v)
                                            (str/join "\n" (map #(fill (:pending-item wording)
                                                                       (update % :op name))
                                                                v))
                                            (:no-pending wording))})
        (fill template {k v})))))

(defn newest-message
  "The newest message of a call, from the values in `parts`, worded by `wording`.
  It has one text block for each of the parts `names` that is there, in order."
  [names parts wording]
  {:role "user"
   :content (vec (for [k names
                       :let [text (part-text wording k (get parts k))]
                       :when text]
                   {:type "text" :text text}))})

(defn missing
  "The parts that the recipe `recipe` names and `parts` lacks, as keywords.
  A part whose wording in `wording` has nothing to fill in needs no value. `:talk` is
  needed when the recipe sends the earlier messages."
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
  "The request for a call with the recipe `recipe-name` and the values in `parts`.
  `settings` are the assistant's settings, and `data` is what [[load-data]] gives. Returns
  `{:body :message}`: the body to send, and the newest message as it was sent, which later
  calls send again unchanged. Returns `{:missing [...]}` when `parts` lacks a part the
  recipe names. `:talk` in `parts` holds the earlier messages, exactly as they were sent."
  [recipe-name parts {:keys [model effort cache-ttl]} {:keys [recipes schemas prompts] :as data}]
  (let [recipe (get recipes recipe-name)
        wording (:parts data)
        lacking (missing recipe parts wording)]
    (if (seq lacking)
      {:missing lacking}
      (let [message (newest-message (:parts recipe) parts wording)
            mark (cache-mark cache-ttl)]
        {:message message
         :body {:model         model
                :max_tokens    64000
                :stream        true
                :output_config {:effort effort
                                :format {:type "json_schema" :schema (schema schemas (:schema recipe))}}
                :fallbacks     "default"
                :cache_control mark
                :system        [{:type "text"
                                 :text (system-prompt (get prompts (:prompt recipe)))
                                 :cache_control mark}]
                :messages      (conj (vec (mapcat #(get parts %) (:prefix recipe))) message)}}))))
