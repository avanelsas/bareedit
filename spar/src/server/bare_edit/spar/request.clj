(ns bare-edit.spar.request
  "Building a request to the model from a recipe and the parts of a call, as pure functions.
  The recipes, the reply schemas, the wording of each part and the system prompts are data
  in `spar/resources/spar/`, so a new kind of call is a new recipe, not new code."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.blind-spots :as blind-spots]
            [bare-edit.spar.diff :as diff]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.plan :as plan]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(defn- resource-text
  "The text of the file `name` in `spar/resources/spar/`."
  [name]
  (slurp (io/resource (str "spar/" name))))

(defn load-data
  "The data that requests are built from: `{:recipes :schemas :parts :prompts}`.
  `:recipes` is keyed by the assistant, then the role of the call, and `:prompts` maps
  each prompt file to its text."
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
  It joins the entries of the recipe's `:prompt`: a file's text from `prompts`, the prompt
  of the lens the `:lens` part names, or the design principles at the stage `stage`."
  [recipe parts stage prompts]
  (str/join "\n\n" (for [entry (:prompt recipe)]
                      (str/trim (cond (= :ref/principles entry) (principles/block stage)
                                      (= :ref/lens entry) (get prompts (:prompt (lenses/lens (keyword (:lens parts)))))
                                      :else (get prompts entry))))))

(defn schema
  "The reply schema named `schema-name` in `schemas`, for the call `call`.
  `call` is `{:kind :stage :lens}`, each when the call has one. Each `:ref/...` in the
  schema is filled in from them, and any other `:ref/name` is the schema of that name."
  [schemas schema-name {:keys [kind stage lens] :as call}]
  (walk/prewalk (fn [x]
                  (cond
                    (= x :ref/headings) (documents/required-headings kind)
                    (= x :ref/checks) (documents/checks kind)
                    (= x :ref/labels) (principles/labels stage)
                    (= x :ref/principles) (principles/names)
                    (= x :ref/areas) (blind-spots/names stage)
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
  `call` is as for [[schema]]. Each marker, such as `{{SECTIONS}}` or `{{ASKS}}`, becomes
  the text of the call's kind, stage or lens."
  [text {:keys [kind stage lens]}]
  (-> text
      (str/replace "{{SECTIONS}}" (documents/sections-text kind))
      (str/replace "{{CHECKS}}" (documents/checks-text kind))
      (str/replace "{{NOT-NEEDED}}" documents/not-needed)
      (str/replace "{{FIRST-WORDS}}" (str (documents/first-words kind)))
      (str/replace "{{PRACTICES}}" (principles/practices-text stage))
      (str/replace "{{AREAS}}" (blind-spots/areas-text stage))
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
  "The values an evaluation `e` fills its wording with, its keywords as names."
  [e]
  (-> e
      (update :repl #(name (or % :clj)))
      (update :status #(name (or % :ok)))
      (update :older #(case %
                        true     " older=\"true\""
                        :unknown " older=\"unknown\""
                        ""))))

(defn part-text
  "The text of the part `k` with the value `v`, worded by `wording`, or `nil` to leave it out.
  A part whose wording has nothing to fill in is always there, and a `nil` value or an
  empty list leaves a part out. A list, such as `:files`, is worded item by item."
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
                         (fill template {k (str/join "\n\n" (map #(fill (:file wording) %) v))}))
        :evaluations   (when (seq v)
                         (fill template {k (str/join "\n\n" (map #(fill (:evaluation wording) (evaluation-values %)) v))}))
        :blind-spots-ask (fill template (update v :known #(if (seq %) (str/join ", " %) (:no-known wording))))
        :pending (fill template {:pending (if (seq v)
                                            (str/join "\n" (map #(fill (:pending-item wording)
                                                                       (update % :op name))
                                                                v))
                                            (:no-pending wording))})
        (fill template (if (map? v) v {k v}))))))

(defn asked
  "The newest turn of a call, from the values in `parts`, worded by `wording`.
  Returns `{:role :user :texts :names}`, with one text for each of the parts `names` that
  is there, in order, and in `:names` the part each text is from."
  [names parts wording]
  (let [worded (for [k names
                     :let [text (part-text wording k (get parts k))]
                     :when text]
                 [k text])]
    {:role  :user
     :texts (mapv second worded)
     :names (mapv first worded)}))

(def ^:private neutral-keys
  "The keys of a turn that a request sends to a provider's adapter."
  [:role :texts :text :provider-data :cached])

(defn- neutral-turn
  "The turn `turn` in the [[neutral-keys]] only, as a request sends it."
  [turn]
  (select-keys turn neutral-keys))

(defn sent-as
  "How a part is sent whose text was `old` in the last earlier turn that held it, and is `new`.
  It is `[:full]`, `[:same]`, or `[:changes text]` with the changes from `old` to `new`,
  see [[bare-edit.spar.diff/text]]. `old` is `nil` when no earlier turn held the part.
  The changes are sent when they are at most `limit` times as long as `new`."
  [old new limit]
  (cond
    (nil? old)  [:full]
    (= old new) [:same]
    :else       (let [changes (diff/text old new)]
                  (if (<= (count changes) (* limit (count new))) [:changes changes] [:full]))))

(defn tag
  "The tag that the wording of the part `k` in `wording` opens with, such as `\"document\"`.
  It is `nil` when the wording opens with no tag."
  [wording k]
  (second (re-find #"^<([a-z-]+)" (get wording k ""))))

(defn- worded-as-sent
  "The text `text` of the part `k`, worded by `wording` as `how` and `changes` say.
  They are what [[sent-as]] gives. The marker of a part that is the same, and of its
  changes, names its [[tag]]."
  [wording k text [how changes]]
  (case how
    :full    text
    :same    (fill (:unchanged wording) {:tag (tag wording k)})
    :changes (fill (:changes wording) {:tag (tag wording k) :changes changes})))

(defn as-sent
  "The turns `turns` of a call, oldest first, as the call sends them, see [[neutral-turn]].
  Each text of a part in the `:snapshots` of `wording` is sent as [[sent-as]] says, with
  `limit`, against the last turn before it in `turns` that held the part. A turn names the
  part of each text in `:names`, and one without `:names` keeps its texts."
  [wording limit turns]
  (let [snapshot? (:snapshots wording)]
    (first
     (reduce (fn [[sent held] {:keys [names texts] :as turn}]
               (if (seq names)
                 [(conj sent (assoc (neutral-turn turn)
                                    :texts (mapv (fn [k text]
                                                   (if (snapshot? k)
                                                     (worded-as-sent wording k text (sent-as (get held k) text limit))
                                                     text))
                                                 names texts)))
                  (into held (filter (comp snapshot? first)) (map vector names texts))]
                 [(conj sent (neutral-turn turn)) held]))
             [[] {}]
             turns))))

(defn- cache-marked
  "The turns `turns` with the newest and the one before it marked `:cached`, to be cached."
  [turns]
  (reduce #(assoc-in %1 [%2 :cached] true) turns (take-last 2 (range (count turns)))))

(defn wanted
  "The parts a call of the recipe `recipe` sends, in its order, with the set `requested`.
  A part the recipe sends only on request, under `:on-request`, is there when `requested` has it."
  [recipe requested]
  (vec (remove #(and (contains? (:on-request recipe) %) (not (contains? requested %))) (:parts recipe))))

(defn missing
  "The parts that the recipe `recipe` sends and `parts` lacks, as keywords, see [[wanted]].
  A part whose wording in `wording` has nothing to fill in needs no value. `:talk` is
  needed when the recipe sends the earlier turns."
  [recipe parts wording]
  (vec (concat (for [k (wanted recipe (:requested parts))
                     :when (and (not (fixed? (get wording k))) (not (contains? parts k)))]
                 k)
               (for [k (:prefix recipe)
                     :when (not (contains? parts k))]
                 k))))

(defn build
  "The neutral request for a call of the assistant `assistant`, in the role `role`.
  `parts` are the call's values, `provider` the provider entry it goes to, and `data` what
  [[load-data]] gives. Returns `{:request :asked}`, where `:request` is
  `{:system :turns :schema :provider}` and `:asked` the newest turn, see [[asked]], or
  `{:missing [...]}` when `parts` lacks a part the recipe names. The request's provider is
  `provider` as a call of `role` uses it, see [[bare-edit.spar.protocol/for-role]]. The
  turns are sent as [[as-sent]] says, with the `:diff-limit` of `provider`. The system
  prompt is `:cached`, and so are the newest turn and the one before it in a call of a role
  whose calls are gone on from, see [[bare-edit.spar.talk/roles]]."
  [assistant role parts provider {:keys [recipes schemas prompts] :as data}]
  (let [recipe (get-in recipes [assistant role])
        call {:kind  (assistants/document assistant)
              :stage (assistants/stage assistant)
              :lens  (some-> (:lens parts) keyword lenses/lens)}
        wording (:parts data)
        lacking (missing recipe parts wording)]
    (if (seq lacking)
      {:missing lacking}
      (let [newest (asked (wanted recipe (:requested parts)) parts wording)]
        {:asked   newest
         :request {:system   [{:text   (system-prompt (prompt-text recipe parts (:stage call) prompts) call)
                               :cached true}]
                   :turns    (cond-> (as-sent wording (:diff-limit provider)
                                              (conj (vec (mapcat #(get parts %) (:prefix recipe))) newest))
                               (get-in talk/roles [role :cache-turns?]) cache-marked)
                   :schema   (schema schemas (schema-name recipe parts) call)
                   :provider (sp/for-role provider role)}}))))
