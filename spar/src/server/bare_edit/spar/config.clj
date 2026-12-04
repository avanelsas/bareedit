(ns bare-edit.spar.config
  "BareSpar's settings: their rules, as data, and what follows from the file once checked.
  BareEdit reads the settings file, asks [[source]] which key to read and by which rules,
  and checks that part with its own checker, and [[settings]] makes BareSpar's settings
  from the checked value. BareSpar's own problems hold `:owner :spar`."
  (:require [bare-edit.spar.adapters :as adapters]
            [bare-edit.spar.protocol :as sp]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(defn- name?
  "Whether `x` is a string that is not blank."
  [x]
  (and (string? x) (not (str/blank? x))))

(defn- prices?
  "Whether `x` maps model names to prices, each naming only the kinds of token `kinds`.
  Each price is a number that is not negative, in dollars per million tokens."
  [kinds x]
  (and (map? x)
       (every? name? (keys x))
       (every? (fn [m] (and (map? m)
                            (every? kinds (keys m))
                            (every? #(and (number? %) (not (neg? %))) (vals m))))
               (vals x))))

(defn- prices-rule
  "The rule for the prices of an entry whose adapter reports the kinds of token `kinds`."
  [kinds]
  {:valid? #(prices? kinds %)
   :must   (str "a map from a model name to its prices, of the kinds " (str/join ", " (sort kinds))
                ", such as {\"claude-opus-5-5\" {:input 4.0 :output 20.0}}")})

(def ^:private model-rule
  "The rule for a model name."
  {:valid? name? :must "a model name, such as \"claude-opus-5-5\""})

(def ^:private key-env-rule
  "The rule for the name of the environment variable that holds the API key."
  {:valid? #(and (string? %) (re-matches #"[A-Za-z_][A-Za-z0-9_]*" %))
   :must   "the name of an environment variable, such as \"ANTHROPIC_API_KEY\""})

(def ^:private talk-limit-rule
  "The rule for the input tokens the chat may send before its oldest turns are left out."
  {:valid? #(and (int? %) (<= 1000 % 1000000))
   :must   "a number of tokens from 1000 to 1000000, such as 100000"})

(def ^:private adapter-rule
  "The rule for the adapter an entry names, see [[bare-edit.spar.adapters/by-name]]."
  {:valid? #(contains? adapters/by-name %)
   :must   (str "one of " (str/join ", " (sort (keys adapters/by-name))))})

(defn- adapter-of
  "The adapter of the provider entry `entry` named `name`, or `nil` when it has none.
  It is the adapter the entry names, or else the one of the default entry of that name."
  [name entry]
  (get adapters/by-name (:adapter entry)
       (get adapters/by-name (get-in sp/default-settings [:providers name :adapter]))))

(defn- entry-rules
  "The rules of the provider entry `entry` named `name`, by its adapter, see [[adapter-of]]."
  [name entry]
  (let [adapter (adapter-of name entry)]
    {:adapter    adapter-rule
     :url        {:valid? #(and (string? %) (re-matches #"https?://\S+" %))
                  :must   "an http or https address, such as \"http://localhost:11434/v1/chat/completions\""}
     :model      model-rule
     :max-output {:valid? pos-int? :must "a number of tokens, such as 64000"}
     :talk-limit talk-limit-rule
     :key-env    key-env-rule
     :options    {:keys (or (:option-rules adapter) {})}
     :prices     (prices-rule (or (:usage-kinds adapter) #{}))}))

(def rules
  "The rules of the `:spar` map of the settings file."
  {:provider   {:valid? name?
                :must   "the name of an entry of :providers, such as \"anthropic\""}
   :providers  {:valid?  #(and (map? %) (every? name? (keys %)) (every? map? (vals %)))
                :must    "a map from a name to a provider entry, such as {\"anthropic\" {:adapter :anthropic :model \"claude-opus-5-5\"}}"
                :entries entry-rules}
   :never-send {:valid? #(and (vector? %) (every? name? %))
                :must   "a vector of file name patterns, such as [\".env\" \"*.pem\"]"}})

(def ^:private old-keys
  "The keys BareSpar's settings held before provider entries, all for Anthropic.
  They are read, as the entry `\"anthropic\"`, only under the old name `:assistant`."
  #{:model :key-env :effort :talk-limit :cache-ttl :prices})

(def ^:private old-rules
  "The rules of the `:assistant` map: those of `:spar`, and the old keys."
  (let [anthropic (:anthropic adapters/by-name)]
    (merge rules
           {:model      model-rule
            :key-env    key-env-rule
            :effort     (get-in anthropic [:option-rules :effort])
            :talk-limit talk-limit-rule
            :cache-ttl  (get-in anthropic [:option-rules :cache-ttl])
            :prices     (prices-rule (:usage-kinds anthropic))})))

(defn source
  "Which part of the settings file `file`, its top map, holds BareSpar's settings.
  Returns `{:key :rules :leave-out :problems}`. The key is `:spar`, or the old
  `:assistant` when the file has only that, with a problem that asks to rename it."
  [file]
  (cond
    (contains? file :spar)
    {:key :spar :rules rules :leave-out (if (contains? file :assistant) [:assistant] [])
     :problems (if (contains? file :assistant) [{:owner :spar :problem :old-name-ignored}] [])}

    (contains? file :assistant)
    {:key :assistant :rules old-rules :leave-out [] :problems [{:owner :spar :problem :old-name}]}

    :else
    {:key :spar :rules rules :leave-out [] :problems []}))

(defn- over
  "The provider entry `entry` laid over the entry `base` of the same name.
  Its options and its prices by model are added to the base's, and every other key replaces
  the base's."
  [base entry]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge a b) b)) base entry))

(defn resolved
  "The provider entry `entry` named `name`, as a call carries it.
  The adapter's `:url`, `:max-output` and `:talk-limit` fill in what the entry leaves out."
  [name entry]
  (merge (select-keys (get adapters/by-name (:adapter entry)) [:url :max-output :talk-limit])
         entry
         {:name name}))

(defn- providers
  "The checked provider entries `entries`, each laid over its default, under the key `k`.
  Returns `{:value :problems}`. An entry with no adapter, model or address once
  [[resolved]] is left out, with a problem."
  [entries k]
  (reduce (fn [acc [name entry]]
            (let [merged (over (get-in sp/default-settings [:providers name]) entry)
                  whole (resolved name merged)]
              (if (and (adapter-of name entry) (:model whole) (:url whole))
                (assoc-in acc [:value name] merged)
                (update acc :problems conj {:owner :spar :problem :incomplete :path [k :providers name]}))))
          {:value (:providers sp/default-settings) :problems []}
          (sort-by key entries)))

(defn- old-entry
  "The entry that the old keys `old` of BareSpar's settings stand for."
  [old]
  (cond-> (select-keys old [:model :key-env :talk-limit :prices])
    (some #(contains? old %) [:effort :cache-ttl]) (assoc :options (select-keys old [:effort :cache-ttl]))))

(defn settings
  "BareSpar's settings from `checked`, the map under the key `k` of the file as checked.
  Returns `{:value :problems}`, where the value is `{:provider :providers :never-send}`
  with every entry [[resolved]]."
  [checked k]
  (let [old (select-keys checked old-keys)
        providers? (contains? checked :providers)
        {:keys [value problems]} (if providers?
                                   (providers (:providers checked) k)
                                   {:value (update (:providers sp/default-settings) "anthropic" over (old-entry old))
                                    :problems []})
        provider (get checked :provider (:provider sp/default-settings))
        known? (contains? value provider)]
    {:value    {:provider   (if known? provider (:provider sp/default-settings))
                :providers  (into {} (for [[name entry] value] [name (resolved name entry)]))
                :never-send (get checked :never-send (:never-send sp/default-settings))}
     :problems (cond-> problems
                 (and (seq old) providers?)
                 (into (for [o (sort (keys old))] {:owner :spar :problem :old-key :path [k o]}))

                 (and (seq old) (not providers?))
                 (conj {:owner :spar :problem :old-shape :keys (vec (sort (keys old)))})

                 (not known?)
                 (conj {:problem :invalid :path [k :provider] :value provider
                        :must "the name of an entry of :providers, such as \"anthropic\""}))}))

(def defaults
  "BareSpar's settings when the settings file gives none."
  (:value (settings {} :spar)))

(defn problem-text
  "The sentence that tells the user about BareSpar's `problem`, one with `:owner :spar`."
  [{:keys [problem path keys]}]
  (case problem
    :old-name         (str "Read :assistant in config.edn as :spar, BareSpar's settings. "
                           "Rename the key to :spar, as the settings file shows.")
    :old-name-ignored "Ignored :assistant in config.edn: :spar is read instead."
    :incomplete       (str "Ignored the provider " (pr-str (last path)) " in config.edn: it needs :adapter and :model, "
                           "and :url when its adapter has none.")
    :old-shape        (str "Read " (str/join ", " keys) " under :assistant in config.edn as the provider \"anthropic\". "
                           "Move them into :providers, as the settings file shows.")
    :old-key          (str "Ignored " (last path) " under " (first path)
                           " in config.edn: with :providers, it belongs in a provider entry.")))

(defn same-entry?
  "Whether the provider entry `a` is the entry `b`, as a call carries it, numbers by value."
  [a b]
  (let [plain (fn [x] (walk/postwalk #(if (number? %) (double %) %) x))]
    (= (plain a) (plain b))))
