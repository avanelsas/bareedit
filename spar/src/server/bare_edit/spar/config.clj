(ns bare-edit.spar.config
  "BareSpar's settings: their rules, as data, and what follows from the file once checked.
  BareEdit reads the settings file and checks its `:spar` part by [[rules]], with its own
  checker, and [[settings]] makes BareSpar's settings from the checked value. BareSpar's
  own problems hold `:owner :spar`."
  (:require [bare-edit.spar.adapters :as adapters]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.talk :as talk]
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

(def ^:private talk-drop-rule
  "The rule for the share of the chat's earlier turns left out at once when it reaches its limit."
  {:valid? #(and (number? %) (< 0 % 1))
   :must   "a share of the turns, above 0 and below 1, such as 0.5"})

(def ^:private diff-limit-rule
  "The rule for the largest changes to a part, as a share of its whole text, sent as changes."
  {:valid? #(and (number? %) (<= 0 % 1))
   :must   "a share of the whole text from 0 to 1, such as 0.5, where 0 always sends the whole text"})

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

(def ^:private roles-by-assistant
  "The roles each assistant has, as its recipes name them."
  (into {} (for [[assistant by-role] (request/recipes)]
             [assistant (keys by-role)])))

(defn- entry-rules
  "The rules of the provider entry `entry` named `name`, by its adapter, see [[adapter-of]]."
  [name entry]
  (let [adapter (adapter-of name entry)
        options {:keys (or (:option-rules adapter) {})}
        overlay {:keys {:model model-rule :options options}}]
    {:adapter    adapter-rule
     :url        {:valid? #(and (string? %) (re-matches #"https?://\S+" %))
                  :must   "an http or https address, such as \"http://localhost:11434/v1/chat/completions\""}
     :model      model-rule
     :max-output {:valid? pos-int? :must "a number of tokens, such as 64000"}
     :talk-limit talk-limit-rule
     :talk-drop  talk-drop-rule
     :diff-limit diff-limit-rule
     :key-env    key-env-rule
     :options    options
     :by-role    {:keys (zipmap (keys talk/roles) (repeat overlay))}
     :by-assistant {:keys (into {} (for [[assistant roles] roles-by-assistant]
                                     [assistant {:keys (zipmap roles (repeat overlay))}]))}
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

(def retired
  "Keys of the settings file that are no longer read, each with the problem that says so."
  {:assistant {:owner :spar :problem :old-name}})

(defn resolved
  "The provider entry `entry` named `name`, as a call carries it.
  The adapter's [[bare-edit.spar.adapters/entry-defaults]] fill in what the entry leaves out."
  [name entry]
  (merge (select-keys (get adapters/by-name (:adapter entry)) adapters/entry-defaults)
         entry
         {:name name}))

(defn- providers
  "The checked provider entries `entries`, each laid [[bare-edit.spar.protocol/over]] its default.
  Returns `{:value :problems}`. An entry with no adapter, model or address once
  [[resolved]] is left out, with a problem."
  [entries]
  (reduce (fn [acc [name entry]]
            (let [merged (sp/over (get-in sp/default-settings [:providers name]) entry)
                  whole (resolved name merged)]
              (if (and (adapter-of name entry) (:model whole) (:url whole))
                (assoc-in acc [:value name] merged)
                (update acc :problems conj {:owner :spar :problem :incomplete :path [:spar :providers name]}))))
          {:value (:providers sp/default-settings) :problems []}
          (sort-by key entries)))

(defn settings
  "BareSpar's settings from `checked`, the `:spar` map of the file as checked.
  Returns `{:value :problems}`, where the value is `{:provider :providers :never-send}`
  with every entry [[resolved]]."
  [checked]
  (let [{:keys [value problems]} (providers (:providers checked))
        provider (get checked :provider (:provider sp/default-settings))
        known? (contains? value provider)]
    {:value    {:provider   (if known? provider (:provider sp/default-settings))
                :providers  (into {} (for [[name entry] value] [name (resolved name entry)]))
                :never-send (get checked :never-send (:never-send sp/default-settings))}
     :problems (cond-> problems
                 (not known?)
                 (conj {:problem :invalid :path [:spar :provider] :value provider
                        :must "the name of an entry of :providers, such as \"anthropic\""}))}))

(def defaults
  "BareSpar's settings when the settings file gives none."
  (:value (settings {})))

(defn problem-text
  "The sentence that tells the user about BareSpar's `problem`, one with `:owner :spar`."
  [{:keys [problem path]}]
  (case problem
    :old-name   (str "Ignored :assistant in config.edn. BareSpar's settings are under :spar now: "
                     "rename the key, and move keys such as :model and :effort into a provider entry, "
                     "as the settings file shows.")
    :incomplete (str "Ignored the provider " (pr-str (last path)) " in config.edn: it needs :adapter and :model, "
                     "and :url when its adapter has none.")))

(defn same-entry?
  "Whether the provider entry `a` is the entry `b`, as a call carries it, numbers by value."
  [a b]
  (let [plain (fn [x] (walk/postwalk #(if (number? %) (double %) %) x))]
    (= (plain a) (plain b))))
