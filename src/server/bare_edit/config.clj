(ns bare-edit.config
  "The user's settings, read from one EDN file and checked.
  The file is `~/.config/bareedit/config.edn`, one per user, for every project. It holds a
  `:theme` map with a `:preset`, and optionally a `:ui-font-size`, a `:ruler`, a
  `:font-family`, a `:font-size` and the `:syntax` colours for light and dark mode. It may
  hold a `:files` map, the settings of the file list, and an `:assistant` map, the settings
  of the assistant. A missing file or
  key falls back to the default. A wrong value is left out and named in a
  problem, a sentence the browser shows once, so the editor always starts."
  (:require [bare-edit.assistant.adapters :as adapters]
            [bare-edit.folders :as folders]
            [bare-edit.protocol :as p]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.walk :as walk]
            [clojure.string :as str]))

(def presets
  "The names of BareDOM's built-in `x-theme` presets.
  This is a copy of BareDOM's own list, because the server runs in Babashka and cannot read
  BareDOM's ClojureScript."
  #{"default" "ocean" "forest" "sunset" "neo-brutalist" "aurora" "mono-ai" "warm-mineral"})

(defn- css-value?
  "Whether `x` can go into a CSS declaration: a non-blank string without `;`, `{` or `}`."
  [x]
  (and (string? x) (not (str/blank? x)) (not (re-find #"[;{}]" x))))

(def ^:private mode-colours
  "The rule for the syntax colours of one mode: a CSS colour for each of the theme's tokens."
  {:keys (zipmap p/syntax-tokens
                 (repeat {:valid? css-value? :must "a CSS colour, such as \"#c678dd\""}))})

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
  "The rule for the prices of an entry whose adapter reports the kinds of token `kinds`.
  A price for a kind the adapter does not report would never be used, so it is not valid."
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
  "The rule for the adapter an entry names, see [[bare-edit.assistant.adapters/by-name]]."
  {:valid? #(contains? adapters/by-name %)
   :must   (str "one of " (str/join ", " (sort (keys adapters/by-name))))})

(defn- entry-rules
  "The rules of a provider entry whose adapter is `adapter`, or `nil` when it has none.
  Its options are the adapter's, checked by its `:option-rules`, and its prices name only
  the kinds of token the adapter reports. Without an adapter, no option and no price is
  valid."
  [adapter]
  {:adapter    adapter-rule
   :url        {:valid? #(and (string? %) (re-matches #"https?://\S+" %))
                :must   "an http or https address, such as \"http://localhost:11434/v1/chat/completions\""}
   :model      model-rule
   :max-output {:valid? pos-int? :must "a number of tokens, such as 64000"}
   :talk-limit talk-limit-rule
   :key-env    key-env-rule
   :options    {:keys (or (:option-rules adapter) {})}
   :prices     (prices-rule (or (:usage-kinds adapter) #{}))})

(def ^:private old-keys
  "The keys the assistant's settings held before provider entries, all for Anthropic.
  They are still read, as the entry `\"anthropic\"`, when there is no `:providers`."
  #{:model :key-env :effort :talk-limit :cache-ttl :prices})

(def ^:private anthropic
  "The Anthropic adapter, whose rules check the old keys."
  (:anthropic adapters/by-name))

(def rules
  "What the file may hold, as nested rules keyed like the file.
  A rule with `:keys` is a map whose keys have rules of their own. Any other rule is a value,
  with the test `:valid?` it must pass and `:must`, what it must be. A value rule may also
  hold `:each`, a rule for each item of the value, so a wrong item is left out and named in
  a problem while the others are kept. A font list and a colour must not hold `;`, `{` or
  `}`, since they go into a CSS declaration. `:syntax` overrides the theme's syntax
  colours, for `:light` and `:dark` mode apart."
  {:theme {:keys {:preset      {:valid? presets
                                :must   (str "one of " (str/join ", " (map pr-str (sort presets))))}
                  :ui-font-size (let [{:keys [min max]} p/ui-font-sizes]
                                  {:valid? #(and (number? %) (<= min % max))
                                   :must   (str "a number of pixels from " min " to " max ", such as 16")})
                  :ruler        (let [{:keys [min max]} p/ruler-columns]
                                  {:valid? #(or (false? %) (and (int? %) (<= min % max)))
                                   :must   (str "a column from " min " to " max ", or false for none")})
                  :font-family {:valid? css-value?
                                :must   "a list of fonts, such as \"Menlo, monospace\""}
                  :font-size   {:valid? #(and (number? %) (pos? %))
                                :must   "a number of pixels, such as 14"}
                  :syntax      {:keys {:light mode-colours
                                       :dark  mode-colours}}}}
   :files {:keys {:show {:valid? vector?
                         :must   "a vector of folders, such as [\"drafts\" \"./notes\"]"
                         :each   {:valid? #(some? (folders/rule %))
                                  :must   "a folder in the project, such as \"drafts\" or \"./notes\""}}}}
   :assistant {:keys {:provider   {:valid? name?
                                   :must   "the name of an entry of :providers, such as \"anthropic\""}
                      :providers  {:valid? #(and (map? %) (every? name? (keys %)) (every? map? (vals %)))
                                   :must   "a map from a name to a provider entry, such as {\"anthropic\" {:adapter :anthropic :model \"claude-opus-5-5\"}}"}
                      :never-send {:valid? #(and (vector? %) (every? name? %))
                                   :must   "a vector of file name patterns, such as [\".env\" \"*.pem\"]"}
                      :model      model-rule
                      :key-env    key-env-rule
                      :effort     (get-in anthropic [:option-rules :effort])
                      :talk-limit talk-limit-rule
                      :cache-ttl  (get-in anthropic [:option-rules :cache-ttl])
                      :prices     (prices-rule (:usage-kinds anthropic))}}})

(def default-file
  "Where the file is: `~/.config/bareedit/config.edn`."
  (str (fs/path (fs/home) ".config" "bareedit" "config.edn")))

(defn read-file
  "The text of the file at `path`, or `nil` when there is no file."
  [path]
  (when (fs/exists? path) (slurp (str path))))

(defn- check-map
  "The check of the map `m` at `path` in the file against `rules`, the rules of its keys.
  Returns `{:value value :problems problems}`: `value` holds what passed, and each other
  key, value or item is a problem, named by its `:path` in the file."
  [rules m path]
  (reduce (fn [acc [k v]]
            (let [p    (conj path k)
                  rule (rules k)]
              (cond
                (nil? rule)
                (update acc :problems conj {:problem :unknown-key :path p})

                (:keys rule)
                (if (map? v)
                  (let [sub (check-map (:keys rule) v p)]
                    (-> acc (assoc-in [:value k] (:value sub)) (update :problems into (:problems sub))))
                  (update acc :problems conj {:problem :invalid :path p :value v :must "a map"}))

                (and (:each rule) ((:valid? rule) v))
                (let [{:keys [valid? must]} (:each rule)]
                  (-> acc
                      (assoc-in [:value k] (filterv valid? v))
                      (update :problems into (for [item v :when (not (valid? item))]
                                               {:problem :invalid :path p :value item :must must}))))

                ((:valid? rule) v)
                (assoc-in acc [:value k] v)

                :else
                (update acc :problems conj {:problem :invalid :path p :value v :must (:must rule)}))))
          {:value {} :problems []}
          (sort-by (comp str key) m)))

(defn- over
  "The provider entry `entry` laid over the entry `base` of the same name.
  Its options and its prices by model are added to the base's, and every other key replaces
  the base's."
  [base entry]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge a b) b)) base entry))

(defn resolved
  "The provider entry `entry` named `name`, as a call carries it.
  The adapter's `:url`, `:max-output` and `:talk-limit` are filled in where the entry sets
  none, and `:name` is the entry's name, so the entry is the whole value a call needs."
  [name entry]
  (merge (select-keys (get adapters/by-name (:adapter entry)) [:url :max-output :talk-limit])
         entry
         {:name name}))

(defn- check-providers
  "The provider entries `entries` of the file, each checked and laid over its default.
  The default of an entry is the default entry of its name, if any, and the default
  entries stay, so `\"anthropic\"` is always there. An entry is checked by the rules of
  its adapter, see [[entry-rules]], and is left out when it has no adapter, or when it has
  no model or no address once [[resolved]].
  Returns `{:value providers :problems problems}`."
  [entries]
  (reduce (fn [acc [name entry]]
            (let [path [:assistant :providers name]
                  base (get-in p/default-assistant [:providers name])
                  adapter (get adapters/by-name (:adapter entry) (get adapters/by-name (:adapter base)))
                  {:keys [value problems]} (check-map (entry-rules adapter) entry path)
                  merged (over base value)
                  whole (resolved name merged)
                  complete? (and adapter (:model whole) (:url whole))]
              (if complete?
                (-> acc (update :problems into problems) (assoc-in [:value name] merged))
                (update acc :problems into (conj problems {:problem :incomplete :path path})))))
          {:value (:providers p/default-assistant) :problems []}
          (sort-by key entries)))

(defn- old-entry
  "The entry that the old keys `old` of the assistant's settings stand for."
  [old]
  (cond-> (select-keys old [:model :key-env :talk-limit :prices])
    (some #(contains? old %) [:effort :cache-ttl]) (assoc :options (select-keys old [:effort :cache-ttl]))))

(defn same-entry?
  "Whether the provider entry `a` is the entry `b`, as a call carries it.
  Numbers are compared by value, since the browser has one kind of number: a price of
  `4.0` comes back from it as `4`."
  [a b]
  (let [plain (fn [x] (walk/postwalk #(if (number? %) (double %) %) x))]
    (= (plain a) (plain b))))

(defn- assistant-settings
  "The assistant's settings from `checked`, the `:assistant` map of the file as checked.
  Returns `{:value assistant :problems problems}`. Without `:providers`, the old keys are
  read as the entry `\"anthropic\"`, and a problem says so. With it, the old keys are not
  read, and each is a problem. A `:provider` that names no entry falls back to the default
  one. Every entry is [[resolved]]."
  [checked]
  (let [old (select-keys checked old-keys)
        providers? (contains? checked :providers)
        {:keys [value problems]} (if providers?
                                   (check-providers (:providers checked))
                                   {:value (update (:providers p/default-assistant) "anthropic" over (old-entry old))
                                    :problems []})
        provider (get checked :provider (:provider p/default-assistant))
        known? (contains? value provider)]
    {:value    {:provider   (if known? provider (:provider p/default-assistant))
                :providers  (into {} (for [[name entry] value] [name (resolved name entry)]))
                :never-send (get checked :never-send (:never-send p/default-assistant))}
     :problems (cond-> problems
                 (and (seq old) providers?)
                 (into (for [k (sort (keys old))] {:problem :old-key :path [:assistant k]}))

                 (and (seq old) (not providers?))
                 (conj {:problem :old-shape :keys (vec (sort (keys old)))})

                 (not known?)
                 (conj {:problem :invalid :path [:assistant :provider] :value provider
                        :must "the name of an entry of :providers, such as \"anthropic\""}))}))

(defn- defaults
  "The default settings, with `problems`."
  [problems]
  {:config p/default-config :files p/default-files
   :assistant (:value (assistant-settings {})) :problems problems})

(defn check
  "The settings in `text`, the file's text, or `nil` when there is no file.
  Returns `{:config config :files files :assistant assistant :problems problems}`. `config`
  is the `:theme` the file gives, checked against [[rules]], over the `:preset` of
  [[bare-edit.protocol/default-config]]. `files` is the `:files` map the file gives,
  checked, over [[bare-edit.protocol/default-files]], so its `:show` holds only the
  folders the file names. `assistant` is `{:provider :providers :never-send}`, from the
  `:assistant` map the file gives, see [[assistant-settings]], with each entry of
  `:providers` laid over the default entry of its name and [[resolved]].
  `problems` is a vector of maps, one for each thing that was ignored or read another way,
  named by `:problem`: `:not-edn` and `:not-a-map` fall back to all the defaults,
  `:unknown-key` names its `:path` in the file, `:invalid` names the `:path`, the `:value`
  and what it `:must` be, `:incomplete` names the `:path` of a provider entry with no
  adapter, no model or no address, `:old-shape` names the old `:keys` read as the entry
  `\"anthropic\"`, and `:old-key` the `:path` of an old key that `:providers` makes
  unread. See [[problem-text]] for the words."
  [text]
  (let [data (try (edn/read-string (or text "")) (catch Exception _ ::unreadable))]
    (cond
      (= ::unreadable data) (defaults [{:problem :not-edn}])
      (nil? data)           (defaults [])
      (not (map? data))     (defaults [{:problem :not-a-map}])
      :else                 (let [{:keys [value problems]} (check-map rules data [])
                                  assistant (assistant-settings (:assistant value))]
                              {:config    (merge p/default-config (:theme value))
                               :files     (merge p/default-files (:files value))
                               :assistant (:value assistant)
                               :problems  (into problems (:problems assistant))}))))

(defn- path-text
  "The keys of `path` as the file writes them, separated by spaces.
  A string, such as the name of a provider entry, is written in quotes."
  [path]
  (str/join " " (map #(if (string? %) (pr-str %) (str %)) path)))

(defn problem-text
  "The sentence that tells the user about `problem`, one of the maps of [[check]]."
  [{:keys [problem path value must keys]}]
  (case problem
    :not-edn     "config.edn is not valid EDN, so the defaults are used."
    :not-a-map   "config.edn must be a map, such as {:theme {:preset \"ocean\"}}, so the defaults are used."
    :unknown-key (str "Ignored the unknown key " (last path)
                      (when (next path) (str " under " (path-text (butlast path)))) " in config.edn.")
    :invalid     (str "Ignored " (path-text path) " " (pr-str value) " in config.edn: it must be " must ".")
    :incomplete  (str "Ignored the provider " (pr-str (last path)) " in config.edn: it needs :adapter and :model, "
                      "and :url when its adapter has none.")
    :old-shape   (str "Read " (str/join ", " keys) " under :assistant in config.edn as the provider \"anthropic\". "
                      "Move them into :providers, as the settings file shows.")
    :old-key     (str "Ignored " (path-text path) " in config.edn: with :providers, it belongs in a provider entry.")))
