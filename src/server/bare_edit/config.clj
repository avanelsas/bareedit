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

(def ^:private price-keys
  "The kinds of token a model's prices name, in dollars per million tokens."
  #{:input :output :cache-read :cache-write :cache-write-1h})

(defn- prices?
  "Whether `x` maps model names to prices.
  Each price map holds some of [[price-keys]], each with a number that is not negative."
  [x]
  (and (map? x)
       (every? #(and (string? %) (not (str/blank? %))) (keys x))
       (every? (fn [m] (and (map? m)
                            (every? price-keys (keys m))
                            (every? #(and (number? %) (not (neg? %))) (vals m))))
               (vals x))))

(def ^:private adapter-name
  "The adapter the assistant's settings speak to, see [[bare-edit.assistant.adapters/by-name]]."
  :anthropic)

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
   :assistant {:keys {:model      {:valid? #(and (string? %) (not (str/blank? %)))
                                   :must   "a model name, such as \"claude-opus-5-5\""}
                      :key-env    {:valid? #(and (string? %) (re-matches #"[A-Za-z_][A-Za-z0-9_]*" %))
                                   :must   "the name of an environment variable, such as \"ANTHROPIC_API_KEY\""}
                      :effort     (get-in adapters/by-name [adapter-name :option-rules :effort])
                      :talk-limit {:valid? #(and (int? %) (<= 10000 % 1000000))
                                   :must   "a number of tokens from 10000 to 1000000, such as 100000"}
                      :cache-ttl  (get-in adapters/by-name [adapter-name :option-rules :cache-ttl])
                      :never-send {:valid? #(and (vector? %) (every? (fn [g] (and (string? g) (not (str/blank? g)))) %))
                                   :must   "a vector of file name patterns, such as [\".env\" \"*.pem\"]"}
                      :prices     {:valid? prices?
                                   :must   (str "a map from a model name to its prices, such as "
                                                "{\"claude-opus-5-5\" {:input 4.0 :output 20.0}}")}}}})

(defn provider-entry
  "The provider entry a call goes to, from the assistant's checked `settings`.
  It holds the adapter's name, see [[bare-edit.assistant.adapters/by-name]], the model, the
  most tokens a reply may give, which is the adapter's default, and the options the adapter
  reads."
  [settings]
  {:adapter    adapter-name
   :model      (:model settings)
   :max-output (get-in adapters/by-name [adapter-name :max-output])
   :options    {:effort (:effort settings) :cache-ttl (:cache-ttl settings)}})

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

(defn- defaults
  "The default settings, with `problems`."
  [problems]
  {:config p/default-config :files p/default-files :assistant p/default-assistant :problems problems})

(defn check
  "The settings in `text`, the file's text, or `nil` when there is no file.
  Returns `{:config config :files files :assistant assistant :problems problems}`. `config`
  is the `:theme` the file gives, checked against [[rules]], over the `:preset` of
  [[bare-edit.protocol/default-config]]. `files` is the `:files` map the file gives,
  checked, over [[bare-edit.protocol/default-files]], so its `:show` holds only the
  folders the file names. `assistant` is the `:assistant` map the file
  gives, checked, over [[bare-edit.protocol/default-assistant]]. Prices for a model are
  added to the default ones.
  `problems` is a vector of maps, one for each thing that was ignored, named by
  `:problem`: `:not-edn` and
  `:not-a-map` fall back to all the defaults, `:unknown-key` names its `:path` in the file,
  and `:invalid` names the `:path`, the `:value` and what it `:must` be. See
  [[problem-text]] for the words."
  [text]
  (let [data (try (edn/read-string (or text "")) (catch Exception _ ::unreadable))]
    (cond
      (= ::unreadable data) (defaults [{:problem :not-edn}])
      (nil? data)           (defaults [])
      (not (map? data))     (defaults [{:problem :not-a-map}])
      :else                 (let [{:keys [value problems]} (check-map rules data [])
                                  assistant (:assistant value)]
                              {:config    (merge p/default-config (:theme value))
                               :files     (merge p/default-files (:files value))
                               :assistant (-> (merge p/default-assistant (dissoc assistant :prices))
                                              (update :prices merge (:prices assistant)))
                               :problems  problems}))))

(defn- path-text
  "The keys of `path` as the file writes them, separated by spaces."
  [path]
  (str/join " " path))

(defn problem-text
  "The sentence that tells the user about `problem`, one of the maps of [[check]]."
  [{:keys [problem path value must]}]
  (case problem
    :not-edn     "config.edn is not valid EDN, so the defaults are used."
    :not-a-map   "config.edn must be a map, such as {:theme {:preset \"ocean\"}}, so the defaults are used."
    :unknown-key (str "Ignored the unknown key " (last path)
                      (when (next path) (str " under " (path-text (butlast path)))) " in config.edn.")
    :invalid     (str "Ignored " (path-text path) " " (pr-str value) " in config.edn: it must be " must ".")))
