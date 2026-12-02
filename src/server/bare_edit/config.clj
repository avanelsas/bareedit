(ns bare-edit.config
  "The user's settings, read from one EDN file and checked.
  The file is `~/.config/bareedit/config.edn`, one per user, for every project. It holds a
  `:theme` map with a `:preset`, and optionally a `:ui-font-size`, a `:ruler`, a
  `:font-family`, a `:font-size` and the `:syntax` colours for light and dark mode. It may
  hold a `:files` map, the settings of the file list, and a `:spar` map, BareSpar's
  settings, see [[bare-edit.spar.config]]. A missing file or key falls back to the
  default. A wrong value is left out and named in a
  problem, a sentence the browser shows once, so the editor always starts."
  (:require [bare-edit.folders :as folders]
            [bare-edit.protocol :as p]
            [bare-edit.spar.config :as spar]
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

(def rules
  "What the file may hold of the editor's own settings, as nested rules keyed like the file.
  See [[check-map]] for the kinds of rule. A font list and a colour must not hold `;`, `{`
  or `}`, since they go into a CSS declaration. `:syntax` overrides the theme's syntax
  colours, for `:light` and `:dark` mode apart. BareSpar's part of the file has its own
  rules, see [[bare-edit.spar.config/source]]."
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
                                  :must   "a folder in the project, such as \"drafts\" or \"./notes\""}}}}})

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
  key, value or item is a problem, named by its `:path` in the file. A rule with `:keys`
  is a map whose keys have rules of their own. Any other rule is a value, with the test
  `:valid?` it must pass and `:must`, what it must be. A value rule may also hold `:each`,
  a rule for each item of the value, so a wrong item is left out and named while the
  others are kept, or `:entries`, a function of a name and an entry that gives the rules
  of each entry of the map the value is. BareSpar's rules use these kinds too, see
  [[bare-edit.spar.config]]."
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

                (and (:entries rule) ((:valid? rule) v))
                (let [subs (for [[n entry] v] [n (check-map ((:entries rule) n entry) entry (conj p n))])]
                  (-> acc
                      (assoc-in [:value k] (into {} (for [[n sub] subs] [n (:value sub)])))
                      (update :problems into (mapcat (comp :problems second) subs))))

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
  {:config p/default-config :files p/default-files :spar spar/defaults :problems problems})

(defn check
  "The settings in `text`, the file's text, or `nil` when there is no file.
  Returns `{:config config :files files :spar spar :problems problems}`. `config` is the
  `:theme` the file gives, checked against [[rules]], over the `:preset` of
  [[bare-edit.protocol/default-config]]. `files` is the `:files` map the file gives,
  checked, over [[bare-edit.protocol/default-files]], so its `:show` holds only the
  folders the file names. `spar` is BareSpar's settings: [[bare-edit.spar.config/source]]
  says which key of the file holds them and by which rules, and
  [[bare-edit.spar.config/settings]] makes them from that part as checked.
  `problems` is a vector of maps, one for each thing that was ignored or read another way,
  named by `:problem`: `:not-edn` and `:not-a-map` fall back to all the defaults,
  `:unknown-key` names its `:path` in the file, and `:invalid` names the `:path`, the
  `:value` and what it `:must` be. BareSpar's own problems hold `:owner :spar`. See
  [[problem-text]] for the words."
  [text]
  (let [data (try (edn/read-string (or text "")) (catch Exception _ ::unreadable))]
    (cond
      (= ::unreadable data) (defaults [{:problem :not-edn}])
      (nil? data)           (defaults [])
      (not (map? data))     (defaults [{:problem :not-a-map}])
      :else                 (let [{k :key spar-rules :rules :keys [leave-out] chosen :problems} (spar/source data)
                                  {:keys [value problems]} (check-map (assoc rules k {:keys spar-rules})
                                                                      (apply dissoc data leave-out) [])
                                  settings (spar/settings (get value k {}) k)]
                              {:config   (merge p/default-config (:theme value))
                               :files    (merge p/default-files (:files value))
                               :spar     (:value settings)
                               :problems (-> chosen (into problems) (into (:problems settings)))}))))

(defn- path-text
  "The keys of `path` as the file writes them, separated by spaces.
  A string, such as the name of a provider entry, is written in quotes."
  [path]
  (str/join " " (map #(if (string? %) (pr-str %) (str %)) path)))

(defn problem-text
  "The sentence that tells the user about the problem `p`, one of the maps of [[check]].
  A problem of BareSpar's says its own words, see [[bare-edit.spar.config/problem-text]]."
  [{:keys [owner problem path value must] :as p}]
  (if (= :spar owner)
    (spar/problem-text p)
    (case problem
      :not-edn     "config.edn is not valid EDN, so the defaults are used."
      :not-a-map   "config.edn must be a map, such as {:theme {:preset \"ocean\"}}, so the defaults are used."
      :unknown-key (str "Ignored the unknown key " (last path)
                        (when (next path) (str " under " (path-text (butlast path)))) " in config.edn.")
      :invalid     (str "Ignored " (path-text path) " " (pr-str value) " in config.edn: it must be " must "."))))
