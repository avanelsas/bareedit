(ns bare-edit.config
  "The user's settings, read from one EDN file and checked.
  The file is `~/.config/bareedit/config.edn`, one per user. A missing file or key falls back
  to the default, and a wrong value is left out and named in a problem, so the editor
  always starts."
  (:require [bare-edit.folders :as folders]
            [bare-edit.protocol :as p]
            [bare-edit.spar.config :as spar]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def presets
  "The names of BareDOM's built-in `x-theme` presets.
  It copies BareDOM's own list, which the server cannot read."
  #{"default" "ocean" "forest" "sunset" "neo-brutalist" "aurora" "mono-ai" "warm-mineral"})

(defn- css-value?
  "Whether `x` can go into a CSS declaration: a non-blank string without `;`, `{` or `}`."
  [x]
  (and (string? x) (not (str/blank? x)) (not (re-find #"[;{}]" x))))

(def ^:private mode-colours
  "The rule for the syntax colours of one mode: a CSS colour for each of the theme's tokens."
  {:keys (zipmap p/syntax-tokens
                 (repeat {:valid? css-value? :must "a CSS colour, such as \"#c678dd\""}))})

(def ^:private font-size
  "The rule for a font size of code, in pixels."
  {:valid? #(and (number? %) (pos? %))
   :must   "a number of pixels, such as 14"})

(def rules
  "What the file may hold, as nested rules keyed like the file.
  `:spar` holds [[bare-edit.spar.config/rules]]. See [[check-map]] for the kinds of rule."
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
                  :editor-font-size  font-size
                  :results-font-size font-size
                  :font-size   {:renamed :editor-font-size}
                  :syntax      {:keys {:light mode-colours
                                       :dark  mode-colours}}}}
   :files {:keys {:show {:valid? vector?
                         :must   "a vector of folders, such as [\"drafts\" \"./notes\"]"
                         :each   {:valid? #(some? (folders/rule %))
                                  :must   "a folder in the project, such as \"drafts\" or \"./notes\""}}}}
   :spar  {:keys spar/rules}})

(def default-file
  "Where the file is: `~/.config/bareedit/config.edn`."
  (str (fs/path (fs/home) ".config" "bareedit" "config.edn")))

(defn usage-file
  "The file that each call to a model adds its spend to, next to `config-file`.
  It is `usage.edn` in the folder of the settings file `config-file`."
  [config-file]
  (str (fs/path (fs/parent config-file) "usage.edn")))

(defn read-file
  "The text of the file at `path`, or `nil` when there is no file."
  [path]
  (when (fs/exists? path) (slurp (str path))))

(defn- check-map
  "The check of the map `m` at `path` in the file against `rules`, the rules of its keys.
  Returns `{:value value :problems problems}`: `value` holds what passed, and each other key,
  value or item is a problem. A rule is a map with `:keys`, a value rule with `:valid?`
  and `:must`, and optionally `:each` or `:entries`, or `:renamed` with the key's new name.
  The value of a renamed key counts as the new key's, unless `m` has that one too."
  [rules m path]
  (reduce (fn [acc [k v]]
            (let [p    (conj path k)
                  rule (rules k)]
              (cond
                (nil? rule)
                (update acc :problems conj {:problem :unknown-key :path p})

                (:renamed rule)
                (let [to (:renamed rule)]
                  (if (contains? m to)
                    (update acc :problems conj {:problem :superseded :path p :by to})
                    (let [sub (check-map {to (rules to)} {to v} path)]
                      (-> acc
                          (update :value merge (:value sub))
                          (update :problems conj {:problem :renamed :path p :to to})
                          (update :problems into (:problems sub))))))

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
  [problems]
  {:config p/default-config :files p/default-files :spar spar/defaults :problems problems})

(defn check
  "The settings in `text`, the file's text, or `nil` when there is no file.
  Returns `{:config :files :spar :problems}`: the checked `:theme`, `:files` and BareSpar's
  settings, each over its defaults, and a vector of problem maps named by `:problem`, see
  [[problem-text]]."
  [text]
  (let [data (try (edn/read-string (or text "")) (catch Exception _ ::unreadable))]
    (cond
      (= ::unreadable data) (defaults [{:problem :not-edn}])
      (nil? data)           (defaults [])
      (not (map? data))     (defaults [{:problem :not-a-map}])
      :else                 (let [retired (filter #(contains? data %) (keys spar/retired))
                                  {:keys [value problems]} (check-map rules (apply dissoc data retired) [])
                                  settings (spar/settings (get value :spar {}))]
                              {:config   (merge p/default-config (:theme value))
                               :files    (merge p/default-files (:files value))
                               :spar     (:value settings)
                               :problems (-> (mapv spar/retired retired)
                                             (into problems)
                                             (into (:problems settings)))}))))

(defn- path-text
  "The keys of `path` as the file writes them, separated by spaces, with strings in quotes."
  [path]
  (str/join " " (map #(if (string? %) (pr-str %) (str %)) path)))

(defn problem-text
  "The sentence that tells the user about the problem `p`, one of the maps of [[check]]."
  [{:keys [owner problem path value must to by] :as p}]
  (if (= :spar owner)
    (spar/problem-text p)
    (case problem
      :not-edn     "config.edn is not valid EDN, so the defaults are used."
      :not-a-map   "config.edn must be a map, such as {:theme {:preset \"ocean\"}}, so the defaults are used."
      :unknown-key (str "Ignored the unknown key " (last path)
                        (when (next path) (str " under " (path-text (butlast path)))) " in config.edn.")
      :renamed     (str (path-text path) " in config.edn is called " to " now. It still works, but rename the key.")
      :superseded  (str "Ignored " (path-text path) " in config.edn, since its new name " by " is there too.")
      :invalid     (str "Ignored " (path-text path) " " (pr-str value) " in config.edn: it must be " must "."))))
