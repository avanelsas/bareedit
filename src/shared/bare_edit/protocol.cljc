(ns bare-edit.protocol
  "The messages between the browser and the server, as data, used by both sides.
  A request is `{:op :id ...}`, its reply is `{:id :status ...}`, and an event the server
  sends unasked is `{:event ...}`. Messages travel as EDN text."
  (:require [bare-edit.search :as search]
            [bare-edit.spar.protocol :as sp]
            [clojure.string :as str]
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as edn])))

(defn kind-for
  "The session kind for the file at `path`, or `nil` for a file that is not evaluated.
  It is `:clj` for `.clj` and `.cljc` files and `:cljs` for `.cljs` files."
  [path]
  (condp re-find (if (string? path) path "")
    #"\.cljs$"      :cljs
    #"\.cljc?$"     :clj
    nil))

(def close-wait-ms
  "How long the server waits, after the last page closes, before it stops, in milliseconds.
  A reload or a page that connects again comes within this time."
  30000)

(def syntax-tokens
  "The names of BareDOM's syntax colour tokens, which colour code in the theme.
  Token `:keyword` is the CSS variable `--x-color-syntax-keyword`."
  #{:comment :keyword :string :constant :function :type :tag})

(def ui-font-sizes
  "The sizes `:ui-font-size` may take, in pixels, from `:min` to `:max`."
  {:min 12 :max 24})

(def ruler-columns
  "The columns `:ruler` may take, from `:min` to `:max`, and the column it has by `:default`."
  {:min 40 :max 200 :default 80})

(def statuses
  "The closed set of reply statuses. A `:running` status exists only in the browser."
  #{:ok :error :conflict :interrupted :no-runtime :unavailable})

(defn version?
  "Whether `v` is a file version: a hash string, or `:absent` for a file not on disk."
  [v]
  (or (= :absent v) (string? v)))

(def kinds
  "The kinds a request or reply value may be, each as `{:valid? :words :example}`."
  {:string   {:valid? string?
              :words "a string" :example "src/a.clj"}
   :strings  {:valid? #(and (vector? %) (every? string? %))
              :words "a vector of strings" :example ["src/a.clj"]}
   :int      {:valid? int?
              :words "an integer" :example 1}
   :version  {:valid? version?
              :words "a version (a hash string or :absent)" :example :absent}
   :versions {:valid? #(and (map? %) (every? string? (keys %)) (every? version? (vals %)))
              :words "a map of path to version" :example {"src/a.clj" :absent}}
   :ns       {:valid? #(or (nil? %) (string? %))
              :words "a namespace name or nil" :example nil}
   :boolean  {:valid? boolean?
              :words "true or false" :example true}
   :query    {:valid? search/query?
              :words (str "a query (a map of " (str/join ", " (keys search/blank-query)) ")")
              :example search/blank-query}
   :keyword  {:valid? keyword?
              :words "a keyword" :example :talk}
   :map      {:valid? map?
              :words "a map" :example {}}})

(def absent-file
  "A file that is not on disk: no text, and the version `:absent`."
  {:file/text "" :file/version :absent})

(defn unless-known
  "The file `file`, `{:file/text :file/version}`, without its text when `known` is its version.
  The browser already holds the text of a version it names."
  [known {:file/keys [version] :as file}]
  (if (= known version) (dissoc file :file/text) file))

(def default-config
  "The look and feel when the settings name nothing: the preset `\"default\"`."
  {:preset "default"})

(def default-files
  "The settings of the file list when the settings file names none.
  `:show` names the folders git ignores whose files are listed anyway."
  {:show []})

(def ops
  "The operations, each with its request keys and their kinds, and its reply keys.
  The reply keys are those of an `:ok` reply, and `:optional` names the keys it may hold.
  BareSpar's operations are merged in, see [[bare-edit.spar.protocol/ops]]."
  (merge
   {:paths         {:request {}                                               :reply #{:paths :unreadable}}
    :read          {:request {:paths :strings :known :versions}               :reply #{:files}}
    :save          {:request {:path :string :text :string :version :version}  :reply #{:version}}
    :rename        {:request {:from :string :to :string :version :version}    :reply #{:version}}
    :delete        {:request {:path :string :files :strings :known :versions} :reply #{}}
    :eval          {:request {:path :string :ns :ns :line :int :code :string} :reply #{:out :err :value}}
    :load-file     {:request {:path :string :text :string}                    :reply #{:out :err :value}}
    :interrupt     {:request {:eval :int}                                     :reply #{}}
    :completions   {:request {:prefix :string :ns :ns}                        :reply #{:candidates}}
    :lookup        {:request {:path :string :sym :string :ns :ns}             :reply #{:info}}
    :dependencies  {:request {:path :string :sym :string :ns :ns}             :reply #{:dependencies}}
    :config        {:request {}                                               :reply #{:config :spar :problems}}
    :read-settings {:request {}                                               :reply #{:file}}
    :save-settings {:request {:text :string :version :version}                :reply #{:version}}
    :project       {:request {}                                               :reply #{:name}
                  :optional {:read-only :boolean}}
    :search        {:request {:query :query}                                  :reply #{:matches :more}}
    :git/changes   {:request {}                                               :reply #{:paths :diff :texts}}}
   sp/ops))

(def events
  "The events the server sends unasked.
  They are `:out` and BareSpar's, see [[bare-edit.spar.protocol/events]]."
  (into #{:out} sp/events))

;; ── Building messages ───────────────────────────────────────────────────────

(defn request
  "A request for the operation `op` with the id `id` and the request keys in `args`."
  [op id args]
  (assoc args :op op :id id))

(defn reply
  "A reply with `status` to the request with `id`, with `extra`, its reply keys or `:message`."
  ([id status] (reply id status {}))
  ([id status extra] (assoc extra :id id :status status)))

(defn failure
  "A reply with `status`, which is not `:ok`, to the request `id`, explained by `message`."
  [id status message]
  (reply id status {:message message}))

(defn event
  "An event of `kind`, such as `:out`, carrying the keys of `m`."
  [kind m]
  (assoc m :event kind))

;; ── Checking messages ───────────────────────────────────────────────────────

(defn request-problems
  "The problems with the incoming request `msg`, as sentences, or `nil` when it is well formed.
  It checks the request against [[ops]]."
  [{:keys [op id] :as msg}]
  (let [spec (get ops op)]
    (seq (cond-> []
           (not (map? msg))      (conj "A request must be a map.")
           (not (int? id))       (conj "A request needs an integer :id.")
           (not (keyword? op))   (conj "A request needs an :op keyword.")
           (and (keyword? op) (nil? spec)) (conj (str "Unknown operation " op "."))
           spec (into (for [[k kind] (sort (:request spec))
                            :let [{:keys [valid? words]} (kinds kind)]
                            :when (not (and (contains? msg k) (valid? (get msg k))))]
                        (str "Operation " op " needs " k ", " words ".")))))))

(defn reply-problems
  "The problems with `msg`, a reply to `op`, as sentences, or `nil` when it is well formed.
  It checks the reply against [[ops]]."
  [op {:keys [id status message] :as msg}]
  (seq (cond-> []
         (not (int? id))                        (conj "A reply needs the request's integer :id.")
         (not (contains? statuses status))      (conj (str "Unknown status " status "."))
         (and (not= :ok status) (not (string? message)))
         (conj "A reply that is not :ok needs a :message.")
         (= :ok status)
         (into (for [k (sort (get-in ops [op :reply]))
                     :when (not (contains? msg k))]
                 (str "An :ok reply to " op " needs " k ".")))
         (= :ok status)
         (into (for [[k kind] (sort (get-in ops [op :optional]))
                     :let [{:keys [valid? words]} (kinds kind)]
                     :when (and (contains? msg k) (not (valid? (get msg k))))]
                 (str "An :ok reply to " op " needs " k " to be " words "."))))))

;; ── Kinds and wire format ───────────────────────────────────────────────────

(defn kind
  "What `msg` is: `:request` (it has `:op`), `:event` (`:event`), `:reply` (`:id`), or `nil`."
  [msg]
  (cond (contains? msg :op)    :request
        (contains? msg :event) :event
        (contains? msg :id)    :reply))

(defn encode
  "The message `msg` as EDN text."
  [msg]
  (pr-str msg))

(defn decode
  "The message in the EDN text `s`, or `nil` when `s` is not EDN."
  [s]
  (try (edn/read-string s)
       (catch #?(:clj Exception :cljs :default) _ nil)))
