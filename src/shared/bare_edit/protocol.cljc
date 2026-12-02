(ns bare-edit.protocol
  "The messages between the browser and the server, as data, used by both sides.
  A request is `{:op :id ...}`, its reply is `{:id :status ...}`, and an event the server
  sends unasked is `{:event ...}`. Messages travel as EDN text."
  (:require [bare-edit.search :as search]
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as edn])))

(defn kind-for
  "The session kind for the file at `path`, or `nil` for a file that is not evaluated.
  A `path` that is not a string, such as the settings file's `:settings`, is not evaluated.
  It is `:clj` for `.clj` and `.cljc` files and `:cljs` for `.cljs` files. A `.cljc` file
  goes to Clojure, and its reader conditionals take their `:clj` branch."
  [path]
  (condp re-find (if (string? path) path "")
    #"\.cljs$"      :cljs
    #"\.cljc?$"     :clj
    nil))

(def close-wait-ms
  "How long the server waits, after the last page closes, before it stops, in milliseconds.
  A reload closes the page's connection and opens a new one, which comes within this time
  and keeps the server running. So does a page that connects again after its connection
  was lost, as when the computer sleeps. The page's tries to connect again last longer
  than this, see [[bare-edit.steps/reconnect-delays-ms]], and both sides read it here."
  30000)

(def syntax-tokens
  "The names of BareDOM's syntax colour tokens, which colour code in the theme.
  The look and feel may override each, and the editor colours code with them. Token
  `:keyword` is the CSS variable `--x-color-syntax-keyword`."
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
  "The kinds a request or reply value may be, each as `{:valid? :words :example}`.
  `:valid?` is the predicate a value of the kind passes, `:words` name the kind in a problem,
  and `:example` is a value of the kind."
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
              :words "a query (a map of :text, :case, :regexp and :word)" :example search/blank-query}
   :keyword  {:valid? keyword?
              :words "a keyword" :example :talk}
   :map      {:valid? map?
              :words "a map" :example {}}})

(defn unless-known
  "The file `disk`, `{:text :version}`, without its `:text` when `known` is its version.
  This is what a `:read` reply gives for each path: the browser already holds the text of a
  version it names in `:known`, so only the version is sent."
  [known {:keys [version] :as disk}]
  (if (= known version) (dissoc disk :text) disk))

(def default-config
  "The look and feel when the settings name nothing: the preset `\"default\"`.
  The fonts are then the preset's own."
  {:preset "default"})

(def default-files
  "The settings of the file list when the settings file names none.
  `:show` names the folders git ignores whose files are listed anyway, as entries of
  [[bare-edit.folders/rule]]."
  {:show []})

(def default-assistant
  "The assistant's settings when the settings file names none.
  `:provider` names the entry of `:providers` the calls go to. Each entry names its
  `:adapter`, the way its API is spoken to, and its `:model`. `:key-env` names the
  environment variable that holds the API key, never the key. `:options` are the
  adapter's own, such as the effort. `:prices` are dollars per million tokens, by model,
  for each kind of token. `:never-send` names the files never sent to the model, as globs
  matched against a file's name, see [[bare-edit.assistant.privacy/never-send]]."
  {:provider   "anthropic"
   :providers  {"anthropic" {:adapter :anthropic
                             :model   "claude-opus-5-5"
                             :key-env "ANTHROPIC_API_KEY"
                             :options {:effort "high" :cache-ttl "1h"}
                             :prices  {"claude-opus-5-5" {:input 4.00 :output 20.00 :cache-read 0.20
                                                          :cache-write 5.00 :cache-write-1h 8.00}}}}
   :never-send [".env" ".env.*" "*.pem" "*.key" "*credentials*" "*secret*"
                "id_rsa*" "id_ed25519*" "id_ecdsa*" "id_dsa*" "*.p12" "*.pfx" "*.jks" "*.keystore"
                ".netrc" ".npmrc" ".pgpass" "*.kdbx"]})

(def ops
  "The operations, each with its request keys and their kinds, and its reply keys.
  The reply keys are those of a reply whose status is `:ok`. `:optional` names the keys an
  `:ok` reply may hold, each with its kind. A `:project` reply holds `:read-only` `true`
  when the project's files cannot be changed. A `:search` request holds a query,
  see [[bare-edit.search/query?]], and its reply gives what [[bare-edit.search/found]] gives."
  {:paths       {:request {}                                             :reply #{:paths :unreadable}}
   :read        {:request {:paths :strings :known :versions}             :reply #{:files}}
   :save        {:request {:path :string :text :string :version :version} :reply #{:version}}
   :rename      {:request {:from :string :to :string :version :version}  :reply #{:version}}
   :eval        {:request {:path :string :ns :ns :line :int :code :string} :reply #{:out :err :value}}
   :load-file   {:request {:path :string :text :string}                  :reply #{:out :err :value}}
   :interrupt   {:request {:eval :int}                                   :reply #{}}
   :completions {:request {:prefix :string :ns :ns}                      :reply #{:candidates}}
   :lookup      {:request {:path :string :sym :string :ns :ns}           :reply #{:info}}
   :config      {:request {}                                             :reply #{:config :assistant :problems}}
   :read-settings {:request {}                                           :reply #{:text :version}}
   :save-settings {:request {:text :string :version :version}            :reply #{:version}}
   :project     {:request {}                                             :reply #{:name}
                 :optional {:read-only :boolean}}
   :search      {:request {:query :query}
                 :reply #{:matches :more}}
   :assistant/call {:request {:assistant :keyword :recipe :keyword :parts :map :provider :map}
                    :reply #{:value :asked :answered :model :usage :stop-reason :sent}}
   :scratch-ns   {:request {:path :string :text :string}                :reply #{:ns :form}}
   :git/changes  {:request {}                                         :reply #{:paths :diff :texts}}
   :assistant/stop {:request {:call :int}                                :reply #{}}})

(def events
  "The events the server sends unasked.
  The events of the assistant each hold the `:call` they belong to, the id of
  its `:assistant/call` request: `:assistant/move` with `:move`, `:assistant/text` with the
  next piece of `:text`, `:assistant/suggestion-follows`, `:assistant/suggestion` with
  `:suggestion`, and `:assistant/point` with `:point`."
  #{:out :assistant/move :assistant/text :assistant/suggestion-follows
    :assistant/suggestion :assistant/point})

;; ── Building messages ───────────────────────────────────────────────────────

(defn request
  "A request for the operation `op` with the id `id` and the request keys in `args`."
  [op id args]
  (assoc args :op op :id id))

(defn reply
  "A reply with `status` to the request with `id`.
  `extra` holds the reply keys, or `:message` when the status is not `:ok`."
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
  It checks the `:op`, the integer `:id`, and the request keys [[ops]] gives for the
  operation, with their kinds."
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
  It checks the integer `:id`, the `:status`, the `:message` of a reply that is not `:ok`,
  and the reply keys of an `:ok` reply, with the kind of each optional key it holds."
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
  "What `msg` is: `:request` (it has `:op`), `:event` (`:event`) or `:reply` (`:id`).
  Returns `nil` for anything else."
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
