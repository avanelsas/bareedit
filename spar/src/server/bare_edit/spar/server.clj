(ns bare-edit.spar.server
  "BareSpar's half of the server, and the seam with BareEdit's server.
  BareEdit's server hands every operation that [[bare-edit.spar.protocol/ops]] lists to
  [[handle]], with BareSpar's state from [[start]] and a context made for the request. The context is the whole seam:

  - `:page`, the page that asked, a value BareSpar only uses as a key
  - `:settings`, BareSpar's settings as read when the request arrived, a value, so one
    request works from one version of them
  - `:reply!`, a function of `id`, `status` and a map of reply keys, which answers the
    request `id`, with `:message` when the status is not `:ok`
  - `:event!`, a function of an event's kind and its keys, which sends it to the page
  - `:resolve`, a function from a project path to its file, or `nil` for a path outside
    the project, so BareSpar keeps to the project by BareEdit's own rule
  - `:paths`, a function that lists the project's files, called only by the assistants
    that need them, since the listing is costly
  - `:getenv`, a function from the name of an environment variable to its value
  - `:api-url`, for tests, an address that replaces every provider's API, or `nil`

  BareSpar answers only through `:reply!` and `:event!`, and requires no namespace of the
  editor. A call to the model answers later, and sends its events as they arrive."
  (:require [bare-edit.spar.adapters :as adapters]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.config :as config]
            [bare-edit.spar.context :as context]
            [bare-edit.spar.index :as index]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.transport :as transport]
            [clojure.string :as str]))

(defn start
  "BareSpar's state on the server, made once when it starts.
  It holds two places and one value. `:calls` is an atom of the running calls to the
  model, by page and id, so a call can be stopped. `:index` is an atom of the readings of
  the project's code, kept until a file's text changes, see [[index/new-cache]]. `:data` is
  the data requests are built from, read once when first needed. None of it is history:
  it is gone after a restart, and nothing is lost."
  []
  {:calls (atom {})
   :index (index/new-cache)
   :data  (delay (request/load-data))})

(defn api-key
  "The API key in the environment variable the provider entry `entry` names, or `nil`.
  An entry with no `:key-env` sends no key. The variable is read with `getenv`."
  [getenv entry]
  (when-let [var-name (:key-env entry)]
    (let [k (getenv var-name)]
      (when-not (str/blank? k) k))))

(defn key-ready?
  "Whether the provider entry `entry` can be called: it needs no key, or its key is set.
  The key is read as [[api-key]] reads it, with `getenv`."
  [getenv entry]
  (or (nil? (:key-env entry)) (some? (api-key getenv entry))))

(def settings-changed
  "The sentence for a call whose provider entry is no longer the one the settings file gives."
  "The settings changed since this call was made. They are read again, so try again.")

(defn- answer!
  "Answers the call `id` through `reply!` with the transport's result `r`.
  `asked` is the newest turn, and `body` the body that was sent. A failure keeps its
  `:cause`, when there is one."
  [reply! id asked body r]
  (if (:error r)
    (reply! id :error (cond-> {:message (:error r)} (:cause r) (assoc :cause (:cause r))))
    (reply! id :ok (assoc (select-keys r [:value :answered :model :usage :stop-reason :stopped :problem])
                          :asked asked
                          :sent body))))

(defn- start-call!
  "Starts the call `call` from the page in `ctx` with the request `built`, in `spar`'s state.
  The request `id` gets the reply. The call is named by `call`, BareSpar's key, in the
  running calls and in its events, so `:spar/stop` finds it by that key.
  The adapter the request's provider entry names makes the body from the neutral request.
  It is sent with the API key `key`, and streamed as `stream`, the recipe's stream
  description. The call is among the running calls before it starts, so even one that
  ends at once is added before it is removed. Its entry stops it once the transport has
  given its stop function."
  [spar {:keys [page reply! event! api-url]} id call built key stream]
  (let [stop (promise)
        k [page call]
        {:keys [request asked]} built
        adapter (get adapters/by-name (get-in request [:provider :adapter]))
        body ((:body adapter) adapter request)]
    (swap! (:calls spar) assoc k #((deref stop)))
    (deliver stop (transport/start!
                   {:adapter  adapter
                    :url      (or api-url (get-in request [:provider :url]))
                    :key      key
                    :body     body
                    :schema   (:schema request)
                    :stream   stream
                    :on-event #(event! (:event %) (assoc (dissoc % :event) :call call))
                    :on-done  (fn [r]
                                (swap! (:calls spar) dissoc k)
                                (answer! reply! id asked body r))}))))

(defmulti handle
  "Answers BareSpar's request `req`, with BareSpar's state `spar` and the context `ctx`.
  It answers through `:reply!` in `ctx`, now or later, and what it returns is not used.
  See the namespace for what `ctx` holds. A request BareSpar does not know is answered
  `:unavailable`."
  (fn [_spar _ctx req] (:op req)))

(defmethod handle :default [_spar {:keys [reply!]} {:keys [id op]}]
  (reply! id :unavailable {:message (str "Operation " op " is not available yet.")}))

(defn refusal
  "Why the call `req` may not be made, as `[status message]`, or `nil` when it may.
  `data` is the data requests are built from, `settings` BareSpar's settings now, and
  `resolve` and `getenv` the context's, see the namespace. A call is refused for a recipe
  `data` lacks, for a provider entry the settings no longer give, for a path outside the
  project or a file that is never sent, see [[context/refused]], and for a key that is
  not set. The first reason that holds is the one given."
  [data settings resolve getenv {:keys [assistant recipe parts provider]}]
  (let [[bad why] (context/refused resolve parts (:never-send settings))]
    (cond
      (nil? (get-in data [:recipes assistant recipe]))
      [:error (str "Unknown recipe: " assistant " " recipe)]
      (not (config/same-entry? provider (get-in settings [:providers (:name provider)])))
      [:conflict settings-changed]
      (= :outside why) [:error (str "Not a file in this project: " bad)]
      bad              [:error (str bad " is never sent: it matches " why ".")]
      (not (key-ready? getenv provider))
      [:unavailable (str "No API key. Set the environment variable " (:key-env provider)
                         " to your key, then start the editor again.")])))

(defmethod handle :spar/call [spar {:keys [settings reply! resolve paths getenv] :as ctx}
                              {:keys [id call assistant recipe parts provider] :as req}]
  (let [data @(:data spar)
        never-send (:never-send settings)]
    (if-let [[status message] (refusal data settings resolve getenv req)]
      (reply! id status {:message message})
      (let [read-text (context/reader resolve (:buffers parts))
            project {:paths (when (assistants/levels? assistant) (paths))
                     :cache (:index spar)}
            built (request/build assistant recipe
                                 (context/fill parts assistant read-text never-send project
                                               (get-in data [:recipes assistant recipe :parts]))
                                 provider data)]
        (if (:missing built)
          (reply! id :error {:message (str "The call lacks the parts " (str/join ", " (:missing built)) ".")})
          (start-call! spar ctx id call built (api-key getenv provider) (get-in data [:recipes assistant recipe :stream])))))))

(defmethod handle :spar/stop [spar {:keys [page reply!]} {:keys [id] :as req}]
  (when-let [stop! (get @(:calls spar) [page (:call req)])]
    (stop!))
  (reply! id :ok {}))

(defmethod handle :spar/scratch-ns [_spar {:keys [reply!]} {:keys [id path text]}]
  (let [{:keys [problem] :as r} (index/reading path text)]
    (if (or problem (nil? (:ns r)))
      (reply! id :error {:message (str "Could not read the namespace of " path ".")})
      (reply! id :ok (index/scratch-ns r)))))

(defn close!
  "Stops every call to the model that the page `page` started, in `spar`'s state.
  BareEdit's server calls it when the page's connection closes."
  [spar page]
  (doseq [[[p _] stop!] @(:calls spar) :when (= p page)]
    (stop!)))
