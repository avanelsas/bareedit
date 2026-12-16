(ns bare-edit.spar.server
  "BareSpar's half of the server, and the seam with BareEdit's server.
  BareEdit's server hands every operation of [[bare-edit.spar.protocol/ops]] to [[handle]],
  with BareSpar's state from [[start]] and a context, which is the whole seam:

  - `:page`, the page that asked, used only as a key
  - `:settings`, BareSpar's settings as read when the request arrived
  - `:reply!`, a function of `id`, `status` and reply keys, which answers the request
  - `:event!`, a function of an event's kind and its keys, which sends it to the page
  - `:resolve`, a function from a project path to its file, or `nil` outside the project
  - `:paths`, a function that lists the project's files
  - `:getenv`, a function from an environment variable's name to its value
  - `:record!`, a function of a call's spend, which keeps it, see [[bare-edit.spar.spend/entry]]"
  (:require [bare-edit.spar.adapters :as adapters]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.config :as config]
            [bare-edit.spar.context :as context]
            [bare-edit.spar.index :as index]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.spend :as spend]
            [bare-edit.spar.transport :as transport]
            [clojure.string :as str]))

(defn start
  "BareSpar's state on the server, made once when it starts, `{:calls :index :data}`.
  `:calls` is an atom of the running calls, by page and id, `:index` the cache of the
  project's readings, see [[bare-edit.spar.index/new-cache]], and `:data` what requests
  are built from."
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
  The answer holds the newest turn `asked` and the `body` that was sent."
  [reply! id asked body r]
  (if (:error r)
    (reply! id :error (cond-> {:message (:error r)} (:cause r) (assoc :cause (:cause r))))
    (reply! id :ok (assoc (select-keys r [:value :answered :model :usage :stop-reason :stopped :problem])
                          :asked asked
                          :sent body))))

(defn- start-call!
  "Starts the call that the page in `ctx` asked for in `req`, in `spar`'s state.
  The call is made with the request `built`, sent with the API key `key` and streamed as
  `stream`. The request's `:id` gets the reply, and the call is among the running calls, by
  its `:call`, until it ends. Once it is answered, its spend goes to the context's `:record!`."
  [spar {:keys [page reply! event! record!]} {:keys [id call] :as req} built key stream]
  (let [stop (promise)
        k [page call]
        {:keys [request asked]} built
        adapter (get adapters/by-name (get-in request [:provider :adapter]))
        body ((:body adapter) adapter request)]
    (swap! (:calls spar) assoc k #((deref stop)))
    (deliver stop (transport/start!
                   {:adapter  adapter
                    :url      (get-in request [:provider :url])
                    :key      key
                    :body     body
                    :schema   (:schema request)
                    :stream   stream
                    :on-event #(event! (:event %) (assoc (dissoc % :event) :call call))
                    :on-done  (fn [r]
                                (swap! (:calls spar) dissoc k)
                                (answer! reply! id asked body r)
                                (some-> (spend/entry (java.util.Date.) req (:provider request) r)
                                        record!))}))))

(defmulti handle
  "Answers BareSpar's request `req`, with BareSpar's state `spar` and the context `ctx`.
  It answers through `:reply!`, now or later, and what it returns is not used. An unknown
  request is answered `:unavailable`."
  (fn [_spar _ctx req] (:op req)))

(defmethod handle :default [_spar {:keys [reply!]} {:keys [id op]}]
  (reply! id :unavailable {:message (str "Operation " op " is not available yet.")}))

(defn refusal
  "Why the call `req` may not be made, as `[status message]`, or `nil` when it may.
  `data` is what requests are built from, `settings` BareSpar's settings now, and
  `resolve` and `getenv` the context's. The first reason that holds is given."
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
                              {:keys [id assistant recipe parts provider] :as req}]
  (let [data @(:data spar)
        never-send (:never-send settings)]
    (if-let [[status message] (refusal data settings resolve getenv req)]
      (reply! id status {:message message})
      (let [read-text (context/reader resolve (:buffers parts))
            project {:paths (when (assistants/levels? assistant) (paths))
                     :cache (:index spar)}
            built (request/build assistant recipe
                                 (context/fill parts assistant read-text never-send project
                                               (request/wanted (get-in data [:recipes assistant recipe])
                                                               (:requested parts)))
                                 provider data)]
        (if (:missing built)
          (reply! id :error {:message (str "The call lacks the parts " (str/join ", " (:missing built)) ".")})
          (start-call! spar ctx req built (api-key getenv provider) (get-in data [:recipes assistant recipe :stream])))))))

(defmethod handle :spar/stop [spar {:keys [page reply!]} {:keys [id] :as req}]
  (when-let [stop! (get @(:calls spar) [page (:call req)])]
    (stop!))
  (reply! id :ok {}))

(def ^:private suffix-chars
  "The characters of the random part of a run's scratch namespace."
  "abcdefghijkmnpqrstuvwxyz23456789")

(defn- run-suffix
  "The end of the name of the scratch namespace for a run of the experiment `experiment`.
  It holds a random part, so no two runs share a namespace in the developer's REPL."
  [experiment]
  (str "experiment-" experiment "-" (apply str (repeatedly 5 #(rand-nth suffix-chars)))))

(defmethod handle :spar/scratch-ns [_spar {:keys [reply!]} {:keys [id path text experiment repl]}]
  (let [{:keys [problem] :as r} (index/reading path text)]
    (if (or problem (nil? (:ns r)))
      (reply! id :error {:message (str "Could not read the namespace of " path ".")})
      (reply! id :ok (index/scratch-ns r (when (sp/removes-namespaces repl) (run-suffix experiment)))))))

(defn close!
  "Stops every call to the model that the page `page` started, in `spar`'s state.
  BareEdit's server calls it when the page's connection closes."
  [spar page]
  (doseq [[[p _] stop!] @(:calls spar) :when (= p page)]
    (stop!)))
