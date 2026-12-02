(ns bare-edit.assistant.transport
  "Sending a request to the model's API and reading its streamed reply.
  This is the one part of the assistant with effects: HTTP, waiting between retries, and
  stopping a reply. How the API is spoken to is the adapter's data, such as
  [[bare-edit.assistant.anthropic/adapter]], and what the stream means is read by
  [[bare-edit.assistant.stream]]."
  (:require [bare-edit.assistant.stream :as stream]
            [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io Closeable]))

(def retry-waits
  "How long to wait before each retry of a busy service, in milliseconds."
  [1000 3000])

(defn- busy?
  "Whether the HTTP `status` means the service is busy for now, so a retry may work.
  `busy` is the adapter's `{:statuses :from}`: the statuses that mean so, and the status
  from which on every status below 600 does."
  [{:keys [statuses from]} status]
  (or (contains? statuses status) (<= from status 599)))

(defn problem-text
  "The sentence for a call that failed with the HTTP `status`.
  A `status` of `nil` means there was no answer at all. `busy` says which statuses mean the
  service is busy, see [[busy?]]. `detail`, when given, is what the API said was wrong, see
  [[api-message]]. It ends the sentence for a status the editor has no words of its own
  for, and follows the sentence for a busy service, since a service may call itself busy
  for a reason a wait does not change, such as an account with no credit left."
  ([busy status] (problem-text busy status nil))
  ([busy status detail]
   (cond
     (nil? status)       "Could not reach the API."
     (= 401 status)      "The API key was not accepted."
     (busy? busy status) (cond-> "The service is busy. Try again in a moment."
                           detail (str " The API said: " detail))
     detail              (str "The API answered with status " status ": " detail)
     :else               (str "The API answered with status " status "."))))

(defn api-message
  "What the API said was wrong, from the body `text` of an answer that is not 200, or `nil`.
  `error-path` is where the API puts it in the JSON of its answer, such as
  `[:error :message]`. A body that is not JSON, such as plain text, gives `nil`."
  [error-path text]
  (let [msg (try (get-in (json/parse-string (str text) true) error-path)
                 (catch Exception _ nil))]
    (when (and (string? msg) (not (str/blank? msg)))
      (str/trim msg))))

(defn headers
  "The HTTP headers of a request to the API that `adapter` speaks to, with the API key `key`.
  The key goes under the adapter's `:key-header`, after its `:key-prefix`, and no key
  header goes when `key` is `nil`. Each key `:header/name` of the adapter gives the header
  `name`."
  [adapter key]
  (into (cond-> {"content-type" "application/json"}
          key (assoc (:key-header adapter) (str (:key-prefix adapter) key)))
        (for [[k v] adapter :when (= "header" (namespace k))]
          [(name k) v])))

(defn- post!
  "Posts `body` with the API key `key` to `url`, as `adapter` says, and returns the response.
  The response body is a stream of server-sent events. Returns `{:cause message}` when
  there was no answer, with the exception's message."
  [adapter url key body]
  (try
    (http/post url {:headers (headers adapter key)
                    :body    (json/generate-string body)
                    :as      :stream
                    :throw   false})
    (catch Exception e {:cause (or (ex-message e) (.getName (class e)))})))

(defn- read-stream!
  "Reads the events of the response body `in` into the atom `reading`, as `adapter` says.
  Calls `on-event` with each browser event. Stops early when `stopped?` gives true, and at
  the adapter's `:done` line when it names one. The atom holds the reading so far, also
  when the stream is cut off."
  [adapter in reading on-event stopped?]
  (with-open [r (io/reader in)]
    (doseq [line (line-seq r)
            :while (not (stopped?))
            :let [data (stream/data-line line)]
            :while (not (and data (= (:done adapter) (str/trim data))))
            :when data]
      (let [ev (try (json/parse-string data true)
                    (catch Exception e
                      (throw (ex-info "An event of the reply is not JSON." {:unreadable true} e))))
            [st events] (stream/event @reading adapter ev)]
        (reset! reading st)
        (run! on-event events)))))

(defn- cut-off
  "What a call ends with when reading its reply threw `e`, given the `reading` so far.
  When `stopped?` is true, the call was stopped, and the reading so far is its result.
  Otherwise it failed, and says whether the reply was cut off or could not be read, with
  the exception's message as `:cause`."
  [e reading stopped?]
  (cond
    stopped?                  (assoc (stream/result reading) :stopped true)
    (:unreadable (ex-data e)) {:error "The reply could not be read." :cause (ex-message (or (ex-cause e) e))}
    :else                     {:error (problem-text nil nil) :cause (or (ex-message e) (.getName (class e)))}))

(defn next-step
  "What to do with an answer of the HTTP `status`, or with none when it is `nil`.
  `busy` says which statuses mean the service is busy, see [[busy?]]. `waits` are those
  left before a retry, and `stopped?` whether the call was stopped. Returns `:stopped`
  when it was, `:read` to read the stream, `[:retry ms]` to wait and send again, or
  `:fail`. A busy service is tried again while waits are left. The sentence of a failure
  is [[problem-text]], once the API has said why in the body of its answer."
  [busy status waits stopped?]
  (cond
    stopped?                                       :stopped
    (= 200 status)                                 :read
    (and status (busy? busy status) (seq waits))   [:retry (first waits)]
    :else                                          :fail))

(defn start!
  "Sends the request `body` and reads its reply on another thread.
  `on-event` is called with each browser event as it arrives, and `on-done` once, with
  [[stream/result]] and `:stopped` when it was stopped, or with `{:error sentence}` when
  the call failed, and `:cause` when there was no answer. What to do with each answer is
  [[next-step]]. A busy service is tried again after each of `:waits`, but only before
  any of the reply has arrived. A call stopped while it waits is not sent again. Returns a
  function that stops the call: it closes the stream, and the reading so far is the result.

  `opts` holds `:adapter`, which says how the API is spoken to, `:url`, `:key`, `:body`,
  `:schema` (the reply's schema), `:stream` (the recipe's stream description, see
  [[stream/start]]), `:on-event`, `:on-done`, and `:waits`, [[retry-waits]] unless
  given."
  [{:keys [adapter url key body schema stream on-event on-done waits] :or {waits retry-waits}}]
  (let [stopped (atom false)
        open (atom nil)]
    (future
      (loop [waits waits]
        (let [resp (if @stopped {} (post! adapter url key body))
              step (next-step (:busy adapter) (:status resp) waits @stopped)]
          (cond
            (= :read step)
            (let [in (:body resp)
                  reading (atom (stream/start stream schema))]
              (reset! open in)
              (on-done (try (read-stream! adapter in reading on-event #(deref stopped))
                            (cond-> (stream/result @reading) @stopped (assoc :stopped true))
                            (catch Exception e (cut-off e @reading @stopped)))))

            (= :stopped step)
            (do (when-let [b (:body resp)] (.close ^Closeable b))
                (on-done (assoc (stream/result (stream/start stream schema)) :stopped true)))

            (= :fail step)
            ;; the API says in the body why it refused, so that is read before it is closed
            (let [detail (when-let [b (:body resp)]
                           (with-open [^Closeable b b]
                             (api-message (:error-path adapter) (try (slurp b) (catch Exception _ nil)))))]
              (on-done (cond-> {:error (problem-text (:busy adapter) (:status resp) detail)}
                         (:cause resp) (assoc :cause (:cause resp)))))

            :else
            (do (Thread/sleep (long (second step)))
                (recur (rest waits)))))))
    (fn stop! []
      (reset! stopped true)
      (some-> ^Closeable @open (.close)))))
