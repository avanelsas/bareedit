(ns bare-edit.assistant.transport
  "Sending a request to the model's API and reading its streamed reply.
  This is the one part of the assistant with effects: HTTP, waiting between retries, and
  stopping a reply. What the stream means is read by [[bare-edit.assistant.stream]]."
  (:require [bare-edit.assistant.stream :as stream]
            [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io Closeable]))

(def api-url
  "The address of the model's messages API."
  "https://api.anthropic.com/v1/messages")

(def api-version
  "The version of the API the requests are written for."
  "2026-10-21")

(def ^:private beta
  "The beta features the requests use: fallbacks when a model declines."
  "server-side-fallback-2026-07-01")

(def retry-waits
  "How long to wait before each retry of a busy service, in milliseconds."
  [1000 3000])

(defn- busy?
  "Whether the HTTP `status` means the service is busy for now, so a retry may work."
  [status]
  (or (= 429 status) (= 529 status) (<= 500 status 599)))

(defn problem-text
  "The sentence for a call that failed with the HTTP `status`.
  A `status` of `nil` means there was no answer at all. `detail`, when given, is what the
  API said was wrong, see [[api-message]], and ends the sentence for a status the editor
  has no words of its own for."
  ([status] (problem-text status nil))
  ([status detail]
   (cond
     (nil? status)   "Could not reach the API."
     (= 401 status)  "The API key was not accepted."
     (busy? status)  "The service is busy. Try again in a moment."
     detail          (str "The API answered with status " status ": " detail)
     :else           (str "The API answered with status " status "."))))

(defn api-message
  "What the API said was wrong, from the body `text` of an answer that is not 200, or `nil`.
  The API answers an error with `{\"error\": {\"type\": ..., \"message\": ...}}`. A body that
  is not that, such as plain text, gives `nil`."
  [text]
  (let [msg (try (get-in (json/parse-string (str text) true) [:error :message])
                 (catch Exception _ nil))]
    (when (and (string? msg) (not (str/blank? msg)))
      (str/trim msg))))

(defn- post!
  "Posts `body` with the API key `key` to `url`, and returns the response.
  The response body is a stream of server-sent events. Returns `{:cause message}` when
  there was no answer, with the exception's message."
  [url key body]
  (try
    (http/post url {:headers {"x-api-key"         key
                              "anthropic-version" api-version
                              "anthropic-beta"    beta
                              "content-type"      "application/json"}
                    :body    (json/generate-string body)
                    :as      :stream
                    :throw   false})
    (catch Exception e {:cause (or (ex-message e) (.getName (class e)))})))

(defn- read-stream!
  "Reads the events of the response body `in` into the atom `reading`.
  Calls `on-event` with each browser event. Stops early when `stopped?` gives true. The atom holds the
  reading so far, also when the stream is cut off."
  [in reading on-event stopped?]
  (with-open [r (io/reader in)]
    (doseq [line (line-seq r)
            :while (not (stopped?))
            :let [data (stream/data-line line)]
            :when data]
      (let [ev (try (json/parse-string data true)
                    (catch Exception e
                      (throw (ex-info "An event of the reply is not JSON." {:unreadable true} e))))
            [st events] (stream/step @reading ev)]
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
    :else                     {:error (problem-text nil) :cause (or (ex-message e) (.getName (class e)))}))

(defn next-step
  "What to do with an answer of the HTTP `status`, or with none when it is `nil`.
  `waits` are those left before a retry, and `stopped?` whether the call was stopped.
  Returns `:stopped` when it was, `:read` to read the stream, `[:retry ms]` to wait and
  send again, or `[:fail sentence]`. A busy service is tried again while waits are left."
  [status waits stopped?]
  (cond
    stopped?                                   :stopped
    (= 200 status)                             :read
    (and status (busy? status) (seq waits))    [:retry (first waits)]
    :else                                      [:fail (problem-text status)]))

(defn start!
  "Sends the request `body` and reads its reply on another thread.
  `on-event` is called with each browser event as it arrives, and `on-done` once, with
  [[stream/result]] and `:stopped` when it was stopped, or with `{:error sentence}` when
  the call failed, and `:cause` when there was no answer. What to do with each answer is
  [[next-step]]. A busy service is tried again after each of `:waits`, but only before
  any of the reply has arrived. A call stopped while it waits is not sent again. Returns a
  function that stops the call: it closes the stream, and the reading so far is the result.

  `opts` holds `:url`, `:key`, `:body`, `:stream` (the recipe's stream description, see
  [[stream/start]]), `:on-event`, `:on-done`, and `:waits`, [[retry-waits]] unless
  given. The reply's schema is the one in `body`."
  [{:keys [url key body stream on-event on-done waits] :or {waits retry-waits}}]
  (let [stopped (atom false)
        open (atom nil)
        schema (get-in body [:output_config :format :schema])]
    (future
      (loop [waits waits]
        (let [resp (if @stopped {} (post! url key body))
              step (next-step (:status resp) waits @stopped)]
          (cond
            (= :read step)
            (let [in (:body resp)
                  reading (atom (stream/start stream schema))]
              (reset! open in)
              (on-done (try (read-stream! in reading on-event #(deref stopped))
                            (cond-> (stream/result @reading) @stopped (assoc :stopped true))
                            (catch Exception e (cut-off e @reading @stopped)))))

            (= :stopped step)
            (do (when-let [b (:body resp)] (.close ^Closeable b))
                (on-done (assoc (stream/result (stream/start stream schema)) :stopped true)))

            (= :retry (first step))
            (do (Thread/sleep (long (second step)))
                (recur (rest waits)))

            :else
            ;; the API says in the body why it refused, so that is read before it is closed
            (let [detail (when-let [b (:body resp)]
                           (with-open [^Closeable b b]
                             (api-message (try (slurp b) (catch Exception _ nil)))))]
              (on-done (cond-> {:error (problem-text (:status resp) detail)}
                         (:cause resp) (assoc :cause (:cause resp)))))))))
    (fn stop! []
      (reset! stopped true)
      (some-> ^Closeable @open (.close)))))
