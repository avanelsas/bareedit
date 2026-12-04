(ns bare-edit.spar.transport
  "Sending a request to the model's API and reading its streamed reply.
  It is the one part of the assistant with effects. How the API is spoken to is the
  adapter's data, and what the stream means is read by [[bare-edit.spar.stream]]."
  (:require [bare-edit.spar.stream :as stream]
            [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io Closeable]))

(def retry-waits
  "How long to wait before each retry of a busy service, in milliseconds."
  [1000 3000])

(defn- busy?
  "Whether the HTTP `status` means the service is busy, for now.
  `busy` is the adapter's `{:statuses :from}`."
  [{:keys [statuses from]} status]
  (or (contains? statuses status) (<= from status 599)))

(defn problem-text
  "The sentence for a call that failed with the HTTP `status`, or with no answer when `nil`.
  `busy` says which statuses mean the service is busy, see [[busy?]], and `detail`, when
  given, is what the API said was wrong, see [[api-message]]."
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
  `error-path` is where the API puts it in its JSON, such as `[:error :message]`."
  [error-path text]
  (let [msg (try (get-in (json/parse-string (str text) true) error-path)
                 (catch Exception _ nil))]
    (when (and (string? msg) (not (str/blank? msg)))
      (str/trim msg))))

(defn headers
  "The HTTP headers of a request to the API that `adapter` speaks to, with the API key `key`.
  No key header goes when `key` is `nil`, and each `:header/name` of the adapter is a header."
  [adapter key]
  (into (cond-> {"content-type" "application/json"}
          key (assoc (:key-header adapter) (str (:key-prefix adapter) key)))
        (for [[k v] adapter :when (= "header" (namespace k))]
          [(name k) v])))

(defn- post!
  "Posts `body` with the API key `key` to `url`, as `adapter` says, and returns the response.
  Returns `{:cause message}` when there was no answer."
  [adapter url key body]
  (try
    (http/post url {:headers (headers adapter key)
                    :body    (json/generate-string body)
                    :as      :stream
                    :throw   false})
    (catch Exception e {:cause (or (ex-message e) (.getName (class e)))})))

(defn- read-stream!
  "Reads the events of the response body `in` into the atom `reading`, as `adapter` says.
  Calls `on-event` with each browser event, and stops early when `stopped?` gives true."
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
  A call that was `stopped?` ends with the reading so far, and any other fails."
  [e reading stopped?]
  (cond
    stopped?                  (assoc (stream/result reading) :stopped true)
    (:unreadable (ex-data e)) {:error "The reply could not be read." :cause (ex-message (or (ex-cause e) e))}
    :else                     {:error (problem-text nil nil) :cause (or (ex-message e) (.getName (class e)))}))

(defn next-step
  "What to do with an answer of the HTTP `status`, or with none when it is `nil`.
  `busy` is as for [[busy?]], `waits` are those left before a retry, and `stopped?` whether
  the call was stopped. Returns `:stopped`, `:read`, `[:retry ms]` or `:fail`."
  [busy status waits stopped?]
  (cond
    stopped?                                       :stopped
    (= 200 status)                                 :read
    (and status (busy? busy status) (seq waits))   [:retry (first waits)]
    :else                                          :fail))

(defn start!
  "Sends the request `body` and reads its reply on another thread, and returns a stop function.
  `on-event` gets each browser event as it arrives, and `on-done` once, with
  [[bare-edit.spar.stream/result]], `:stopped` when it was stopped, or `{:error sentence}`
  when the call failed. The other keys are `:adapter`, `:url`, `:key`, `:schema`,
  `:stream`, see [[bare-edit.spar.stream/start]], and `:waits`, [[retry-waits]] unless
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
