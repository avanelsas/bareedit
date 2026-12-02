(ns bare-edit.assistant.stream
  "Reading the model's streamed reply, as pure functions: events in, values out.
  The API sends server-sent events, each already parsed into a map with keyword keys.
  [[step]] takes the reading so far and one event, and returns the next reading and the
  events for the browser. [[result]] turns the last reading into what the call's reply
  holds. Nothing here holds a connection or does I/O, so recorded streams test it."
  (:require [bare-edit.assistant.json :as json]
            [clojure.string :as str]))

(defn start
  "The reading before the first event, of a reply in the shape `schema`, streamed as `spec`.
  `spec` is the recipe's `:stream`: a list of `{:key :send :event :started}`, one for each
  top-level key the page sees while the reply arrives. `:send` is `:complete` to send the
  value once it is complete, `:growing` to send a string in pieces as it grows, or
  `:items` to send each item of a list once it is complete. `:event` names the event, and
  its last part names the key the value travels under. `:started`, when there, names an
  event sent once, as soon as the value begins."
  [spec schema]
  {:spec   spec
   :schema schema
   :blocks (sorted-map)
   :shown  {}})

(defn- usage
  "The usage the API reports in `u`, under the keys the prices use.
  The cache writes are split by how long they live."
  [u]
  (let [written (get u :cache_creation_input_tokens 0)
        hour (get-in u [:cache_creation :ephemeral_1h_input_tokens] 0)]
    {:input          (get u :input_tokens 0)
     :cache-read     (get u :cache_read_input_tokens 0)
     :cache-write    (- written hour)
     :cache-write-1h hour
     :output         (get u :output_tokens 0)}))

(defn- start-block
  "A content block as it starts, from the API's `block`."
  [block]
  (case (:type block)
    "text"     {:type "text" :text ""}
    "thinking" {:type "thinking" :thinking "" :signature ""}
    block))

(defn- payload
  "The key a value travels under in the event `event`: the last part of its name."
  [event]
  (keyword (name event)))

(defn- key-events
  "The events for the key that `entry` describes, from the reply read so far, `read`.
  `shown` says what was already sent of it. A complete value, or an item, is sent only
  when it fits its part of the reply's schema `schema`. Returns `[shown events problem]`,
  with `problem` naming a value that did not fit, or `nil`."
  [shown {:keys [key send event started]} {:keys [complete growing items] :as read} schema]
  (let [begun? (contains? (:started read) key)
        [shown first-events] (if (and started begun? (not (:started? shown)))
                               [(assoc shown :started? true) [{:event started}]]
                               [shown []])]
    (case send
      :complete (let [v (get complete key)
                      fits? (json/valid? (get-in schema [:properties key]) v)]
                  (if (and (contains? complete key) (not (:sent? shown)))
                    [(assoc shown :sent? true)
                     (cond-> first-events (and fits? (some? v)) (conj {:event event (payload event) v}))
                     (when-not fits? (str "The reply's " (name key) " does not have the expected shape."))]
                    [shown first-events nil]))
      :growing  (let [so-far (str (or (get complete key) (get growing key) ""))
                      chars (get shown :chars 0)]
                  (if (> (count so-far) chars)
                    [(assoc shown :chars (count so-far))
                     (conj first-events {:event event (payload event) (subs so-far chars)})
                     nil]
                    [shown first-events nil]))
      :items    (let [all (get items key [])
                      n (get shown :items 0)
                      fresh (drop n all)
                      fits? #(json/valid? (get-in schema [:properties key :items]) %)]
                  [(assoc shown :items (max n (count all)))
                   (into first-events (for [it fresh :when (fits? it)] {:event event (payload event) it}))
                   (when-not (every? fits? fresh)
                     (str "An item of the reply's " (name key) " does not have the expected shape."))]))))

(defn- reply-events
  "The events that the reply `text` so far adds, for every key of `spec`, in its order.
  `shown` says what was already sent, and `schema` is the reply's schema. Returns
  `[shown events problems]`."
  [spec schema shown text]
  (let [read (json/partial-json text)]
    (reduce (fn [[shown events problems] entry]
              (let [[s evs problem] (key-events (get shown (:key entry) {}) entry read schema)]
                [(assoc shown (:key entry) s) (into events evs) (cond-> problems problem (conj problem))]))
            [shown [] []]
            spec)))

(defn- text-added
  "The reading `st` after `piece` was added to the text block at `i`, and the events."
  [st i piece]
  (let [st (update-in st [:blocks i :text] str piece)
        text (get-in st [:blocks i :text])
        [shown events problems] (reply-events (:spec st) (:schema st) (:shown st) text)]
    [(cond-> (assoc st :shown shown) (seq problems) (assoc :problem (first problems))) events]))

(defn- text-ended
  "The reading `st` after the text block at `i` ended, and its events, which are none.
  The whole reply is read and checked against the schema."
  [st i]
  (let [text (get-in st [:blocks i :text])
        value (try (json/parse text) (catch Exception _ ::not-json))]
    (cond
      (or (= ::not-json value) (not (json/valid? (:schema st) value)))
      [(assoc st :problem (str "The reply does not have the expected shape: " (subs text 0 (min 200 (count text)))))
       []]

      (contains? st :value)
      [st []]

      :else
      [(assoc st :value value) []])))

(defn step
  "The reading after the API event `ev`, and its browser events, as `[reading events]`.
  `st` is the reading so far, see [[start]]."
  [st ev]
  (let [i (:index ev)
        d (:delta ev)]
    (case (:type ev)
      "message_start"       [(assoc st :usage (usage (get-in ev [:message :usage]))) []]
      "content_block_start" [(assoc-in st [:blocks i] (start-block (:content_block ev))) []]
      "content_block_delta" (case (:type d)
                              "text_delta"      (text-added st i (:text d))
                              "thinking_delta"  [(update-in st [:blocks i :thinking] str (:thinking d)) []]
                              "signature_delta" [(update-in st [:blocks i :signature] str (:signature d)) []]
                              [st []])
      "content_block_stop"  (if (= "text" (get-in st [:blocks i :type]))
                              (text-ended st i)
                              [st []])
      "message_delta"       [(-> st
                                 (assoc :stop-reason (get-in ev [:delta :stop_reason]))
                                 (assoc-in [:usage :output] (get-in ev [:usage :output_tokens] 0)))
                             []]
      "error"               [(assoc st :problem (str "The API reported an error: "
                                                     (or (get-in ev [:error :message]) "unknown")))
                             []]
      [st []])))

(defn data-line
  "The JSON text of the server-sent event line `line`, or `nil` for any other line."
  [line]
  (when (str/starts-with? line "data: ")
    (subs line 6)))

(defn- stop-reason
  "Why the reply ended, from the stop reason `reason` the API gave.
  It is `:limit` when the reply reached the most tokens it may give, `nil` when the API
  gave no reason, and `:end` for any other reason."
  [reason]
  (case reason
    nil          nil
    "max_tokens" :limit
    :end))

(defn result
  "What the call's reply holds, from the last reading `st`.
  Returns `{:value :answered :usage :stop-reason}`, and `:problem` when the reply could not
  be read. `:answered` is `{:role :assistant :text :provider-data}`: `:text` the text of
  the reply, and `:provider-data` `{:content}`, the content blocks exactly as the API
  returned them, to send again in later calls. `:stop-reason` is `:end`, `:limit` or
  `nil`."
  [st]
  (let [blocks (vec (vals (:blocks st)))]
    (cond-> {:value       (:value st)
             :answered    {:role          :assistant
                           :text          (apply str (keep #(when (= "text" (:type %)) (:text %)) blocks))
                           :provider-data {:content blocks}}
             :usage       (or (:usage st) {})
             :stop-reason (stop-reason (:stop-reason st))}
      (:problem st) (assoc :problem (:problem st)))))
