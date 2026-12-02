(ns bare-edit.assistant.stream
  "Reading the model's streamed reply, as pure functions: events in, values out.
  The API sends server-sent events, each already parsed into a map with keyword keys. An
  adapter's `:read` turns each into neutral pieces, see [[event]]. [[step]] takes the
  reading so far and one piece, and returns the next reading and the events for the
  browser. [[result]] turns the last reading into what the call's reply holds. Nothing
  here holds a connection or does I/O, so recorded streams test it."
  (:require [bare-edit.assistant.json :as json]
            [clojure.string :as str]))

(defn start
  "The reading before the first event, of a reply in the shape `schema`, streamed as `spec`.
  `spec` is the recipe's `:stream`: a list of `{:key :send :event :started}`, one for each
  top-level key the page sees while the reply arrives. `:send` is `:complete` to send the
  value once it is complete, `:growing` to send a string in pieces as it grows, or
  `:items` to send each item of a list once it is complete. `:event` names the event, and
  its last part names the key the value travels under. `:started`, when there, names an
  event sent once, as soon as the value begins. `:read-state` is the adapter's state for
  reading, `nil` before the first event."
  [spec schema]
  {:spec   spec
   :schema schema
   :text   ""
   :usage  {}
   :shown  {}
   :read-state nil})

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
  "The reading `st` after `piece` was added to the reply's text, and the events."
  [st piece]
  (let [text (str (:text st) piece)
        [shown events problems] (reply-events (:spec st) (:schema st) (:shown st) text)]
    [(cond-> (assoc st :text text :shown shown) (seq problems) (assoc :problem (first problems))) events]))

(defn- text-ended
  "The reading `st` once the reply ended: the whole text read and checked against the schema."
  [st]
  (let [text (:text st)
        value (try (json/parse text) (catch Exception _ ::not-json))]
    (if (or (= ::not-json value) (not (json/valid? (:schema st) value)))
      (assoc st :problem (str "The reply does not have the expected shape: " (subs text 0 (min 200 (count text)))))
      (assoc st :value value))))

(defn step
  "The reading after the piece `piece`, and its browser events, as `[reading events]`.
  `st` is the reading so far, see [[start]]. A piece is a vector of its kind `kind` and a
  value `x`, as an adapter's `:read` gives it. `[:text s]` adds `s` to the text. `[:usage m]` merges
  `m` over the usage so far. `[:stop reason]` says why the reply ended, `:end` or `:limit`,
  and the whole text is then read. `[:model name]`, `[:problem sentence]` and
  `[:provider-data x]` each replace the last one of their kind. A piece of any other kind
  throws, since it is a mistake in the adapter."
  [st [kind x]]
  (case kind
    :text          (text-added st x)
    :usage         [(update st :usage merge x) []]
    :stop          [(text-ended (assoc st :stop-reason x)) []]
    :model         [(assoc st :model x) []]
    :problem       [(assoc st :problem x) []]
    :provider-data [(assoc st :provider-data x) []]))

(defn event
  "The reading after the API event `ev`, and its browser events, as `[reading events]`.
  `adapter`'s `:read` turns `ev` into pieces, from its state in the reading `st`, and each
  piece is read in turn, see [[step]]."
  [st adapter ev]
  (let [[read-state pieces] ((:read adapter) adapter (:read-state st) ev)]
    (reduce (fn [[st out] piece]
              (let [[st events] (step st piece)]
                [st (into out events)]))
            [(assoc st :read-state read-state) []]
            pieces)))

(defn data-line
  "The JSON text of the server-sent event line `line`, or `nil` for any other line."
  [line]
  (when (str/starts-with? line "data: ")
    (subs line 6)))

(defn result
  "What the call's reply holds, from the last reading `st`.
  Returns `{:value :answered :usage :stop-reason}`, with `:model` when the stream named
  the model that answered, and `:problem` when the reply could not be read. `:answered` is
  `{:role :assistant :text :provider-data}`: `:text` the text of the reply, and
  `:provider-data` what the adapter gave to send again in later calls, left out when it
  gave none. `:stop-reason` is `:end`, `:limit` or `nil`."
  [st]
  (cond-> {:value       (:value st)
           :answered    (cond-> {:role :assistant :text (:text st)}
                          (contains? st :provider-data) (assoc :provider-data (:provider-data st)))
           :usage       (:usage st)
           :stop-reason (:stop-reason st)}
    (:model st)   (assoc :model (:model st))
    (:problem st) (assoc :problem (:problem st))))
