(ns bare-edit.assistant.anthropic
  "The adapter for Anthropic's Messages API, as one map of data and two functions.
  [[adapter]] says how the API is spoken to: where it is, how the key and the headers go,
  which answers mean it is busy, and where it puts its error. Its `:body` turns a neutral
  request into the body the API takes, and its `:read` turns each streamed event into
  neutral pieces. Everything else about a call is the same for every provider."
  (:require [clojure.string :as str]))

(def ^:private efforts
  "The efforts the model accepts."
  #{"low" "medium" "high" "xhigh" "max"})

(defn- cache-mark
  "The cache marker for the time `ttl` the options name, `\"5m\"` or `\"1h\"`."
  [ttl]
  (cond-> {:type "ephemeral"} (= "1h" ttl) (assoc :ttl "1h")))

(defn message
  "The API message of the turn `turn`, as the talk holds it.
  A developer's turn, `{:role :user :texts}`, gives one text block for each text. A reply,
  `{:role :assistant :text :provider-data}`, gives the content blocks its provider data
  holds, exactly as the API returned them, or one text block with its text when it has
  none. That text is the whole text of the reply, so a reply that came as several text
  blocks goes as one."
  [{:keys [role texts text provider-data]}]
  (case role
    :user      {:role "user" :content (mapv (fn [t] {:type "text" :text t}) texts)}
    :assistant {:role "assistant" :content (or (:content provider-data) [{:type "text" :text text}])}))

(defn body
  "The body the API takes for the neutral request `request`, spoken to as `adapter` says.
  `request` is `{:system :turns :schema :provider}`. `:provider` is
  `{:model :max-output :options}`, with `:options` `{:effort :cache-ttl}`. The whole request
  and each `:stable` part of the system prompt are marked for the cache, and each turn is
  made into its message, see [[message]]."
  [adapter {:keys [system turns schema provider]}]
  (let [{:keys [model max-output options]} provider
        mark (cache-mark (:cache-ttl options))]
    {:model                              model
     (keyword (:field/max-output adapter)) max-output
     :stream                             true
     :output_config                      {:effort (:effort options)
                                          :format {:type "json_schema" :schema schema}}
     :fallbacks                          "default"
     :cache_control                      mark
     :system                             (mapv (fn [{:keys [text stable]}]
                                                 (cond-> {:type "text" :text text} stable (assoc :cache_control mark)))
                                               system)
     :messages                           (mapv message turns)}))

(defn- usage
  "The usage the API reports in `u`, under the kinds of tokens the prices use.
  The cache writes are split by how long they live."
  [u]
  (let [written (get u :cache_creation_input_tokens 0)
        hour (get-in u [:cache_creation :ephemeral_1h_input_tokens] 0)]
    {:input          (get u :input_tokens 0)
     :cache-read     (get u :cache_read_input_tokens 0)
     :cache-write    (- written hour)
     :cache-write-1h hour
     :output         (get u :output_tokens 0)}))

(defn- stop-reason
  "Why the reply ended, from the stop reason `reason` the API gave.
  It is `:limit` when the reply reached the most tokens it may give, and `:end` for any
  other reason."
  [reason]
  (if (= "max_tokens" reason) :limit :end))

(defn- start-block
  "A content block as it starts, from the API's `block`."
  [block]
  (case (:type block)
    "text"     {:type "text" :text ""}
    "thinking" {:type "thinking" :thinking "" :signature ""}
    block))

(defn read-event
  "The pieces the API event `ev` gives, and the next state, as `[state pieces]`.
  `state` holds the content blocks so far, by index, and is `nil` before the first event.
  The model and the usage come at the start, each piece of text as it arrives, why the
  reply ended and the output tokens near the end, and the content blocks exactly as
  returned once the reply is complete. An error in the stream is a problem."
  [_adapter state ev]
  (let [blocks (or state (sorted-map))
        i (:index ev)
        d (:delta ev)
        model (get-in ev [:message :model])
        reason (:stop_reason d)]
    (case (:type ev)
      "message_start"       [blocks (cond-> [[:usage (usage (get-in ev [:message :usage]))]]
                                      model (conj [:model model]))]
      "content_block_start" [(assoc blocks i (start-block (:content_block ev))) []]
      "content_block_delta" (case (:type d)
                              "text_delta"      [(update-in blocks [i :text] str (:text d)) [[:text (:text d)]]]
                              "thinking_delta"  [(update-in blocks [i :thinking] str (:thinking d)) []]
                              "signature_delta" [(update-in blocks [i :signature] str (:signature d)) []]
                              [blocks []])
      "message_delta"       [blocks (cond-> [[:usage {:output (get-in ev [:usage :output_tokens] 0)}]]
                                      reason (conj [:stop (stop-reason reason)]))]
      "message_stop"        [blocks [[:provider-data {:content (vec (vals blocks))}]]]
      "error"               [blocks [[:problem (str "The API reported an error: "
                                                    (or (get-in ev [:error :message]) "unknown"))]]]
      [blocks []])))

(def adapter
  "How Anthropic's Messages API is spoken to.
  `:busy` names the statuses that mean the service is busy, and the status from which on
  every status does. `:done` is `nil`, since the stream ends when the connection does.
  `:url`, `:max-output` and `:talk-limit` are the defaults of a provider entry.
  `:usage-kinds` are the kinds of tokens [[read-event]] reports. `:option-rules` check the
  entry's options."
  {:url                      "https://api.anthropic.com/v1/messages"
   :key-header               "x-api-key"
   :key-prefix               ""
   :header/anthropic-version "2026-10-21"
   :header/anthropic-beta    "server-side-fallback-2026-07-01"
   :busy                     {:statuses #{429 529} :from 500}
   :error-path               [:error :message]
   :done                     nil
   :max-output               64000
   :talk-limit               100000
   :usage-kinds              #{:input :cache-read :cache-write :cache-write-1h :output}
   :field/max-output         "max_tokens"
   :option-rules             {:effort    {:valid? efforts
                                          :must   (str "one of " (str/join ", " (map pr-str (sort efforts))))}
                              :cache-ttl {:valid? #{"5m" "1h"}
                                          :must   "\"5m\" or \"1h\""}}
   :body                     body
   :read                     read-event})
