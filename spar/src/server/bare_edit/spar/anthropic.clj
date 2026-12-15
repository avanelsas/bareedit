(ns bare-edit.spar.anthropic
  "The adapter for Anthropic's Messages API, as one map of data and two functions."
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
  A reply gives the content blocks of its provider data as the API returned them, or
  one text block with its text."
  [{:keys [role texts text provider-data]}]
  (case role
    :user      {:role "user" :content (mapv (fn [t] {:type "text" :text t}) texts)}
    :assistant {:role "assistant" :content (or (:content provider-data) [{:type "text" :text text}])}))

(defn- marked
  "The API message `message` with its last text block marked for the cache with `mark`.
  A message with no text block is left as it is."
  [message mark]
  (if-let [i (last (keep-indexed #(when (= "text" (:type %2)) %1) (:content message)))]
    (assoc-in message [:content i :cache_control] mark)
    message))

(defn body
  "The body the API takes for the neutral request `request`, spoken to as `adapter` says.
  `request` is `{:system :turns :schema :provider}`. Each `:cached` part of the system
  prompt and each `:cached` turn are marked for the cache. Refusals fall back to the API's
  default models unless the option `:fallbacks` is `false`."
  [adapter {:keys [system turns schema provider]}]
  (let [{:keys [model max-output options]} provider
        mark (cache-mark (:cache-ttl options))]
    (cond->
     {:model                              model
     (keyword (:field/max-output adapter)) max-output
     :stream                             true
     :output_config                      {:effort (:effort options)
                                          :format {:type "json_schema" :schema schema}}
     :system                             (mapv (fn [{:keys [text cached]}]
                                                 (cond-> {:type "text" :text text} cached (assoc :cache_control mark)))
                                               system)
     :messages                           (mapv #(cond-> (message %) (:cached %) (marked mark)) turns)}
      (not (false? (:fallbacks options))) (assoc :fallbacks "default"))))

(defn- usage
  "The usage the API reports in `u`, under the kinds of tokens the prices use."
  [u]
  (let [written (get u :cache_creation_input_tokens 0)
        hour (get-in u [:cache_creation :ephemeral_1h_input_tokens] 0)]
    {:input          (get u :input_tokens 0)
     :cache-read     (get u :cache_read_input_tokens 0)
     :cache-write    (- written hour)
     :cache-write-1h hour
     :output         (get u :output_tokens 0)}))

(defn- stop-reason
  "Why the reply ended, `:limit` or `:end`, from the stop reason `reason` the API gave."
  [reason]
  (if (= "max_tokens" reason) :limit :end))

(defn- start-block
  [block]
  (case (:type block)
    "text"     {:type "text" :text ""}
    "thinking" {:type "thinking" :thinking "" :signature ""}
    block))

(defn read-event
  "The pieces the API event `ev` gives, and the next state, as `[state pieces]`.
  `state` holds the content blocks so far, by index, and is `nil` before the first event."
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
  Its keys of [[bare-edit.spar.adapters/entry-defaults]] are the defaults of a provider entry, and
  `:option-rules` check the entry's options."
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
   :talk-drop                0.5
   :diff-limit               0.5
   :usage-kinds              #{:input :cache-read :cache-write :cache-write-1h :output}
   :field/max-output         "max_tokens"
   :option-rules             {:effort    {:valid? efforts
                                          :must   (str "one of " (str/join ", " (map pr-str (sort efforts))))}
                              :cache-ttl {:valid? #{"5m" "1h"}
                                          :must   "\"5m\" or \"1h\""}
                              :fallbacks {:valid? #(contains? #{"default" false} %)
                                          :must   "\"default\", or false for a model with no fallback on refusal, such as \"claude-haiku-5-5\""}}
   :body                     body
   :read                     read-event})
