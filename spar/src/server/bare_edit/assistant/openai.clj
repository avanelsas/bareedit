(ns bare-edit.assistant.openai
  "The adapter for the Chat Completions API, which OpenAI, OpenRouter and local servers serve.
  [[adapter]] is the base, as data and two functions, like every adapter. [[adapters]] gives
  each adapter by its name: the base, and the base with the keys of one service laid over
  it. A server that serves the API under another address, such as llama.cpp or vLLM, uses
  the base with its own `:url`."
  (:require [clojure.string :as str]))

(def ^:private efforts
  "The reasoning efforts the API accepts, from the least to the most."
  ["minimal" "low" "medium" "high"])

(defn- message
  "The API message of the turn `turn`, as the talk holds it.
  A developer's turn, `{:role :user :texts}`, gives its texts joined by a blank line. A
  reply, `{:role :assistant :text}`, gives its text. This API keeps no provider data."
  [{:keys [role texts text]}]
  (case role
    :user      {:role "user" :content (str/join "\n\n" texts)}
    :assistant {:role "assistant" :content text}))

(defn body
  "The body the API takes for the neutral request `request`, spoken to as `adapter` says.
  `request` is `{:system :turns :schema :provider}`, and `:provider` is
  `{:model :max-output :options}`. The system prompt goes first, as one message, then each
  turn, see [[message]]. The reply must keep to the schema, strictly. The most tokens a
  reply may give go under the adapter's `:field/max-output`, and the options go in as they
  are, such as `:reasoning_effort`."
  [adapter {:keys [system turns schema provider]}]
  (let [{:keys [model max-output options]} provider]
    (merge {:model                                model
            :messages                             (into [{:role "system" :content (str/join "\n\n" (map :text system))}]
                                                        (map message turns))
            :stream                               true
            :stream_options                       {:include_usage true}
            :response_format                      {:type        "json_schema"
                                                   :json_schema {:name "reply" :strict true :schema schema}}
            (keyword (:field/max-output adapter)) max-output}
           options)))

(defn- usage
  "The usage the API reports in `u`, under the kinds of tokens the prices use.
  The tokens read from the cache are part of the prompt's, so they are taken out of the
  input."
  [u]
  (let [cached (get-in u [:prompt_tokens_details :cached_tokens] 0)]
    {:input      (- (get u :prompt_tokens 0) cached)
     :cache-read cached
     :output     (get u :completion_tokens 0)}))

(defn- stop-reason
  "Why the reply ended, from the finish reason `reason` the API gave.
  It is `:limit` when the reply reached the most tokens it may give, and `:end` for any
  other reason."
  [reason]
  (if (= "length" reason) :limit :end))

(defn read-event
  "The pieces the API chunk `ev` gives, and the next state, as `[state pieces]`.
  The API keeps no state across chunks, so `state` passes through as it is. Each chunk
  names the model, and the stream keeps the last. Each piece of text comes as it arrives,
  why the reply ended with the last choice, and the usage in a chunk of its own at the end.
  An error in the stream is a problem."
  [_adapter state ev]
  (let [choice (first (:choices ev))
        text (get-in choice [:delta :content])
        reason (:finish_reason choice)]
    [state
     (if (:error ev)
       [[:problem (str "The API reported an error: " (or (get-in ev [:error :message]) "unknown"))]]
       (cond-> []
         (:model ev) (conj [:model (:model ev)])
         (seq text)  (conj [:text text])
         reason      (conj [:stop (stop-reason reason)])
         (:usage ev) (conj [:usage (usage (:usage ev))])))]))

(def adapter
  "How a Chat Completions API is spoken to, the base of every variant.
  The key goes as a bearer token, and an entry with no `:key-env` sends none. The stream
  ends at the line `[DONE]`. It has no `:url` of its own, so an entry that uses the base
  names its own. `:max-output` and `:talk-limit` are the defaults of a provider entry.
  `:usage-kinds` are the kinds of tokens [[read-event]] reports. `:option-rules` check the
  entry's options, which go into the body as they are."
  {:key-header       "authorization"
   :key-prefix       "Bearer "
   :busy             {:statuses #{429} :from 500}
   :error-path       [:error :message]
   :done             "[DONE]"
   :max-output       16384
   :talk-limit       100000
   :usage-kinds      #{:input :cache-read :output}
   :field/max-output "max_tokens"
   :option-rules     {:reasoning_effort {:valid? (set efforts)
                                         :must   (str "one of " (str/join ", " (map pr-str efforts)))}
                      :temperature      {:valid? #(and (number? %) (<= 0 % 2))
                                         :must   "a number from 0 to 2, such as 0.2"}}
   :body             body
   :read             read-event})

(def ^:private variants
  "The services that serve the API, each as the keys it lays over [[adapter]].
  OpenAI's newer models take the most tokens of a reply as `max_completion_tokens`. A local
  server has a smaller context, so its talk limit is smaller."
  {:openai     {:url "https://api.openai.com/v1/chat/completions" :field/max-output "max_completion_tokens"}
   :openrouter {:url "https://openrouter.ai/api/v1/chat/completions"}
   :ollama     {:url "http://localhost:11434/v1/chat/completions" :talk-limit 30000}
   :lm-studio  {:url "http://localhost:1234/v1/chat/completions" :talk-limit 30000}})

(def adapters
  "Each adapter of the API by its name, whole.
  `:openai-compatible` is [[adapter]] itself, for any server of the API, which names its own
  `:url`. Each of [[variants]] is [[adapter]] with its own keys laid over it."
  (assoc (update-vals variants #(merge adapter %)) :openai-compatible adapter))
