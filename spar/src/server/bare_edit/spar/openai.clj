(ns bare-edit.spar.openai
  "The adapter for the Chat Completions API, served by OpenAI, DeepSeek and others.
  OpenRouter and local servers such as Ollama serve it too.
  [[adapter]] is the base, and [[adapters]] gives each adapter by its name. An API that
  cannot hold a reply to a schema gets the schema in the prompt and JSON mode, and the
  last turn ends with [[reply-reminder]]: without it, a model in JSON mode may plan a reply
  in prose and then send only white space."
  (:require [cheshire.core :as json]
            [clojure.string :as str]))

(def ^:private efforts
  "The reasoning efforts the API accepts, from the least to the most.
  Each model takes some of them."
  ["none" "minimal" "low" "medium" "high" "xhigh"])

(def ^:private deepseek-efforts
  "The reasoning efforts DeepSeek's API accepts, from the least to the most."
  ["none" "low" "high" "max"])

(defn- effort-rule
  "The rule for a `:reasoning_effort`, one of `levels`."
  [levels]
  {:valid? (set levels)
   :must   (str "one of " (str/join ", " (map pr-str levels)))})

(defn- message
  "The API message of the turn `turn`, as the talk holds it."
  [{:keys [role texts text]}]
  (case role
    :user      {:role "user" :content (str/join "\n\n" texts)}
    :assistant {:role "assistant" :content text}))

(defn schema-text
  "The words that ask for a reply in the JSON schema `schema`, with the schema as JSON."
  [schema]
  (str "Reply with one JSON object, and nothing else, that matches this JSON schema:\n"
       (json/generate-string schema)))

(def reply-reminder
  "The line that ends the last turn when the schema is in the system prompt."
  "Reply with the JSON object the system prompt describes, and nothing else.")

(defn- remind
  "The API messages `messages` with [[reply-reminder]] at the end of the last one."
  [messages]
  (update-in messages [(dec (count messages)) :content] str "\n\n" reply-reminder))

(defn body
  "The body the API takes for the neutral request `request`, spoken to as `adapter` says.
  `request` is `{:system :turns :schema :provider}`. The options go in as they are, such as
  `:reasoning_effort`. An adapter whose `:response-format` is `:json-object` asks for any
  JSON object, for an API that cannot hold a reply to a schema: the [[schema-text]] ends the
  system prompt, and the [[reply-reminder]] ends the last turn."
  [adapter {:keys [system turns schema provider]}]
  (let [{:keys [model max-output options]} provider
        object? (= :json-object (:response-format adapter))
        system-text (cond-> (str/join "\n\n" (map :text system))
                      object? (str "\n\n" (schema-text schema)))]
    (merge {:model                                model
            :messages                             (cond-> (into [{:role "system" :content system-text}]
                                                                (map message turns))
                                                    object? remind)
            :stream                               true
            :stream_options                       {:include_usage true}
            :response_format                      (if object?
                                                    {:type "json_object"}
                                                    {:type        "json_schema"
                                                     :json_schema {:name "reply" :strict true :schema schema}})
            (keyword (:field/max-output adapter)) max-output}
           options)))

(defn- usage
  "The usage the API reports in `u`, under the kinds of tokens the prices use.
  The tokens read from the cache and those written to it are taken out of the input."
  [u]
  (let [cached (get-in u [:prompt_tokens_details :cached_tokens] 0)
        written (get-in u [:prompt_tokens_details :cache_write_tokens] 0)]
    {:input       (- (get u :prompt_tokens 0) cached written)
     :cache-read  cached
     :cache-write written
     :output      (get u :completion_tokens 0)}))

(defn- stop-reason
  "Why the reply ended, `:limit` or `:end`, from the finish reason `reason` the API gave."
  [reason]
  (if (= "length" reason) :limit :end))

(defn read-event
  "The pieces the API chunk `ev` gives, and the next state, as `[state pieces]`.
  `state` passes through as it is."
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
  It has no `:url` of its own, so an entry that uses it names its own."
  {:key-header       "authorization"
   :key-prefix       "Bearer "
   :busy             {:statuses #{429} :from 500}
   :error-path       [:error :message]
   :done             "[DONE]"
   :max-output       16384
   :talk-limit       100000
   :talk-drop        0.5
   :diff-limit       0.5
   :usage-kinds      #{:input :cache-read :cache-write :output}
   :field/max-output "max_tokens"
   :option-rules     {:reasoning_effort (effort-rule efforts)
                      :temperature      {:valid? #(and (number? %) (<= 0 % 2))
                                         :must   "a number from 0 to 2, such as 0.2"}}
   :body             body
   :read             read-event})

(def ^:private variants
  "The services that serve the API, each as the keys it lays over [[adapter]]."
  {:openai     {:url "https://api.openai.com/v1/chat/completions" :field/max-output "max_completion_tokens"}
   :openrouter {:url "https://openrouter.ai/api/v1/chat/completions"}
   :deepseek   {:url             "https://api.deepseek.com/chat/completions"
                :response-format :json-object
                :option-rules    (assoc (:option-rules adapter) :reasoning_effort (effort-rule deepseek-efforts))}
   :ollama     {:url "http://localhost:11434/v1/chat/completions" :talk-limit 30000}
   :lm-studio  {:url "http://localhost:1234/v1/chat/completions" :talk-limit 30000}})

(def adapters
  "Each adapter of the API by its name, whole.
  `:openai-compatible` is [[adapter]] itself, and each of [[variants]] is laid over it."
  (assoc (update-vals variants #(merge adapter %)) :openai-compatible adapter))
