(ns bare-edit.spar.openai
  "The adapter for the Chat Completions API, which OpenAI, OpenRouter and local servers serve.
  [[adapter]] is the base, and [[adapters]] gives each adapter by its name."
  (:require [clojure.string :as str]))

(def ^:private efforts
  "The reasoning efforts the API accepts, from the least to the most.
  Each model takes some of them."
  ["none" "minimal" "low" "medium" "high" "xhigh"])

(defn- message
  "The API message of the turn `turn`, as the talk holds it."
  [{:keys [role texts text]}]
  (case role
    :user      {:role "user" :content (str/join "\n\n" texts)}
    :assistant {:role "assistant" :content text}))

(defn body
  "The body the API takes for the neutral request `request`, spoken to as `adapter` says.
  `request` is `{:system :turns :schema :provider}`. The options go in as they are, such as
  `:reasoning_effort`."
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
   :option-rules     {:reasoning_effort {:valid? (set efforts)
                                         :must   (str "one of " (str/join ", " (map pr-str efforts)))}
                      :temperature      {:valid? #(and (number? %) (<= 0 % 2))
                                         :must   "a number from 0 to 2, such as 0.2"}}
   :body             body
   :read             read-event})

(def ^:private variants
  "The services that serve the API, each as the keys it lays over [[adapter]]."
  {:openai     {:url "https://api.openai.com/v1/chat/completions" :field/max-output "max_completion_tokens"}
   :openrouter {:url "https://openrouter.ai/api/v1/chat/completions"}
   :ollama     {:url "http://localhost:11434/v1/chat/completions" :talk-limit 30000}
   :lm-studio  {:url "http://localhost:1234/v1/chat/completions" :talk-limit 30000}})

(def adapters
  "Each adapter of the API by its name, whole.
  `:openai-compatible` is [[adapter]] itself, and each of [[variants]] is laid over it."
  (assoc (update-vals variants #(merge adapter %)) :openai-compatible adapter))
