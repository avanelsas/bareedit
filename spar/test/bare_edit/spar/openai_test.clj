(ns bare-edit.spar.openai-test
  "Tests the adapter for the Chat Completions API: the body it sends, and the pieces it reads.
  Its stream was recorded from OpenAI, with the request that got it kept beside it."
  (:require [bare-edit.spar.adapters :as adapters]
            [bare-edit.spar.config :as spar-config]
            [bare-edit.spar.openai :as openai]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.stream :as stream]
            [bare-edit.spar.transport :as transport]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [org.httpkit.server :as hk]))

(def ^:private sse-text
  "A talk reply in the Chat Completions format."
  (slurp "spar/test/fixtures/spar/openai-talk.sse"))

(def ^:private events
  "The chunks of [[sse-text]], parsed, up to the line that ends the stream."
  (keep #(let [d (stream/data-line %)] (when (and d (not= "[DONE]" d)) (json/parse-string d true)))
        (str/split-lines sse-text)))

(def ^:private data
  "The recipes and schemas from the resources."
  (request/load-data))

(def ^:private schema
  "The schema of a talk reply."
  (request/schema (:schemas data) (get-in data [:recipes :exploration :talk :schema]) {:kind :exploration :stage :exploration}))

(defn- pieces
  [evs]
  (second (reduce (fn [[state out] ev]
                    (let [[state ps] (openai/read-event openai/adapter state ev)]
                      [state (into out ps)]))
                  [nil []]
                  evs)))

(def ^:private request
  "A neutral request with one earlier exchange and the newest turn."
  {:system   [{:text "Be brief." :cached true} {:text "Answer in JSON."}]
   :turns    [{:role :user :texts ["Hi" "<document>"]}
              {:role :assistant :text "{}" :provider-data {:content ["ignored"]}}
              {:role :user :texts ["Go on."]}]
   :schema   {:type "object"}
   :provider {:model "gpt-5" :max-output 1000 :options {:reasoning_effort "low"}}})

(deftest the-body
  (let [body (openai/body openai/adapter request)]
    (testing "the system prompt goes first as one message, then each turn as text"
      (is (= [{:role "system" :content "Be brief.\n\nAnswer in JSON."}
              {:role "user" :content "Hi\n\n<document>"}
              {:role "assistant" :content "{}"}
              {:role "user" :content "Go on."}]
             (:messages body))))
    (testing "the reply keeps to the schema strictly, streams with its usage, and the options go in as they are"
      (is (= {:type "json_schema" :json_schema {:name "reply" :strict true :schema {:type "object"}}} (:response_format body)))
      (is (= {:include_usage true} (:stream_options body)))
      (is (= "low" (:reasoning_effort body)))
      (is (= 1000 (:max_tokens body)))))
  (testing "OpenAI's variant takes the most tokens under its own name"
    (let [a (:openai adapters/by-name)
          body ((:body a) a request)]
      (is (= 1000 (:max_completion_tokens body)))
      (is (not (contains? body :max_tokens))))))

(deftest the-body-for-deepseek
  (let [a (:deepseek adapters/by-name)
        body ((:body a) a request)
        system (:content (first (:messages body)))]
    (testing "it goes to DeepSeek's address"
      (is (= "https://api.deepseek.com/chat/completions" (:url a))))
    (testing "the reply is any JSON object, since the API holds no reply to a schema"
      (is (= {:type "json_object"} (:response_format body))))
    (testing "the schema, as JSON, ends the system prompt instead"
      (is (str/starts-with? system "Be brief.\n\nAnswer in JSON.\n\n"))
      (is (str/ends-with? system (openai/schema-text {:type "object"})))
      (is (str/ends-with? system "{\"type\":\"object\"}")))
    (testing "the last turn ends with the reminder to reply in that JSON, and no other turn does"
      (is (str/ends-with? (:content (last (:messages body))) (str "\n\n" openai/reply-reminder)))
      (is (= 1 (count (filter #(str/includes? (:content %) openai/reply-reminder) (:messages body))))))
    (testing "the openai adapter adds no reminder"
      (let [o (:openai adapters/by-name)]
        (is (not-any? #(str/includes? (:content %) openai/reply-reminder) (:messages ((:body o) o request))))))
    (testing "the turns, the stream and the most tokens are as for any server of the API"
      (is (= 4 (count (:messages body))))
      (is (= {:include_usage true} (:stream_options body)))
      (is (= 1000 (:max_tokens body))))))

(deftest a-stream-as-pieces
  (let [ps (pieces events)]
    (testing "each chunk names the model"
      (is (= #{[:model "gpt-5-2025-08-07"]} (set (filter #(= :model (first %)) ps)))))
    ;; OpenAI counts the reasoning in completion_tokens and bills it as output: 320 of these 400
    (testing "the text arrives in pieces, then why it ended, then the usage, with the reasoning in the output"
      (is (str/starts-with? (apply str (keep (fn [[k x]] (when (= :text k) x)) ps)) "{\"move\""))
      (is (= [[:stop :end] [:usage {:input 2158 :cache-read 0 :cache-write 0 :output 400}]]
             (take-last 2 (remove #(= :model (first %)) ps)))))
    (testing "the tokens read from the cache are taken out of the input"
      (is (= [[:usage {:input 1134 :cache-read 1024 :cache-write 0 :output 5}]]
             (pieces [{:choices [] :usage {:prompt_tokens 2158 :completion_tokens 5
                                           :prompt_tokens_details {:cached_tokens 1024}}}]))))
    (testing "the tokens written to the cache are taken out of the input too"
      (is (= [[:usage {:input 3 :cache-read 0 :cache-write 3619 :output 4}]]
             (pieces [{:choices [] :usage {:prompt_tokens 3622 :completion_tokens 4
                                           :prompt_tokens_details {:cached_tokens 0 :cache_write_tokens 3619}}}]))))
    (testing "a reply cut off at the limit, and an error in the stream"
      (is (= [[:stop :limit]] (pieces [{:choices [{:delta {} :finish_reason "length"}]}])))
      (is (= [[:problem "The API reported an error: Rate limited"]] (pieces [{:error {:message "Rate limited"}}]))))))

(deftest the-recorded-request
  (testing "the first talk call of an exploration is, byte for byte, the body OpenAI answered with the recorded stream"
    (let [a (:openai adapters/by-name)
          entry (spar-config/resolved "openai" {:adapter :openai :model "gpt-5" :key-env "OPENAI_API_KEY"
                                           :options {:reasoning_effort "low"}})
          parts {:talk [] :result nil :pace nil :text "I want flashcards." :document "# Exploration\n" :pending [] :files []}
          {built :request} (request/build :exploration :talk parts entry data)]
      (is (= (slurp "spar/test/fixtures/spar/openai-talk.json")
             (json/generate-string ((:body a) a built)))))))

(deftest a-whole-reply
  (testing "read through the stream, the reply has its value, the model that answered and its usage"
    (let [st (reduce (fn [st ev] (first (stream/event st openai/adapter ev)))
                     (stream/start (get-in data [:recipes :exploration :talk :stream]) schema)
                     events)
          r (stream/result st)]
      (is (= "restate" (get-in r [:value :move])))
      (is (= "gpt-5-2025-08-07" (:model r)))
      (is (= :end (:stop-reason r)))
      (is (= {:input 2158 :cache-read 0 :cache-write 0 :output 400} (:usage r)))
      (is (not (contains? (:answered r) :provider-data)))
      (is (nil? (:problem r))))))

(deftest over-http
  (let [seen (atom nil)
        server (hk/run-server (fn [req] (reset! seen req)
                                {:status 200 :headers {"content-type" "text/event-stream"} :body sse-text})
                              {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        a (:ollama adapters/by-name)
        done (promise)]
    (try
      (transport/start! {:adapter a :url (str "http://127.0.0.1:" (hk/server-port server) "/v1/chat/completions")
                         :key nil :body ((:body a) a request) :schema schema
                         :stream (get-in data [:recipes :exploration :talk :stream])
                         :on-event identity :on-done #(deliver done %)})
      (let [r (deref done 5000 ::timeout)]
        (testing "the stream ends at its done line, which is not JSON, and the reply is read"
          (is (= "restate" (get-in r [:value :move])))
          (is (nil? (:error r))))
        (testing "a local server gets no key"
          (is (not (contains? (:headers @seen) "authorization")))))
      (finally (hk/server-stop! server)))))
