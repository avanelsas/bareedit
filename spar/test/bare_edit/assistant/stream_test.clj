(ns bare-edit.assistant.stream-test
  "Tests reading the model's streamed reply, on streams recorded from the real API.
  The review's stream was recorded too, with its readiness rewritten as checks when the
  review schema changed, each point's `why` relabelled when the labels became fixed, and
  its principles added when the review began to score them. The talk's suggestion was
  given a principle when suggestions began to name one. The first line of each, an SSE
  comment, says so."
  (:require [bare-edit.assistant.anthropic :as anthropic]
            [bare-edit.assistant.request :as request]
            [bare-edit.assistant.stream :as stream]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private data
  "The recipes and schemas from the resources."
  (request/load-data))

(defn- schema-of
  "The reply schema of the recipe `recipe`."
  [recipe]
  (request/schema (:schemas data) (get-in data [:recipes :exploration recipe :schema]) {:kind :exploration :stage :exploration}))

(defn- api-events
  "The API events in the server-sent event text `text`."
  [text]
  (keep #(some-> (stream/data-line %) (json/parse-string true)) (str/split-lines text)))

(defn- read-all
  "The browser events and the result of reading `events` as the recipe `recipe` streams."
  [recipe events]
  (let [[st out] (reduce (fn [[st out] ev]
                           (let [[st' evs] (stream/event st anthropic/adapter ev)]
                             [st' (into out evs)]))
                         [(stream/start (get-in data [:recipes :exploration recipe :stream]) (schema-of recipe)) []]
                         events)]
    {:events out :result (stream/result st)}))

(defn- fixture
  "The recorded stream in the fixture `name`."
  [name]
  (api-events (slurp (str "spar/test/fixtures/assistant/" name ".sse"))))

(deftest a-talk-reply
  (let [{:keys [events result]} (read-all :talk (fixture "talk"))
        value (:value result)]
    (testing "the move comes first, then the text in pieces, then the suggestion"
      (is (= :assistant/move (:event (first events))))
      (is (= (:move value) (:move (first events))))
      (is (= (:text value) (str/join (keep #(when (= :assistant/text (:event %)) (:text %)) events))))
      (is (= 1 (count (filter #(= :assistant/suggestion-follows (:event %)) events))))
      (is (= {:event :assistant/suggestion :suggestion (:suggestion value)} (last events))))
    (testing "the answer holds the reply's text, and its content blocks as returned, the thinking block with its signature"
      (is (= :assistant (get-in result [:answered :role])))
      (is (= value (json/parse-string (get-in result [:answered :text]) true)))
      (is (= ["thinking" "text"] (map :type (get-in result [:answered :provider-data :content]))))
      (is (seq (:signature (first (get-in result [:answered :provider-data :content]))))))
    (testing "the usage uses the price keys, the model is the one that answered, and the reply ended by itself"
      (is (= #{:input :cache-read :cache-write :cache-write-1h :output} (set (keys (:usage result)))))
      (is (pos? (get-in result [:usage :output])))
      (is (= "claude-opus-5-5" (:model result)))
      (is (= :end (:stop-reason result))))))

(deftest pieces
  (let [read-pieces (fn [ps] (stream/result (reduce #(first (stream/step %1 %2)) (stream/start [] {}) ps)))]
    (testing "text adds up, and usage merges over the usage so far"
      (is (= "{}" (get-in (read-pieces [[:text "{"] [:text "}"]]) [:answered :text])))
      (is (= {:input 4 :output 9} (:usage (read-pieces [[:usage {:input 4 :output 1}] [:usage {:output 9}]])))))
    (testing "every other piece replaces the last of its kind"
      (is (= "m2" (:model (read-pieces [[:model "m1"] [:model "m2"]]))))
      (is (= {:content 2} (get-in (read-pieces [[:provider-data {:content 1}] [:provider-data {:content 2}]]) [:answered :provider-data]))))
    (testing "why the reply ended comes from its piece, and none came when it was cut off"
      (is (= :limit (:stop-reason (read-pieces [[:stop :limit]]))))
      (is (nil? (:stop-reason (read-pieces [])))))
    (testing "a reply without provider data, or without a model, holds none"
      (is (not (contains? (:answered (read-pieces [[:text "{"]])) :provider-data)))
      (is (not (contains? (read-pieces []) :model))))
    (testing "a piece of an unknown kind is a mistake in the adapter, and throws"
      (is (thrown? IllegalArgumentException (read-pieces [[:stopped :end]]))))))

(deftest a-review
  (let [{:keys [events result]} (read-all :review (fixture "review"))
        points (get-in result [:value :points])]
    (testing "each point is sent once, as soon as it is complete, in order"
      (is (seq points))
      (is (= points (map :point events)))
      (is (every? #(= :assistant/point (:event %)) events)))
    (testing "its readiness is data: each check, and whether it holds"
      (is (= 4 (count (get-in result [:value :checks]))))
      (is (every? #(and (string? (:check %)) (boolean? (:holds %))) (get-in result [:value :checks]))))
    (testing "and how it stands against each principle"
      (is (= 7 (count (get-in result [:value :principles]))))
      (is (= #{"holds" "bent" "concern"} (set (map :state (get-in result [:value :principles]))))))))

(deftest an-exit-check
  (let [{:keys [events result]} (read-all :exit-check (fixture "exit-check"))]
    (is (<= 1 (count events) 3))
    (is (= (get-in result [:value :points]) (map :point events)))))

(deftest a-reply-cut-off
  (testing "a reply cut off in the middle has its text so far, and no value"
    (let [events (fixture "talk")
          {:keys [result] :as all} (read-all :talk (take 20 events))]
      (is (nil? (:value result)))
      (is (seq (filter #(= :assistant/text (:event %)) (:events all)))))))

(deftest a-reply-of-the-wrong-shape
  (let [events [{:type "content_block_start" :index 0 :content_block {:type "text" :text ""}}
                {:type "content_block_delta" :index 0 :delta {:type "text_delta" :text "{\"move\": \"dance\", \"text\": \"x\", \"suggestion\": null}"}}
                {:type "content_block_stop" :index 0}
                {:type "message_delta" :delta {:stop_reason "end_turn"} :usage {:output_tokens 9}}]
        {:keys [result]} (read-all :talk events)]
    (is (nil? (:value result)))
    (is (str/starts-with? (:problem result) "The reply does not have the expected shape"))))

(deftest a-value-is-sent-only-when-it-fits
  (let [bad-edit "{\"move\": \"ask\", \"text\": \"x\", \"suggestion\": {\"section\": \"Nowhere\", \"op\": \"add\", \"find\": \"\", \"text\": \"y\"}}"
        events [{:type "content_block_start" :index 0 :content_block {:type "text" :text ""}}
                {:type "content_block_delta" :index 0 :delta {:type "text_delta" :text bad-edit}}]
        {:keys [events result]} (read-all :talk events)]
    (testing "the move and the text go, the suggestion with an unknown section does not"
      (is (= [:assistant/move :assistant/text :assistant/suggestion-follows] (map :event events)))
      (is (= "The reply's suggestion does not have the expected shape." (:problem result))))))
