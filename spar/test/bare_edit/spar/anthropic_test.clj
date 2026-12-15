(ns bare-edit.spar.anthropic-test
  "Tests the adapter for Anthropic's Messages API: the messages it sends and the pieces it reads."
  (:require [bare-edit.spar.anthropic :as anthropic]
            [bare-edit.spar.stream :as stream]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private reply
  "An earlier reply, as the talk holds it."
  {:role :assistant :text "{}" :provider-data {:content [{:type "thinking" :thinking "" :signature "s"}
                                                        {:type "text" :text "{}"}]}})

(deftest turns-as-messages
  (testing "a developer's turn gives a text block for each text"
    (is (= {:role "user" :content [{:type "text" :text "a"} {:type "text" :text "b"}]}
           (anthropic/message {:role :user :texts ["a" "b"]}))))
  (testing "a reply gives its content blocks as returned, or its text alone without provider data"
    (is (= {:role "assistant" :content (get-in reply [:provider-data :content])} (anthropic/message reply)))
    (is (= {:role "assistant" :content [{:type "text" :text "{}"}]}
           (anthropic/message (dissoc reply :provider-data))))))

(deftest a-cached-turn-is-marked-for-the-cache
  (let [request {:system   [{:text "S" :cached true}]
                 :turns    [{:role :user :texts ["Hi"]} (assoc reply :cached true) {:role :user :texts ["And?"]}]
                 :schema   {:type "object"}
                 :provider {:model "m" :max-output 100 :options {:effort "high" :cache-ttl "1h"}}}
        [asked answered newest] (:messages (anthropic/body anthropic/adapter request))]
    (testing "the last text block of a cached turn holds the cache marker, and its thinking does not"
      (is (= {:type "ephemeral" :ttl "1h"} (get-in answered [:content 1 :cache_control])))
      (is (not (contains? (get-in answered [:content 0]) :cache_control))))
    (testing "the other turns hold none"
      (is (not-any? :cache_control (mapcat :content [asked newest]))))))

(defn- pieces
  [events]
  (second (reduce (fn [[state out] ev]
                    (let [[state ps] (anthropic/read-event anthropic/adapter state ev)]
                      [state (into out ps)]))
                  [nil []]
                  events)))

(deftest a-recorded-reply-as-pieces
  (let [events (keep #(some-> (stream/data-line %) (json/parse-string true))
                     (str/split-lines (slurp "spar/test/fixtures/spar/talk.sse")))
        ps (pieces events)
        kinds (map first ps)]
    (testing "the usage and the model come first, with the price kinds"
      (is (= [:usage :model] (take 2 kinds)))
      (is (= (:usage-kinds anthropic/adapter) (set (keys (second (first ps)))))))
    (testing "the text arrives in pieces, and joined it is the whole reply"
      (is (str/starts-with? (apply str (keep (fn [[k x]] (when (= :text k) x)) ps)) "{")))
    (testing "near the end come the output tokens and why it ended, and last the content blocks as returned"
      (is (= [:usage :stop :provider-data] (take-last 3 kinds)))
      (is (= [:stop :end] (last (butlast ps))))
      (is (= ["thinking" "text"] (map :type (:content (second (last ps)))))))))

(deftest why-a-reply-ended
  (let [ended #(last (pieces [{:type "message_delta" :delta {:stop_reason %}}]))]
    (is (= [:stop :end] (ended "end_turn")))
    (is (= [:stop :limit] (ended "max_tokens")))
    (is (= [:stop :end] (ended "refusal")))
    (is (= [[:usage {:output 0}]] (pieces [{:type "message_delta" :delta {}}])))))

(deftest an-error-in-the-stream
  (is (= [[:problem "The API reported an error: Overloaded"]]
         (pieces [{:type "error" :error {:type "overloaded_error" :message "Overloaded"}}]))))

(deftest fallbacks-on-refusal
  (let [request {:system [{:text "S"}] :turns [{:role :user :texts ["Hi"]}] :schema {:type "object"}
                 :provider {:model "m" :max-output 100 :options {:effort "high"}}}
        body #((:body anthropic/adapter) anthropic/adapter (assoc-in request [:provider :options :fallbacks] %))]
    (testing "a refusal falls back to the API's default models, unless the options say false"
      (is (= "default" (:fallbacks (body nil))))
      (is (= "default" (:fallbacks (body "default"))))
      (is (not (contains? (body false) :fallbacks))))))
