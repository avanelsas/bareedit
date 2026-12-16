(ns bare-edit.spar.spend-test
  "Tests what a call spent, as the value that is recorded."
  (:require [bare-edit.spar.spend :as spend]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private at
  "When the calls in these tests were made."
  #inst "2026-12-16T10:42:07.000-00:00")

(def ^:private anthropic
  "A provider entry as a review call of the coding assistant uses it."
  {:name    "anthropic"
   :adapter :anthropic
   :model   "claude-opus-5-5"
   :options {:effort "high" :cache-ttl "1h"}
   :prices  {"claude-opus-5-5" {:input 4.0 :output 20.0}}})

(def ^:private usage
  "The tokens of a finished call."
  {:input 812 :cache-read 0 :cache-write 1450 :cache-write-1h 0 :output 2310})

(deftest the-spend-of-a-finished-call
  (is (= {:spend/at          at
          :spend/assistant   :coding
          :spend/role        :review
          :spend/provider    "anthropic"
          :spend/asked       "claude-opus-5-5"
          :spend/model       "claude-opus-5-5-20261201"
          :spend/options     {:effort "high" :cache-ttl "1h"}
          :spend/usage       usage
          :spend/stop-reason :end
          :spend/stopped     false}
         (spend/entry at
                      {:assistant :coding :recipe :review :provider {:name "anthropic"}}
                      anthropic
                      {:value {} :answered {} :usage usage :model "claude-opus-5-5-20261201"
                       :stop-reason :end}))))

(deftest the-options-are-kept-as-the-settings-name-them
  (testing "an OpenAI call keeps its own name for the effort"
    (is (= {:reasoning_effort "medium"}
           (:spend/options (spend/entry at
                                        {:assistant :spec :recipe :talk}
                                        {:name "openai" :model "gpt-6.2-sol"
                                         :options {:reasoning_effort "medium"}}
                                        {:usage {:input 10 :cache-read 90 :output 5}}))))))

(deftest a-stopped-call-is-recorded
  (let [spent (spend/entry at {:assistant :coding :recipe :talk} anthropic
                           {:usage {:input 300 :output 40} :stop-reason nil :stopped true})]
    (is (true? (:spend/stopped spent)))
    (is (= {:input 300 :output 40} (:spend/usage spent)))
    (testing "a stop reason it never got is left out"
      (is (not (contains? spent :spend/stop-reason))))))

(deftest the-entry-used-is-recorded-not-the-one-asked-for
  (testing "the options the call's role laid over the entry are the ones recorded"
    (is (= {:effort "low"}
           (:spend/options (spend/entry at
                                        {:assistant :spec :recipe :exit-check :provider {:options {:effort "high"}}}
                                        {:name "anthropic" :model "claude-sonnet-5-5" :options {:effort "low"}}
                                        {:usage {:input 1}}))))))

(deftest a-call-with-no-tokens-has-no-spend
  (testing "a call stopped before it began, or one that failed"
    (is (nil? (spend/entry at {:assistant :coding :recipe :talk} anthropic
                           {:usage {} :stopped true})))
    (is (nil? (spend/entry at {:assistant :coding :recipe :talk} anthropic
                           {:error "The API key was not accepted."})))))

(deftest a-spend-is-one-line
  (let [text (spend/line (spend/entry at {:assistant :coding :recipe :review} anthropic
                                      {:usage usage :stop-reason :end}))]
    (testing "it ends with its only newline, and writes each key in full"
      (is (str/ends-with? text "}\n"))
      (is (= 1 (count (re-seq #"\n" text))))
      (is (str/includes? text ":spend/usage")))))

(defn- spend-at
  "A spend of the assistant `assistant` in the role `role`, made `minutes` after [[at]].
  It used the tokens `usage`."
  [assistant role minutes usage]
  {:spend/at        #?(:clj (java.util.Date. (+ (inst-ms at) (* minutes 60000)))
                       :cljs (js/Date. (+ (inst-ms at) (* minutes 60000))))
   :spend/assistant assistant
   :spend/role      role
   :spend/provider  "anthropic"
   :spend/asked     "claude-opus-5-5"
   :spend/model     "claude-opus-5-5"
   :spend/usage     usage})

(def ^:private providers
  "The provider entries the spends are priced at, by name."
  {"anthropic" {:model  "claude-sonnet-5-5"
                :prices {"claude-opus-5-5" {:input 4.0 :cache-read 0.2 :output 20.0}}}})

(deftest totals-by-assistant-role-and-model
  (let [[review talk :as totals]
        (spend/totals providers
                      [(spend-at :coding :talk 0 {:input 1000 :cache-read 9000 :output 100})
                       (spend-at :coding :talk 1 {:input 1000 :cache-read 9000 :output 100})
                       (spend-at :coding :review 2 {:input 100000 :output 10000})])]
    (testing "one total for each, the costiest first"
      (is (= 2 (count totals)))
      (is (= [:review :talk] (map :total/role totals))))
    (testing "the calls and their tokens are added up"
      (is (= 2 (:total/calls talk)))
      (is (= {:input 2000 :cache-read 18000 :output 200} (:total/usage talk))))
    (testing "the share of the input read from the cache"
      (is (= 0.9 (:total/cache-share talk)))
      (is (= 0.0 (:total/cache-share review))))
    (testing "the cost is at the prices of the model asked for, even after the entry's model changed"
      (is (< (abs (- 0.0156 (:total/dollars talk))) 1e-9))
      (is (false? (:total/partial? talk))))))

(deftest a-total-without-prices
  (let [[t] (spend/totals {} [(spend-at :spec :talk 0 {:input 10 :output 1})])]
    (is (nil? (:total/dollars t)))
    (is (true? (:total/partial? t)))))

(deftest gaps-between-talk-calls
  (is (= [{:gaps/assistant :coding :gaps/under-5-minutes 2 :gaps/under-an-hour 1 :gaps/over-an-hour 1}
          {:gaps/assistant :spec :gaps/under-5-minutes 0 :gaps/under-an-hour 0 :gaps/over-an-hour 0}]
         (spend/gaps [(spend-at :coding :talk 0 {:input 1})
                      (spend-at :coding :talk 2 {:input 1})
                      (spend-at :coding :review 3 {:input 1})
                      (spend-at :coding :talk 4 {:input 1})
                      (spend-at :coding :talk 30 {:input 1})
                      (spend-at :coding :talk 200 {:input 1})
                      (spend-at :spec :talk 10 {:input 1})]))))

(deftest a-dated-model-is-priced-as-the-model-asked-for
  (let [[t] (spend/totals providers [(assoc (spend-at :coding :review 0 {:input 1000000})
                                            :spend/model "claude-opus-5-5-20261201")])]
    (is (= 4.0 (:total/dollars t)))
    (is (false? (:total/partial? t)))))
