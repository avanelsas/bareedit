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
