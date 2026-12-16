(ns bare-edit.usage-test
  "Tests the summary that `bb usage` prints."
  (:require [bare-edit.spar.spend :as spend]
            [bare-edit.usage :as usage]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private spent
  "A recorded spend of a coding review."
  {:spend/at #inst "2026-12-16T10:42:07.000-00:00" :spend/assistant :coding :spend/role :review
   :spend/provider "anthropic" :spend/asked "claude-opus-5-5" :spend/model "claude-opus-5-5"
   :spend/usage {:input 100000 :output 10000}})

(deftest the-lines-of-the-usage-file
  (testing "each line is a spend, and a line that is not one is counted"
    (is (= {:spends [spent spent] :unreadable 1}
           (usage/read-spends (str (spend/line spent) "{:spend/at\n\n" (spend/line spent))))))
  (testing "no file"
    (is (= {:spends [] :unreadable 0} (usage/read-spends nil)))))

(deftest the-report
  (let [providers {"anthropic" {:prices {"claude-opus-5-5" {:input 4.0 :output 20.0}}}}
        text (usage/report "usage.edn" providers [spent spent] 1)]
    (testing "a line for each total, the sum, the pauses, and the lines left out"
      (is (str/includes? text "2 calls recorded in usage.edn"))
      (is (re-find #"coding\s+review\s+claude-opus-5-5\s+2\s+200,000\s+0%\s+20,000\s+\$1\.20" text))
      (is (str/includes? text "Total: $1.20,"))
      (is (str/includes? text "Pauses between talk calls"))
      (is (str/includes? text "1 lines could not be read")))
    (testing "a spend with no prices is marked"
      (is (str/includes? (usage/report "usage.edn" {} [spent] 0) "Total: -+,")))
    (testing "nothing recorded yet"
      (is (= "No calls are recorded in usage.edn yet.\n" (usage/report "usage.edn" providers [] 0))))))
