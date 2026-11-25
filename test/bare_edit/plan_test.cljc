(ns bare-edit.plan-test
  "Tests reading a plan's steps from its Markdown."
  (:require [bare-edit.documents :as documents]
            [bare-edit.plan :as plan]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private a-plan
  "A plan with three steps, one written another way."
  (str/replace (documents/markdown :plan) "## Steps\n"
               (str "## Steps\n\n"
                    "- **1. Find the marks** (done)\n  Delivers: marked parts as values.\n  Covers: Acceptance 1.\n"
                    "- **2. Make cards** (doing)\n  Delivers: a card per mark.\n"
                    "- 3. Review them, open\n"
                    "- **4. Review the cards** (open)\n  Check: review three cards.\n")))

(deftest the-steps-of-a-plan
  (let [ss (plan/steps a-plan)]
    (testing "each step is its number, name, status and text"
      (is (= [[1 "Find the marks" :done] [2 "Make cards" :doing] [4 "Review the cards" :open]]
             (map (juxt :number :name :status) ss)))
      (is (= "- **1. Find the marks** (done)\n  Delivers: marked parts as values.\n  Covers: Acceptance 1."
             (:text (first ss)))))
    (testing "a step written another way is not a step, and stays in the text before it"
      (is (str/includes? (:text (second ss)) "- 3. Review them, open"))))
  (testing "a plan with no Steps section has none"
    (is (= [] (plan/steps "# Notes\n")))))

(deftest the-step-being-worked-on
  (is (= "Make cards" (:name (plan/current-step a-plan))))
  (testing "with none doing, the first open one"
    (is (= "Review the cards" (:name (plan/current-step (str/replace a-plan "(doing)" "(done)"))))))
  (testing "with every step done, none"
    (is (nil? (plan/current-step (str/replace (str/replace a-plan "(doing)" "(done)") "(open)" "(done)"))))))

(deftest a-step-is-written-as-it-is-read
  (testing "the example step the prompts show reads back as the step it is"
    (let [md (str "# Plan\n\n## Steps\n\n" (plan/step-text plan/example-step) "\n\n## Risks\n")]
      (is (= (select-keys plan/example-step [:number :name :status])
             (select-keys (first (plan/steps md)) [:number :name :status])))
      (is (= (plan/step-text plan/example-step) (:text (first (plan/steps md)))))))
  (testing "the template names the statuses the reader knows"
    (is (str/includes? (:holds (second documents/plan-template)) (plan/statuses-text)))))
