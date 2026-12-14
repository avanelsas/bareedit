(ns bare-edit.spar.plan-test
  "Tests reading a plan's steps from its Markdown."
  (:require [bare-edit.spar.documents :as documents]
            [bare-edit.spar.plan :as plan]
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
    (is (str/includes? (:holds (first (filter #(= plan/steps-heading (:heading %)) documents/plan-template))) (plan/statuses-text)))))

(deftest a-step-changes-status
  (let [step (plan/step-numbered a-plan 2)]
    (is (= "Make cards" (:name step)))
    (is (nil? (plan/step-numbered a-plan 3)))
    (testing "the edit finds the step's first line and changes only its status"
      (is (= {:find "- **2. Make cards** (doing)" :text "- **2. Make cards** (done)"}
             (plan/status-edit step :done))))))

(deftest an-answer-read-against-the-plan
  (testing "the current step is proposed done, and the next step is named from the plan"
    (let [{:keys [propose facts]} (plan/answer a-plan {:done {:step 2} :next {:step 4 :why "Left."}})]
      (is (= 2 (:number propose)))
      (is (= {:next {:number 4 :name "Review the cards" :why "Left."}} facts))))
  (testing "only the current step can be proposed done"
    (is (= {:propose nil :facts {:not-current 4 :next {:number 4 :name "Review the cards" :why "."}}}
           (plan/answer a-plan {:done {:step 4} :next {:step 4 :why "."}}))))
  (testing "a step done already, or one the plan does not have, is not proposed"
    (is (= {:propose nil :facts {:done-already 1 :left [2 4]}}
           (plan/answer a-plan {:done {:step 1} :next nil})))
    (is (= {:not-in-plan [9 7] :left [2 4]}
           (:facts (plan/answer a-plan {:done {:step 9} :next {:step 7}})))))
  (testing "every step done is read from the plan, not taken from the model"
    (is (= {:all-done? true}
           (:facts (plan/answer (str/replace a-plan "(open)" "(done)") {:done {:step 2} :next nil}))))
    (is (= {:left [2 4]} (:facts (plan/answer a-plan {:done nil :next nil}))))))

#?(:clj
   (deftest the-usage-shows-the-step-the-reader-reads
     (testing "the example step in docs/usage.md is the one the prompts show"
       (is (str/includes? (slurp "docs/usage.md") (plan/step-text plan/example-step))))))
