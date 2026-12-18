(ns bare-edit.spar.documents-test
  "Tests that a document, its headings and its prompt text all come from its kind's template."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.documents :as documents]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest every-kind
  (doseq [[kind {:keys [title a-noun default-path]}] documents/kinds]
    (testing (str kind " has what differs by kind")
      (is (every? string? [title a-noun default-path])))
    (testing (str kind ": every section has a heading, what it holds, and a list of questions")
      (is (every? #(and (string? (:heading %)) (string? (:holds %)) (vector? (:asks %)))
                  (documents/template kind))))
    (testing (str kind ": the headings are distinct and in template order")
      (is (= (map :heading (documents/template kind)) (documents/headings kind)))
      (is (apply distinct? (documents/headings kind))))))

(deftest markdown
  (let [md (documents/markdown :exploration)]
    (testing "it starts with the title and has each heading as a level-two heading, in order"
      (is (str/starts-with? md "# Exploration\n\n"))
      (is (= (documents/headings :exploration)
             (map second (re-seq #"(?m)^## (.+)$" md))))))
  (testing "a section's subheadings follow its heading, as level-three headings, in order"
    (let [md (documents/markdown :plan)
          [from to] (anchors/section-range md "Ingredients")]
      (is (= (map :heading documents/ingredient-groups)
             (map second (re-seq #"(?m)^### (.+)$" (subs md from to))))))))

(deftest sections-text
  (let [text (documents/sections-text :exploration)]
    (testing "it has one line per section, with what it holds and its questions"
      (is (= (count (documents/template :exploration)) (count (str/split-lines text))))
      (is (str/includes? text "Assumptions: Each with a status"))
      (is (str/includes? text "What would make it fail?")))))

(deftest the-words-of-a-kind
  (testing "a Markdown file Start did not continue at once is named, with why and what can be done"
    (is (= "notes/idea.md does not have the sections of a spec. Continue it as a spec, or start a new one."
           (documents/passed-over-text :spec "notes/idea.md"))))
  (testing "a file closed before it was continued is named, with why"
    (is (= "notes/idea.md is no longer open, so it was not continued."
           (documents/closed-text "notes/idea.md")))))

(deftest telling-a-kind-by-its-headings
  (is (documents/of-kind? :exploration (documents/markdown :exploration)))
  (is (not (documents/of-kind? :exploration (documents/markdown :spec))))
  (is (not (documents/of-kind? :exploration "# Notes\n\n## Ideas\n")))
  (testing "a heading that a suggestion could not be placed under does not count"
    (is (not (documents/of-kind? :spec (str/replace (documents/markdown :spec) "## Purpose\n" "##Purpose\n")))))
  (testing "spaces after a heading do not matter"
    (is (documents/of-kind? :spec (str/replace (documents/markdown :spec) "## Purpose\n" "## Purpose  \n"))))
  (testing "text in the sections does not matter, only the headings"
    (is (documents/of-kind? :spec (str (documents/markdown :spec) "More.\n")))))

(deftest the-readiness-of-a-document
  (let [[a b & more] (documents/checks :exploration)]
    (testing "every check of the kind shows, in order, and only an answer that holds makes it hold"
      (is (= (into [{:check a :holds true} {:check b :holds false}]
                   (map (fn [c] {:check c :holds false}) more))
             (documents/readiness :exploration [{:check b :holds false} {:check a :holds true}]))))
    (testing "a check the model left out is open, and an answer for no check of the kind is dropped"
      (is (= (count (documents/checks :exploration))
             (count (documents/readiness :exploration [{:check "Something else" :holds true}]))))
      (is (not-any? :holds (documents/readiness :exploration [{:check "Something else" :holds true}]))))))

(deftest the-progress-of-a-document
  (testing "each section the text has, in the kind's order, with its state"
    (is (= [{:section/heading "Purpose" :section/state :filled}
            {:section/heading "Glossary" :section/state :not-needed}
            {:section/heading "Data" :section/state :empty}]
           (documents/progress :spec (str "# Spec\n\n## Data\n\n## Purpose\n\nA reason.\n\n"
                                          "## Glossary\n\nnot needed.\n")))))
  (testing "a new document has every section, each empty"
    (is (every? #(= :empty (:section/state %)) (documents/progress :plan (documents/markdown :plan))))
    (is (= (documents/required-headings :plan)
           (map :section/heading (documents/progress :plan (documents/markdown :plan))))))
  (testing "a section that holds only its subheadings is empty, and one with an item under them is not"
    (let [md (documents/markdown :plan)
          ingredients (fn [text] (:section/state (first (filter #(= "Ingredients" (:section/heading %))
                                                                (documents/progress :plan text)))))]
      (is (= :empty (ingredients md)))
      (is (= :filled (ingredients (str/replace md "### New\n" "### New\n\n- a.core\n"))))))
  (testing "a text with none of the sections has no progress"
    (is (= [] (documents/progress :spec "# Notes\n\nSome.\n")))))
