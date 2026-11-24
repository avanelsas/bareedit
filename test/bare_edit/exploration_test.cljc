(ns bare-edit.exploration-test
  "Tests that the document, the headings and the prompt text all come from the template."
  (:require [bare-edit.exploration :as exploration]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest template
  (testing "every section has a heading, what it holds, and a list of questions"
    (is (every? #(and (string? (:heading %)) (string? (:holds %)) (vector? (:asks %)))
                exploration/template)))
  (testing "the headings are distinct and in template order"
    (is (= (map :heading exploration/template) exploration/headings))
    (is (apply distinct? exploration/headings))))

(deftest markdown
  (let [md (exploration/markdown)]
    (testing "it starts with the title and has each heading as a level-two heading, in order"
      (is (str/starts-with? md "# Exploration\n\n"))
      (is (= exploration/headings
             (map second (re-seq #"(?m)^## (.+)$" md)))))))

(deftest sections-text
  (let [text (exploration/sections-text)]
    (testing "it has one line per section, with what it holds and its questions"
      (is (= (count exploration/template) (count (str/split-lines text))))
      (is (str/includes? text "Assumptions: Each with a status"))
      (is (str/includes? text "What would make it fail?")))))
