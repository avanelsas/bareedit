(ns bare-edit.documents-test
  "Tests that a document, its headings and its prompt text all come from its kind's template."
  (:require [bare-edit.documents :as documents]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest every-kind
  (doseq [[kind {:keys [title assistant-title a-noun default-path opening]}] documents/kinds]
    (testing (str kind " has what differs by kind")
      (is (every? string? [title assistant-title a-noun default-path]))
      (is (keyword? opening)))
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
             (map second (re-seq #"(?m)^## (.+)$" md)))))))

(deftest sections-text
  (let [text (documents/sections-text :exploration)]
    (testing "it has one line per section, with what it holds and its questions"
      (is (= (count (documents/template :exploration)) (count (str/split-lines text))))
      (is (str/includes? text "Assumptions: Each with a status"))
      (is (str/includes? text "What would make it fail?")))))

(deftest the-words-of-a-kind
  (testing "the commands name the assistant"
    (is (= "Start spec assistant" (documents/start-title :spec)))
    (is (= "Exit exploration assistant" (documents/exit-title :exploration))))
  (testing "a Markdown file Start did not continue is named, with why"
    (is (= "notes/idea.md is not a spec. Its sections differ, so a new one starts."
           (documents/passed-over-text :spec "notes/idea.md"))))
  (testing "an open session names the command that ends it"
    (is (= "There is an exploration open. Run Exit exploration assistant first." (documents/open-text :exploration))))
  (testing "with nothing open, the commands that start a session are named"
    (is (= "Nothing is open. Run Start exploration assistant or Start spec assistant first." (documents/nothing-open-text)))))

(deftest telling-a-kind-by-its-headings
  (is (documents/of-kind? :exploration (documents/markdown :exploration)))
  (is (not (documents/of-kind? :exploration (documents/markdown :spec))))
  (is (not (documents/of-kind? :exploration "# Notes\n\n## Ideas\n")))
  (testing "a heading that a suggestion could not be placed under does not count"
    (is (not (documents/of-kind? :spec (str/replace (documents/markdown :spec) "## Purpose\n" "## Purpose  \n")))))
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
