(ns bare-edit.spar.assistants-test
  "Tests that the assistants, and the words that name them, come from one table."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [clojure.test :refer [deftest is testing]]))

(deftest every-assistant
  (doseq [[a {:keys [title document opening]}] assistants/assistants]
    (testing (str a " has a name and an opening note")
      (is (string? title))
      (is (keyword? opening)))
    (testing (str a ": a document assistant is bound to a kind of document")
      (when document
        (is (contains? documents/kinds document))))))

(deftest the-words-of-an-assistant
  (testing "the commands name the assistant"
    (is (= "Start spec assistant" (assistants/start-title :spec)))
    (is (= "Exit exploration assistant" (assistants/exit-title :exploration))))
  (testing "an open session names the command that ends it"
    (is (= "The exploration assistant is open. Run Exit exploration assistant first."
           (assistants/open-text :exploration))))
  (testing "with nothing open, the commands that start a session are named"
    (is (= "Nothing is open. Run Start exploration assistant, Start spec assistant, Start plan assistant or Start coding assistant first."
           (assistants/nothing-open-text)))))
