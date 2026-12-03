(ns bare-edit.spar.scope-test
  "Tests of the scope of a question about code, from a text and its form ranges."
  (:require [bare-edit.spar.scope :as scope]
            [clojure.test :refer [deftest is testing]]))

(def ^:private text
  "Two top-level forms that meet, and one after a blank line."
  "(def a 1)(def b 2)\n\n(defn c [] 3)")

(def ^:private forms
  "The ranges of the top-level forms of [[text]]."
  [[0 9] [9 18] [20 33]])

(deftest the-form-at-a-place
  (testing "inside a form"
    (is (= [20 33] (scope/top-form forms 25))))
  (testing "on a form's ends"
    (is (= [20 33] (scope/top-form forms 20)))
    (is (= [20 33] (scope/top-form forms 33))))
  (testing "where two forms meet, the left one"
    (is (= [0 9] (scope/top-form forms 9))))
  (testing "between forms, none"
    (is (nil? (scope/top-form forms 19)))))

(deftest the-scope-of-a-range
  (testing "a range with text is the range, and names the form that holds its start"
    (is (= {:from 1 :to 4 :text "def" :form "(def a 1)"} (scope/scope-of text forms 1 4))))
  (testing "a place inside a form is the whole form"
    (is (= {:from 20 :to 33 :text "(defn c [] 3)" :form "(defn c [] 3)"} (scope/scope-of text forms 25 25))))
  (testing "a place between forms is that place, with no text"
    (is (= {:from 19 :to 19 :text "" :form nil} (scope/scope-of text forms 19 19)))))
