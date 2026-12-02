(ns bare-edit.spar.words-test
  "Tests the words made from lists."
  (:require [bare-edit.spar.words :as words]
            [clojure.test :refer [deftest is]]))

(deftest a-series-of-words
  (is (= "" (words/series [] "and")))
  (is (= "a" (words/series ["a"] "and")))
  (is (= "a or b" (words/series ["a" "b"] "or")))
  (is (= "a, b and c" (words/series '("a" "b" "c") "and"))))
