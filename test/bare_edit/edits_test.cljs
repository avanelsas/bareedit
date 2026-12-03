(ns bare-edit.edits-test
  "Tests that BareSpar makes edits in a text as the editor makes them in a tab."
  (:require [bare-edit.editor :as editor]
            [bare-edit.spar.anchors :as anchors]
            [clojure.test :refer [deftest is]]))

(def ^:private cases
  "Texts and edits, as an accept makes them, in the coordinates of the text."
  [["a b c d" [[2 3 "X"] [6 7 "Y"]]]
   ["abc" [[0 0 ">"] [3 3 "<"]]]
   ["(defn f [])\n" [[0 11 "(defn f [x] x)"] [12 12 "\n(defn g [])"]]]
   ["# Notes\n\nOne\n" [[9 12 "Two"] [13 13 "\nThree\n"]]]
   ["ünïcode ✓ text" [[0 7 "u"] [10 14 "words"]]]
   ["" [[0 0 "new"]]]])

(deftest barespar-makes-edits-as-the-editor-does
  ;; BareSpar may not require the editor's namespaces, so it makes the text with its own rule
  (doseq [[doc edits] cases]
    (is (= (editor/text (editor/with-edits (editor/new-state doc) edits))
           (anchors/apply-edits doc edits))
        (pr-str doc edits))))
