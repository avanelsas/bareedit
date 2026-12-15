(ns bare-edit.spar.blind-spots-test
  "Tests of blind spots as values: the areas, the dismissed lines, and what a run keeps."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.blind-spots :as blind-spots]
            [bare-edit.spar.documents :as documents]
            [clojure.test :refer [deftest is testing]]))

(deftest every-document-stage-has-its-areas
  (doseq [kind (keys documents/kinds)
          :let [stage (assistants/stage kind)]]
    (testing (str stage " has areas, each named once, with what it asks")
      (is (seq (blind-spots/names stage)))
      (is (apply distinct? (blind-spots/names stage)))
      (is (every? #(and (string? (:name %)) (string? (:asks %))) (get blind-spots/areas stage))))))

(deftest every-document-ends-with-an-optional-blind-spots-section
  (doseq [kind (keys documents/kinds)]
    (testing (str kind ": a new document has it, and one without it is still of the kind")
      (let [md (documents/markdown kind)
            [from] (anchors/section-range md documents/blind-spots-heading)]
        (is (= documents/blind-spots-heading (last (documents/headings kind))))
        (is (some? from))
        (is (documents/of-kind? kind (subs md 0 (- from (count "## Blind spots\n")))))
        (is (not-any? #(= documents/blind-spots-heading (:section/heading %)) (documents/progress kind md)))))))

(deftest dismissed-areas-are-read-from-the-section
  (let [md (str (documents/markdown :spec) "\n" (blind-spots/dismissed-line "Undo") "\n"
                (blind-spots/dismissed-line "Privacy and security") "\n- A note of my own.\n")]
    (is (= #{"Undo" "Privacy and security"} (blind-spots/dismissed md))))
  (testing "a line elsewhere in the document does not count, nor does a document without the section"
    (is (= #{} (blind-spots/dismissed "# Spec\n\n## Purpose\n\n- Undo: dismissed\n")))))

(deftest a-document-without-the-section-gets-it-at-its-end
  (let [text "# Spec\n\n## Purpose\n\nA reason.\n"
        edit (blind-spots/section-edit text)
        after (anchors/apply-edits text [edit])]
    (is (= "# Spec\n\n## Purpose\n\nA reason.\n\n## Blind spots\n" after))
    (is (nil? (blind-spots/section-edit after)))))

(deftest a-run-keeps-what-is-new-up-to-its-count
  (let [b (fn [area] {:blind-spot/area area :blind-spot/missing "Not touched." :blind-spot/question "Does it matter?"})
        found [(b "Undo") (b "Edges") (b "Undo") (b "Failure") (b "Concurrency")]]
    (testing "known areas and repeats are left out, and no more than the count is kept"
      (is (= ["Edges" "Failure"] (map :blind-spot/area (blind-spots/fresh found #{"Undo"} 2))))
      (is (= [] (blind-spots/fresh found #{} 0))))))

(deftest a-blind-spot-is-a-point-that-dismisses-its-area
  (is (= {:why "Undo" :point "Nothing undoes a save.\n\nDoes a save need undo?"
          :edit {:section "Blind spots" :op "add" :find "" :text "- Undo: dismissed"}}
         (blind-spots/point (blind-spots/from-reply {:area "Undo" :missing "Nothing undoes a save."
                                                     :question "Does a save need undo?" :extra 1})))))
