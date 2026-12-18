(ns bare-edit.spar.anchors-test
  "Tests placing suggestions, following them through changes, their status, and accepting."
  (:require [bare-edit.spar.anchors :as anchors]
            [clojure.test :refer [are deftest is testing]]))

(def ^:private doc
  "A small exploration document."
  (str "# Exploration\n\n"
       "## The problem\n\nNotes never become cards.\n\n"
       "## Assumptions\n\n- My notes hold good questions.\n- I review.\n\n"
       "## Unknowns\n\n"))

(defn- at
  "The index of the first occurrence of `s` in [[doc]]."
  [s]
  (.indexOf ^String doc ^String s))

(defn- apply-edits
  "The text `s` after the `edits` of one change, given in the coordinates before it."
  [s edits]
  (reduce (fn [t [from to inserted]] (str (subs t 0 from) inserted (subs t to)))
          s
          (reverse (sort-by first edits))))

(deftest sections
  (testing "a section's body runs from after its heading to the next level-two heading"
    (let [[from to] (anchors/section-range doc "Assumptions")]
      (is (= "\n- My notes hold good questions.\n- I review.\n\n" (subs doc from to)))))
  (testing "the last section runs to the end, and a missing one is nil"
    (is (= [(dec (count doc)) (count doc)] (anchors/section-range doc "Unknowns")))
    (is (nil? (anchors/section-range doc "Tensions"))))
  (testing "a heading on the last line, with no newline after it, has an empty body at the end"
    (is (= [19 19] (anchors/section-range "# Plan\n\n## Unknowns" "Unknowns")))
    (is (= [11 11] (anchors/section-range "## Unknowns" "Unknowns")))
    (is (nil? (anchors/section-range "## Unknowns later" "Unknowns")))))

(deftest placing
  (are [s want] (= want (anchors/place doc s))
    {:suggestion/section "Assumptions" :suggestion/op :replace :suggestion/find "good questions"}
    {:at [(at "good questions") (+ (at "good questions") 14)]}

    {:suggestion/section "Assumptions" :suggestion/op :add :suggestion/find "I review."}
    {:at [(at "I review.") (+ (at "I review.") 9)]}

    {:suggestion/section "Assumptions" :suggestion/op :add :suggestion/find ""}
    {:at [(+ (at "I review.") 9) (+ (at "I review.") 9)]}

    {:suggestion/section "Unknowns" :suggestion/op :add :suggestion/find ""}
    {:at [(dec (count doc)) (dec (count doc))]})
  (testing "text that is missing from the section, or occurs twice, is not placed"
    (is (= {:problem {:reason :not-found :count 0}}
           (anchors/place doc {:suggestion/section "Assumptions" :suggestion/op :replace :suggestion/find "Notes never"})))
    (is (= {:problem {:reason :not-found :count 2}}
           (anchors/place doc {:suggestion/section "Assumptions" :suggestion/op :delete :suggestion/find "- "})))
    (is (= {:problem {:reason :no-section :count 0}}
           (anchors/place doc {:suggestion/section "Tensions" :suggestion/op :add :suggestion/find ""})))))

(deftest following
  (let [r [10 20]]
    (are [edits want] (= want (anchors/follow r {:change/version 1 :change/by :developer :change/edits edits}))
      [[0 0 "abc"]]    {:range [13 23]}
      [[30 35 ""]]     {:range [10 20]}
      [[0 5 ""]]       {:range [5 15]}
      [[10 10 "x"]]    {:range [11 21]}
      [[20 20 "x"]]    {:range [10 20]}
      [[5 10 "yy"]]    {:range [7 17]}
      [[0 0 "a"] [30 30 "b"]] {:range [11 21]}))
  (testing "a change inside, across an end, or an insertion strictly inside touches it"
    (doseq [edits [[[12 14 "x"]] [[5 11 ""]] [[19 25 ""]] [[15 15 "x"]]]]
      (is (:touched (anchors/follow [10 20] {:change/version 1 :change/by :developer :change/edits edits}))
          (pr-str edits))))
  (testing "an empty range moves past text inserted where it is, and is touched only from both sides"
    (is (= {:range [13 13]} (anchors/follow [10 10] {:change/edits [[10 10 "abc"]]})))
    (is (:touched (anchors/follow [10 10] {:change/edits [[8 12 ""]]})))))

(deftest anchors-now
  (let [s {:suggestion/id 1 :suggestion/version 2 :suggestion/at [10 20]}
        changes [{:change/version 1 :change/by :developer :change/edits [[0 0 "zzz"]]}
                 {:change/version 2 :change/by :developer :change/edits [[0 0 "zzz"]]}
                 {:change/version 3 :change/by :developer :change/edits [[0 0 "a"]]}
                 {:change/version 4 :change/by [7] :change/edits [[30 31 ""]]}]]
    (testing "only changes after the suggestion's version move it"
      (is (= {:range [11 21]} (anchors/anchor-now s changes))))
    (testing "the first change that touches it is named"
      (is (= 5 (:change/version (:touched (anchors/anchor-now s (conj changes {:change/version 5
                                                                               :change/by :developer
                                                                               :change/edits [[12 13 ""]]})))))))
    (testing "a suggestion with no place stays unplaced"
      (is (= {:unplaced true} (anchors/anchor-now {:suggestion/version 0 :suggestion/at nil} changes))))))

(deftest statuses
  (let [s {:suggestion/id 3 :suggestion/version 0 :suggestion/at [10 20]}
        touch [{:change/version 1 :change/by [9] :change/edits [[12 13 ""]]}]]
    (are [decision changes earlier want] (= want (anchors/status s decision changes earlier))
      {:decision/answer :accepted} touch [] {:status :accepted}
      {:decision/answer :rejected} []    [] {:status :rejected}
      nil                          touch [] {:status :stale :change (first touch)}
      nil                          []    [{:suggestion/id 2 :suggestion/at [15 25]}] {:status :conflicting :with 2}
      nil                          []    [{:suggestion/id 2 :suggestion/at [20 25]}] {:status :pending :range [10 20]})
    (is (= {:status :unplaced} (anchors/status (assoc s :suggestion/at nil) nil [] [])))))

(deftest accepting
  (let [replace {:suggestion/id 1 :suggestion/op :replace
                 :suggestion/text "Only marked parts hold good questions."}
        add     {:suggestion/id 2 :suggestion/op :add :suggestion/text "- Cards get reviewed."}
        delete  {:suggestion/id 3 :suggestion/op :delete}
        r1 [(at "My notes") (+ (at "My notes") 29)]
        r2 [(+ (at "I review.") 9) (+ (at "I review.") 9)]
        r3 [(at "Notes never") (+ (at "Notes never") 25)]]
    (testing "one edit per kind"
      (is (= [(first r1) (second r1) (:suggestion/text replace)] (anchors/edit-for doc replace r1)))
      (is (= [(second r2) (second r2) "\n- Cards get reviewed."] (anchors/edit-for doc add r2)))
      (is (= [(first r3) (second r3) ""] (anchors/edit-for doc delete r3))))
    (testing "several, in document order, as one change"
      (let [{:keys [edits ids skipped]} (anchors/edits-for doc [{:suggestion add :range r2}
                                                            {:suggestion replace :range r1}
                                                            {:suggestion delete :range r3}])]
        (is (= [3 1 2] ids))
        (is (= [] skipped))
        (is (= (str "# Exploration\n\n## The problem\n\n\n\n"
                    "## Assumptions\n\n- Only marked parts hold good questions.\n- I review.\n- Cards get reviewed.\n\n"
                    "## Unknowns\n\n")
               (apply-edits doc edits)))))
    (testing "one that overlaps an earlier one is skipped"
      (is (= {:edits [(anchors/edit-for doc replace r1)] :ids [1] :skipped [4]}
             (anchors/edits-for doc [{:suggestion replace :range r1}
                                 {:suggestion {:suggestion/id 4 :suggestion/op :delete} :range [(+ 5 (first r1)) (second r1)]}]))))))

(deftest the-edit-between-two-texts
  (are [old new edit] (= edit (anchors/edit-between old new))
    "abc"  "abc"  nil
    "abc"  "abXc" [2 2 "X"]
    "abc"  "ac"   [1 2 ""]
    "abc"  "aYc"  [1 2 "Y"]
    ""     "new"  [0 0 "new"]
    "aaa"  "aaaa" [3 3 "a"])
  (testing "the edit turns the old text into the new"
    (let [old "## A\n\nsome text\n" new "## A\n\nsome other text\n"
          [from to inserted] (anchors/edit-between old new)]
      (is (= new (str (subs old 0 from) inserted (subs old to)))))))

(deftest adding-a-paragraph
  (let [accept (fn [d s]
                 (let [{:keys [at]} (anchors/place d s)]
                   (apply-edits d [(anchors/edit-for d s at)])))
        add (fn [section text] {:suggestion/op :add :suggestion/section section :suggestion/find "" :suggestion/text text})]
    (are [d s result] (= result (accept d s))
      ;; an empty section, followed by a heading
      "## A\n\n## B\n"            (add "A" "Idea.")           "## A\n\nIdea.\n\n## B\n"
      ;; a section with a paragraph: the new one does not join it
      "## A\n\nOne.\n\n## B\n"  (add "A" "Two.")            "## A\n\nOne.\n\nTwo.\n\n## B\n"
      ;; a list item after a list item stays in the list
      "## A\n\n- a\n\n## B\n"   (add "A" "- b")             "## A\n\n- a\n- b\n\n## B\n"
      ;; a paragraph after a list is a paragraph of its own
      "## A\n\n- a\n\n## B\n"   (add "A" "Then.")           "## A\n\n- a\n\nThen.\n\n## B\n"
      ;; the last section, at the end of the document
      "## A\n\nOne.\n"            (add "A" "Two.")            "## A\n\nOne.\n\nTwo.\n"
      ;; after an item in the middle of a list
      "## A\n\n- a\n- c\n"       {:suggestion/op :add :suggestion/section "A" :suggestion/find "- a" :suggestion/text "- b"}
      "## A\n\n- a\n- b\n- c\n")))

(deftest adding-two-at-one-place
  (let [accept (fn [d t1 t2]
                 (let [s (fn [id t] {:suggestion/id id :suggestion/op :add :suggestion/section "A"
                                     :suggestion/find "" :suggestion/text t})
                       {:keys [at]} (anchors/place d (s 1 t1))
                       {:keys [edits ids]} (anchors/edits-for d [{:suggestion (s 1 t1) :range at}
                                                                 {:suggestion (s 2 t2) :range at}])]
                   (is (= [1 2] ids))
                   (apply-edits d edits)))]
    (are [d t1 t2 result] (= result (accept d t1 t2))
      ;; paragraphs stay apart, and items make one list, at the end of the document, which
      ;; keeps its last newline
      "## A\n"               "One." "Two." "## A\n\nOne.\n\nTwo.\n"
      "## A\n"               "- a"  "- b"  "## A\n\n- a\n- b\n"
      "## A"                 "- a"  "- b"  "## A\n\n- a\n- b"
      ;; and before the next heading
      "## A\n\n## B\n"       "One." "Two." "## A\n\nOne.\n\nTwo.\n\n## B\n"
      "## A\n\n## B\n"       "- a"  "- b"  "## A\n\n- a\n- b\n\n## B\n"
      "## A\n\n- z\n\n## B\n" "- a"  "- b"  "## A\n\n- z\n- a\n- b\n\n## B\n"
      "## A\n\nZ.\n\n## B\n"  "- a"  "Two." "## A\n\nZ.\n\n- a\n\nTwo.\n\n## B\n")))

(deftest reading-headings
  (testing "spaces after a heading do not matter, and a carriage return ends its line too"
    (is (= [16 18] (anchors/section-range "## Blind spots \nx\n" "Blind spots")))
    (is (= [6 12] (anchors/section-range "## X\r\nbody\r\n" "X"))))
  (testing "a heading in a code block is no heading, and does not end a section"
    (let [d "# Doc\n\n```\n## B\n```\n\n## B\n- a\n"]
      (is (= "- a\n" (apply subs d (anchors/section-range d "B")))))
    (let [d "## X\nbody\n~~~\n## Y\n~~~\nmore\n"]
      (is (= "body\n~~~\n## Y\n~~~\nmore\n" (apply subs d (anchors/section-range d "X"))))))
  (testing "a heading of level one ends a section, and one of level three does not"
    (let [d "## X\na\n### Y\nb\n# Z\nc\n"]
      (is (= "a\n### Y\nb\n" (apply subs d (anchors/section-range d "X"))))))
  (testing "a heading needs a space after its marks"
    (is (nil? (anchors/section-range "##X\n" "X")))))

(deftest accepting-together-gives-what-one-at-a-time-gives
  (let [add (fn [t] {:suggestion/op :add :suggestion/section "X" :suggestion/find "" :suggestion/text t})
        change (fn [op find t] {:suggestion/op op :suggestion/section "X" :suggestion/find find :suggestion/text t})
        together (fn [d & ss]
                   (let [ss (map-indexed #(assoc %2 :suggestion/id %1) ss)
                         {:keys [edits ids]} (anchors/edits-for d (for [s ss] {:suggestion s :range (:at (anchors/place d s))}))]
                     (is (= (range (count ss)) ids))
                     (apply-edits d edits)))]
    (are [d ss result] (= result (apply together d ss))
      ;; a delete or a replace, with an addition after it in its section
      "## X\nPara\n"         [(change :delete "Para" nil) (add "New")]        "## X\n\nNew\n"
      "## X\nPara\n"         [(change :replace "Para" "- a") (add "- b")]     "## X\n- a\n- b\n"
      "## X\n- a\n"          [(change :replace "- a" "Para") (add "- b")]     "## X\nPara\n\n- b\n"
      ;; text that ends in newlines adds no more blank lines
      "## X\nPara\n\n## Y\n" [(add "New\n\n")]                             "## X\nPara\n\nNew\n\n## Y\n"
      ;; three at one place, before the next section
      "## X\n\n## Y\n"      [(add "- a") (add "- b") (add "Para.")]          "## X\n\n- a\n- b\n\nPara.\n\n## Y\n"
      ;; at the end of an empty section, also at the end of the document
      "Text.\n\n## X\n"     [(add "- a") (add "- b") (add "- c")]            "Text.\n\n## X\n\n- a\n- b\n- c\n")))

(deftest the-point-of-a-stale-suggestion
  (let [s {:suggestion/at [10 20] :suggestion/version 0}]
    (are [changes p] (= p (anchors/point-now s changes))
      []                                                    10
      [{:change/version 1 :change/edits [[0 0 "abc"]]}]     13
      [{:change/version 1 :change/edits [[12 15 "x"]]}]     10
      [{:change/version 1 :change/edits [[5 12 "x"]]}]      6
      [{:change/version 1 :change/edits [[0 2 ""]]}
       {:change/version 2 :change/edits [[30 31 ""]]}]      8)
    (is (nil? (anchors/point-now {:suggestion/at nil :suggestion/version 0} [])))))

(deftest placing-and-accepting-code
  (let [code "(defn f\n  [x]\n  (inc x))\n\n(defn g [y] (inc y))\n"
        f [0 23]]
    (testing "an edit is placed within the form asked about, not elsewhere in the file"
      (is (= {:at [16 23]} (anchors/place-in code f {:suggestion/op :replace :suggestion/find "(inc x)"})))
      (is (= {:problem {:reason :not-found :count 0}} (anchors/place-in code f {:suggestion/op :replace :suggestion/find "(inc y)"}))))
    (testing "an addition with no find goes after the form, as a form of its own"
      (is (= {:at [23 23]} (anchors/place-in code f {:suggestion/op :add :suggestion/find ""})))
      (is (= [23 23 "\n\n(defn h [])"] (anchors/edit-for code {:suggestion/op :add :suggestion/find "" :suggestion/text "(defn h [])"} [23 23] :clojure))))
    (testing "an addition after code inside the form goes on the next line"
      (is (= [12 12 "\n  ;; why"] (anchors/edit-for code {:suggestion/op :add :suggestion/find "[x]" :suggestion/text "  ;; why"} [9 12] :clojure))))))


(deftest making-edits-in-a-text
  (testing "each edit replaces its range, in the coordinates of the text before"
    (is (= "a X c Y" (anchors/apply-edits "a b c d" [[2 3 "X"] [6 7 "Y"]]))))
  (testing "an insertion and a deletion"
    (is (= "ab-c" (anchors/apply-edits "abc" [[2 2 "-"]])))
    (is (= "ac" (anchors/apply-edits "abc" [[1 2 ""]]))))
  (testing "no edits leave the text"
    (is (= "abc" (anchors/apply-edits "abc" [])))))

(deftest additions-at-one-empty-place-do-not-conflict
  (let [add (fn [id at] {:suggestion/id id :suggestion/op :add :suggestion/at at})
        replace (fn [id at] {:suggestion/id id :suggestion/op :replace :suggestion/at at})]
    (testing "two additions at the same empty place go in one after the other"
      (is (= :pending (:status (anchors/status-at (add 2 [5 5]) nil {:range [5 5]} [(add 1 [5 5])])))))
    (testing "an addition after the same text, or a replacement there, still conflicts"
      (is (= {:status :conflicting :with 1}
             (anchors/status-at (add 2 [3 5]) nil {:range [3 5]} [(add 1 [3 5])])))
      (is (= {:status :conflicting :with 1}
             (anchors/status-at (replace 2 [3 5]) nil {:range [3 5]} [(replace 1 [3 5])]))))))
