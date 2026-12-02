(ns bare-edit.assistant.diff-test
  "Tests the line diff a review of the changes sends."
  (:require [bare-edit.assistant.diff :as diff]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest the-lines-that-changed
  (is (= [[:same "a"] [:gone "b"] [:added "B"] [:same "c"]] (diff/line-changes "a\nb\nc" "a\nB\nc")))
  (is (= [[:added "x"]] (diff/line-changes "" "x")))
  (testing "the old lines and the new ones can be read back from the changes"
    (let [old "# T\n\n## A\n\none\ntwo\n\n## B\n" new "# T\n\n## A\n\none\n2\nthree\n\n## B\n\nnew\n"
          changes (diff/line-changes old new)]
      (is (= old (str/join "\n" (keep (fn [[m l]] (when (not= :added m) l)) changes))))
      (is (= new (str/join "\n" (keep (fn [[m l]] (when (not= :gone m) l)) changes)))))))

(deftest the-text-of-a-diff
  (is (nil? (diff/text "same\n" "same\n")))
  (is (= "  b\n  c\n- d\n+ D\n  e\n  f" (diff/text "a\nb\nc\nd\ne\nf\ng" "a\nb\nc\nD\ne\nf\ng")))
  (testing "unchanged lines between two changes far apart are left out"
    (let [old (str/join "\n" (map str (range 20)))
          new (-> old (str/replace "\n3\n" "\nthree\n") (str/replace "\n15\n" "\nfifteen\n"))]
      (is (= ["  1" "  2" "- 3" "+ three" "  4" "  5" "…" "  13" "  14" "- 15" "+ fifteen" "  16" "  17"]
             (str/split-lines (diff/text old new)))))))

(deftest a-small-change-in-a-long-text
  (let [old (str/join "\n" (map #(str "line " %) (range 300)))
        new (str/replace old "line 150" "line one hundred and fifty")]
    (testing "only the changed line differs, with its context"
      (is (= ["  line 148" "  line 149" "- line 150" "+ line one hundred and fifty" "  line 151" "  line 152"]
             (str/split-lines (diff/text old new)))))
    (testing "a line repeated at both ends is not counted twice"
      (let [changes (diff/line-changes "a\na" "a\na\na")]
        (is (= 3 (count changes)))
        (is (= {:same 2 :added 1} (frequencies (map first changes))))))))
