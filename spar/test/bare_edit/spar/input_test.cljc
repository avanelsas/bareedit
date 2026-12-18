(ns bare-edit.spar.input-test
  "Tests reading what the developer types: answers, controls and talk."
  (:require [bare-edit.spar.input :as input]
            [clojure.test :refer [are deftest is testing]]))

(deftest answers
  (are [line ctx want] (= want (input/interpret line ctx))
    "yes"          {:latest 12} {:answer :accepted :ids [12] :said "yes"}
    " Y "          {:latest 12} {:answer :accepted :ids [12] :said "Y"}
    "no"           {:latest 12} {:answer :rejected :ids [12] :said "no"}
    "yes 3"        {}           {:answer :accepted :ids [3]}
    "no 2   4"     {}           {:answer :rejected :ids [2 4]}
    "yes all"      {}           {:answer :accepted :which :latest}
    "No All"       {}           {:answer :rejected :which :latest}
    "dismiss all"  {}           {:answer :dismissed :which :blind-spots}
    "dismiss 1, 2" {}           {:answer :dismissed :ids [1 2]}
    "dismiss 1,2." {}           {:answer :dismissed :ids [1 2]}
    "yes #3 #4"    {}           {:answer :accepted :ids [3 4]}
    "no 3:"        {}           {:answer :rejected :ids [3]}
    "no stale"     {}           {:answer :rejected :which :stale}
    "discard"      {:exit-question? true} {:answer :rejected :which :pending :exit true}))

(deftest parsing-needs-no-moment
  (are [line want] (= want (input/parse line))
    " Yes "      {:answer :accepted :bare true :text "Yes"}
    "n"          {:answer :rejected :bare true :text "n"}
    "discard"    {:discard true :text "discard"}
    "yes 4"      {:answer :accepted :ids [4]}
    "   "        nil))

(deftest the-moment-resolves
  (testing "a bare answer takes the latest pending suggestion, or is talk"
    (is (= {:answer :rejected :ids [5] :said "no"} (input/in-context {:answer :rejected :bare true :text "no"} {:latest 5})))
    (is (= {:talk "no"} (input/in-context {:answer :rejected :bare true :text "no"} {}))))
  (testing "anything else is unchanged"
    (is (= {:control :files} (input/in-context {:control :files} {:latest 5})))))

(deftest bare-answers-are-bound-to-their-moment
  (testing "with no pending suggestion from the latest reply, a bare yes or no is talk"
    (is (= {:talk "yes"} (input/interpret "yes" {:latest nil})))
    (is (= {:talk "no"} (input/interpret "no" {}))))
  (testing "discard is talk unless the exit question is the latest thing in the pane"
    (is (= {:talk "discard"} (input/interpret "discard" {})))))

(deftest controls
  (are [line want] (= want (input/interpret line {}))
    "pending"                 {:control :pending}
    "Request"                 {:control :request}
    "files"                   {:control :files}
    "read notes/idea.md"      {:control :read :path "notes/idea.md"}
    "forget README.md"        {:control :forget :path "README.md"}
    "read notes/Idea.MD"      {:control :read :path "notes/Idea.MD"}
    "read ./notes//idea.md"   {:control :read :path "notes/idea.md"}))

(deftest talking-about-a-blind-spot
  (are [line want] (= want (dissoc (input/interpret line {}) :text))
    "talk 1"                   {:control :talk-about :id 1}
    "Talk #1"                  {:control :talk-about :id 1}
    "talk 1:"                  {:control :talk-about :id 1}
    "talk 1."                  {:control :talk-about :id 1}
    "talk 1: Use a Lock"       {:control :talk-about :id 1 :reply "Use a Lock"}
    "talk #12 :two\n\nlines: 2" {:control :talk-about :id 12 :reply "two\n\nlines: 2"}
    "talk 1: 2"                {:control :talk-about :id 1 :reply "2"}
    "talk 1.: x"               {:control :talk-about :id 1 :reply "x"})
  (testing "the typed line is kept, so that it can be given back"
    (is (= "Talk 1: A" (:text (input/interpret " Talk 1: A " {})))))
  (testing "without one number, it is talk"
    (are [line] (= {:talk line} (input/interpret line {}))
      "talk"
      "talk :"
      "talk 1, 2"
      "talk 2 me about cost"
      "talk about 1: the lock"
      "talk 99999999999999999999: x"
      "dismiss 99999999999999999999")))

(deftest talk
  (are [line] (= {:talk line} (input/interpret line {:latest 12}))
    "yes, but shorter"
    "yes please"
    "yes ,"
    "yes 3.5"
    "no 3?"
    "no 12 or 13"
    "read the problem again"
    "read carefully"
    "what is pending?")
  (testing "the text is trimmed, and an empty line is nothing"
    (is (= {:talk "challenge this"} (input/interpret "  challenge this \n" {})))
    (is (nil? (input/interpret "   " {})))))

(deftest levels-are-controls-where-the-chat-climbs-them
  (is (= {:control :more} (input/interpret "more" {:levels? true})))
  (is (= {:control :new} (input/interpret " New " {:levels? true})))
  (is (= {:control :callers} (input/interpret "callers" {:levels? true})))
  (testing "elsewhere they are talk"
    (is (= {:talk "less"} (input/interpret "less" {})))
    (is (= {:talk "callers"} (input/interpret "callers" {})))))

(deftest review-and-advice-are-controls-of-the-coding-chat
  (is (= {:control :review :scope nil :lens nil} (input/interpret "review" {:levels? true})))
  (is (= {:control :review :scope :file :lens "bugs"} (input/interpret "review file bugs" {:levels? true})))
  (is (= {:control :review :scope nil :lens "bugs"} (input/interpret "Review bugs" {:levels? true})))
  (is (= {:control :review :scope :changes :lens "bugs"} (input/interpret "review changes bugs" {:levels? true})))
  (is (= {:control :advice :id 3} (input/interpret "advice 3" {:levels? true})))
  (is (= {:control :advice :id 3} (input/interpret "advice #3:" {:levels? true})))
  (is (= {:control :lenses :lens nil} (input/interpret "lenses" {:levels? true})))
  (is (= {:control :principles} (input/interpret "Principles" {})))
  (is (= {:control :lenses :lens "bugs"} (input/interpret "lenses bugs" {:levels? true})))
  (testing "a longer line is talk, and so is review elsewhere"
    (is (= {:talk "review this please now"} (input/interpret "review this please now" {:levels? true})))
    (is (= {:talk "review"} (input/interpret "review" {})))))

