(ns bare-edit.assistant.json-test
  "Tests reading the model's JSON reply, whole and while it is still arriving."
  (:require [bare-edit.assistant.json :as json]
            [clojure.test :refer [are deftest is testing]]))

(deftest parse
  (are [text want] (= want (json/parse text))
    "{}"                                   {}
    " {\"a\": 1, \"b\": [true, false, null]} " {:a 1 :b [true false nil]}
    "{\"a\": {\"b\": \"c\"}}"              {:a {:b "c"}}
    "[1, -2, 3.5, 1e2]"                    [1 -2 3.5 100.0]
    "\"x\\\"y\\\\z\\n\\u00e9\""             "x\"y\\z\né"
    "  "                                   nil
    "5"                                    5
    " -2.5 "                               -2.5
    "true"                                 true)
  (testing "text that is not one valid JSON value throws"
    (is (thrown? #?(:clj Exception :cljs js/Error) (json/parse "{\"a\": }")))
    (is (thrown? #?(:clj Exception :cljs js/Error) (json/parse "{} {}")))))

(deftest decode-string
  (testing "escapes are decoded"
    (is (= "a\"b\\c/d\te" (json/decode-string "a\\\"b\\\\c\\/d\\te"))))
  (testing "a cut-off escape at the end is left out"
    (is (= "ab" (json/decode-string "ab\\")))
    (is (= "ab" (json/decode-string "ab\\u00")))
    (is (= "abé" (json/decode-string "ab\\u00e9")))))

(def ^:private reply
  "A whole talk reply, as the model sends it."
  "{\"move\": \"challenge\", \"text\": \"You \\\"hold\\\" it\\ncaf\\u00e9\", \"suggestion\": {\"section\": \"Assumptions\", \"text\": \"a } b\"}}")

(defn- upto
  "The reply cut after the first occurrence of `marker`."
  [marker]
  (let [i (.indexOf ^String reply ^String marker)]
    (subs reply 0 (+ i (count marker)))))

(deftest partial-reply
  (testing "nothing is known before the first value"
    (is (= {:complete {} :growing {} :started #{} :items {}}
           (json/partial-json "{\"mo"))))
  (testing "the move is complete once its string closes"
    (is (= {:move "challenge"} (:complete (json/partial-json (upto "challenge\""))))))
  (testing "the text grows up to its last complete character"
    (is (= {:text "You \"hold"} (:growing (json/partial-json (upto "hold")))))
    (is (= {:text "You \"hold"} (:growing (json/partial-json (upto "hold\\"))))))
  (testing "a started value is known before it is complete"
    (is (contains? (:started (json/partial-json (upto "\"suggestion\": {"))) :suggestion))
    (is (not (contains? (:complete (json/partial-json (upto "\"suggestion\": {"))) :suggestion))))
  (testing "the whole reply is complete, and a brace inside a string changes nothing"
    (is (= {:move "challenge"
            :text "You \"hold\" it\ncafé"
            :suggestion {:section "Assumptions" :text "a } b"}}
           (:complete (json/partial-json reply))))))

(def ^:private review
  "A whole review, as the model sends it."
  "{\"points\": [{\"why\": \"Decomplecting\", \"point\": \"x ]\"}, {\"why\": \"Trade-offs\", \"point\": \"y\"}], \"readiness\": null}")

(deftest partial-review
  (testing "points become items one by one, as each one closes"
    (are [cut n] (= n (count (get-in (json/partial-json (subs review 0 cut)) [:items :points])))
      20 0
      55 1
      100 2))
  (testing "the whole review is complete, null included"
    (let [{:keys [complete]} (json/partial-json review)]
      (is (= 2 (count (:points complete))))
      (is (contains? complete :readiness))
      (is (nil? (:readiness complete))))))

(deftest partial-scalars
  (testing "numbers, booleans and null at the top level and in arrays"
    (is (= {:a 1 :b [true 2] :c nil}
           (:complete (json/partial-json "{\"a\": 1, \"b\": [true, 2], \"c\": null}"))))
    (is (= [true] (get-in (json/partial-json "{\"b\": [true, 2") [:items :b])))))

(def ^:private edit-schema
  "A schema like the one for an edit, with an enum and a required key."
  {:type "object" :additionalProperties false :required ["op" "text"]
   :properties {:op {:type "string" :enum ["add" "delete"]} :text {:type "string"}}})

(deftest checking-against-a-schema
  (are [schema value ok] (= ok (json/valid? schema value))
    edit-schema {:op "add" :text "x"}            true
    edit-schema {:op "move" :text "x"}           false
    edit-schema {:op "add"}                      false
    edit-schema {:op "add" :text "x" :more 1}    false
    {:anyOf [edit-schema {:type "null"}]} nil    true
    {:anyOf [edit-schema {:type "null"}]} 3      false
    {:type "array" :items {:type "string"}} ["a" "b"] true
    {:type "array" :items {:type "string"}} ["a" 1]   false
    {:type "number"} 2.5                         true
    {:type "boolean"} "true"                     false))
