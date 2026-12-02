(ns bare-edit.assistant.principles-test
  "Tests the design principles as data, and the opening of the prompts made from them."
  (:require [bare-edit.assistant.lenses :as lenses]
            [bare-edit.assistants :as assistants]
            [bare-edit.assistant.principles :as principles]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest the-seven-principles
  (is (= ["Simplicity" "Decomplecting" "Values not places" "Composition over inheritance"
          "Transparency" "Epochal time" "Data over functions over macros"]
         (principles/names)))
  (testing "each means one thing, and has a sign in an exploration, a spec and code"
    (doseq [{:keys [name means signs]} principles/principles]
      (is (not (str/ends-with? means ".")) name)
      (is (every? signs [:exploration :spec :coding]) name)
      (is (every? #(not (str/ends-with? % ".")) (vals signs)) name))))

(deftest the-opening-of-a-prompt
  (is (= (set principles/stages) (set (map assistants/stage (keys assistants/assistants)))))
  (doseq [stage principles/stages]
    (let [text (principles/block stage)]
      (testing (str stage ": the seven, in order, each once")
        (is (= (principles/names)
               (map second (re-seq #"(?m)^- ([^:]+):" text)))))
      (testing (str stage ": only the signs of its own stage")
        (doseq [p principles/principles
                [other sign] (:signs p)]
          (is (= (= other stage) (str/includes? text (str "watch for " sign "."))) (str stage " " (:name p) " " other)))))))

(deftest the-labels-of-a-review
  (is (= (into (principles/names) ["Risk first" "Walking skeleton" "Size" "Coverage" "Checks" "Unknowns" "Order"])
         (principles/labels :plan)))
  (testing "no practice has the name of a principle"
    (doseq [[stage ps] principles/practices]
      (is (empty? (filter (set (principles/names)) (map :name ps))) stage))))

(deftest the-lens-of-the-principles
  (is (= (into (principles/names) ["Idioms" "Names"]) (lenses/names (lenses/lens :principles))))
  (testing "its prompt lists only the practices, since every prompt opens with the principles"
    (is (= "- Idioms" (first (str/split (lenses/asks-text (lenses/lens :principles)) #":"))))
    (is (not-any? #(str/includes? (lenses/asks-text (lenses/lens :principles)) (str "- " % ":")) (principles/names)))))

(deftest the-scorecard-of-a-review
  (let [card (principles/scorecard [{:principle "Simplicity" :state "holds" :note ""}
                                    {:principle "Epochal time" :state "bent" :note "One reader."}])]
    (testing "every principle, in order, with its state as a keyword"
      (is (= (principles/names) (map :principle card)))
      (is (= {:principle "Epochal time" :state :bent :note "One reader."} (nth card 5))))
    (testing "a principle the model left out is a concern, so the verdict cannot skip it"
      (is (= :concern (:state (second card))))
      (is (= 5 (count (filter principles/open? card)))))))

(deftest the-practices-of-each-stage
  (is (= ["Idioms" "Names"] (lenses/practices :coding)))
  (is (= ["Risk first" "Walking skeleton" "Size" "Coverage" "Checks" "Unknowns" "Order"] (lenses/practices :plan)))
  (testing "with the principles, they are every label a review of a document may give"
    (doseq [stage [:exploration :spec :plan]]
      (is (= (principles/labels stage) (into (principles/names) (lenses/practices stage))) stage))))

