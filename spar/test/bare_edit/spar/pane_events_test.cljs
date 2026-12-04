(ns bare-edit.spar.pane-events-test
  "Tests of the pane's own events: its draft, its place and folds, and where it goes.
  Each drives BareSpar's step with plain values and no editor, see [[bare-edit.spar.drive]]."
  (:require [bare-edit.spar.drive :as d]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.talk :as talk]
            [clojure.test :refer [deftest is testing]]))

(defn- pane
  "The pane of BareSpar's value in the context `ctx`."
  [ctx]
  (get-in ctx [:spar :pane]))

(deftest the-draft
  (testing "it is the pane's, with no session open"
    (is (= "Hi" (:draft (pane (d/run s/nothing-open [:spar/draft "Hi"]))))))
  (testing "submitting empties it and handles its line"
    (let [c (d/run (s/started) [:spar/draft "read notes/idea.md"] [:spar/submit "read notes/idea.md"])]
      (is (= "" (:draft (pane c))))
      (is (= :reads (:kind (d/last-note c))))))
  (testing "a line sent from elsewhere leaves it alone"
    (is (= "half" (:draft (pane (d/run (s/started) [:spar/draft "half"] [:spar/send "pending"]))))))
  (testing "the up arrow in an empty box brings back the last message, and in a box with text does nothing"
    (let [c (d/talked (s/started) "Hi" {:text "Who?"})]
      (is (= "Hi" (:draft (pane (d/run c [:spar/recall])))))
      (is (= "half" (:draft (pane (d/run c [:spar/draft "half"] [:spar/recall]))))))))

(deftest a-control-does-what-its-word-does
  (is (= {:kind :pending :ids []} (d/last-note (d/run (s/started) [:spar/do {:control :pending}])))))

(deftest its-place-and-folds
  (testing "minimizing and restoring keep the height it was dragged to"
    (let [p (pane (d/run (s/started) [:spar/position 40] [:spar/minimize] [:spar/minimize]))]
      (is (= 40 (:position p)))
      (is (false? (:minimized? p)))))
  (testing "a fold opens and closes"
    (is (= #{3} (:unfolded (pane (d/run (s/started) [:spar/unfold 3])))))
    (is (= #{} (:unfolded (pane (d/run (s/started) [:spar/unfold 3] [:spar/unfold 3]))))))
  (testing "exit ends the pane with the session"
    (is (nil? (pane (d/run (s/started) (s/command :spar/exit-exploration {:exit :exploration})))))))

(deftest showing-the-document
  (testing "it opens the session's document"
    (is (= [[:open s/document-path nil]] (d/effects-of (d/run (s/started) [:spar/document]) :open))))
  (testing "in a coding session, the file of the current thread"
    (is (= [[:open s/settings-path nil]]
           (d/effects-of (d/run (d/talked (s/coding) "How?" {:text "Which keys?"}) [:spar/document]) :open))))
  (testing "with no session, nothing"
    (is (empty? (:fx (d/run s/nothing-open [:spar/document]))))))

(deftest going-to-a-suggestion
  (testing "it opens its file at its line"
    (is (= [[:open s/document-path 4]] (d/effects-of (d/run (s/suggested) [:spar/goto 1]) :open))))
  (testing "a stale one, at the line where its start is now"
    (let [c (-> (s/suggested)
                (d/edited s/document-path "# " (str (apply str (repeat 30 "\n")) "# "))
                (d/edited s/document-path "stated\n\n## The problem" "statedX## The problem"))]
      (is (= :stale (:status (talk/suggestion-status (d/session c) (first (:suggestions (d/session c)))))))
      (is (= [[:open s/document-path 33]] (d/effects-of (d/run c [:spar/goto 1]) :open)))))
  (testing "one in a closed file, at its line in the text its call saw"
    (is (= [[:open s/settings-path 5]]
           (d/effects-of (d/run (assoc-in (s/written) [:view :open] {}) [:spar/goto 1]) :open))))
  (testing "an unknown one, nowhere"
    (is (empty? (:fx (d/run (s/suggested) [:spar/goto 9]))))))
