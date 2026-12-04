(ns bare-edit.spar.changes-test
  "Tests of the changes in the files a session watches, by the developer or the disk.
  It covers renames too. Each drives BareSpar's step with plain values and no editor, see [[bare-edit.spar.drive]].
  An edit is a new text in the view, which BareSpar observes, as it does after each event
  in BareEdit. The answers that only a change or a review makes possible are here too."
  (:require [bare-edit.spar.drive :as d]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.talk :as talk]
            [clojure.test :refer [deftest is testing]]))

(def ^:private shorter
  "A reply that suggests a shorter first word for the idea."
  {:move "ask" :text "Shorter?" :suggestion {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}})

(defn- two-suggestions
  "An exploration whose idea is accepted, and whose next reply suggests [[shorter]], as 2."
  []
  (d/talked (s/accepted) "Shorter?" shorter))

(defn- status
  "The status of the suggestion `id` of the session in `ctx`."
  [ctx id]
  (let [a (d/session ctx)]
    (:status (talk/suggestion-status a (talk/suggestion a id)))))

;; ── D. Changes in files ────────────────────────────────────────────────

(deftest an-edit-is-a-change
  (let [c (two-suggestions)
        v (talk/version (d/session c))]
    (testing "an edit by the developer is a change of the document made by them, and a new version"
      (let [a (d/session (d/edited c s/document-path "Flashcards" "Flashcardz"))]
        (is (= {:file :document :by :developer} (select-keys (last (:changes a)) [:file :by])))
        (is (= (inc v) (talk/version a)))))
    (testing "an edit on disk is a change made by the disk"
      (is (= :disk (:by (last (:changes (d/session (d/edited c s/document-path "Flashcards" "Flashcardz" :disk))))))))
    (testing "the same text again is no change"
      (is (= v (talk/version (d/session (d/run c [:spar/observe :developer]))))))))

(deftest suggestions-follow-an-edit-or-go-stale
  (testing "an edit elsewhere moves a suggestion with its text, and yes still places it"
    (let [c (d/edited (s/suggested) s/document-path "# " "# My ")]
      (is (= :pending (status c 1)))
      (is (d/includes? (d/run c [:spar/send "yes"]) s/document-path "## The idea as first stated\n\n\"Flashcards from my notes.\"\n"))))
  (let [c (d/edited (two-suggestions) s/document-path "Flashcards" "Flashcardz")]
    (testing "an edit that touches one makes it stale: yes cannot accept it, and no rejects it"
      (is (= :stale (status c 2)))
      (is (= {:kind :not-answered :id 2 :reason :stale :by :developer} (d/last-note (d/run c [:spar/send "yes 2"]))))
      (is (= {:kind :rejected :ids [2]} (d/last-note (d/run c [:spar/send "no stale"]))))))
  (testing "in code, an edit to the code of a suggestion or of a point makes it stale"
    (is (= :stale (status (d/edited (s/written) s/settings-path "(merge defaults user)" "(into defaults user)") 1)))
    (is (= :stale (status (d/edited (s/reviewed) s/settings-path "(merge defaults user)" "(into defaults user)") 1)))))

(deftest renaming-the-document
  (let [c (d/renamed (s/suggested) s/document-path "docs/idea-talk.md")]
    (testing "the session follows its document to the new path"
      (is (= "docs/idea-talk.md" (:path (d/session c)))))
    (testing "a suggestion is still accepted into it"
      (is (d/includes? (d/run c [:spar/send "yes"]) "docs/idea-talk.md" "Flashcards from my notes.")))))

(deftest renaming-a-file-with-open-suggestions
  (let [c (d/renamed (s/written) s/settings-path "src/app/config.clj")]
    (testing "a note says the open suggestions stay with the old name"
      (is (= {:kind :renamed-away :from s/settings-path :to "src/app/config.clj"} (d/last-note c))))
    (testing "they can still be rejected"
      (is (= :rejected (:decision (talk/decision-of (d/session (d/run c [:spar/send "no 1"])) 1)))))))

;; ── Answers that need a review ─────────────────────────────────────────

(deftest answers-to-points
  (let [c (s/reviewed)]
    (testing "yes cannot accept a point, which has no edit"
      (is (= {:kind :not-answered :id 1 :reason :point} (d/last-note (d/run c [:spar/send "yes 1"])))))
    (testing "no all dismisses the points"
      (let [c2 (d/run c [:spar/send "no all"])]
        (is (= {:kind :dismissed :ids [1 2]} (d/last-note c2)))
        (is (= [:rejected :rejected] (map #(:decision (talk/decision-of (d/session c2) %)) [1 2])))))))

(deftest a-point-that-overlaps-another
  (let [c (d/run (d/talked (s/suggested) "yes" {:move "ask" :text "Who?"}) (s/command :spar/review-document))
        a {:why "Decomplecting" :point "Two goals in one."
           :edit {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}}
        b {:why "Simplicity" :point "Shorter."
           :edit {:section "The idea as first stated" :op "replace" :find "Flashcards from" :text "From"}}
        c2 (s/with-points c (d/request-of c :spar/call) [a b])
        [pa pb] (take-last 2 (:suggestions (d/session c2)))]
    (testing "it conflicts with the earlier point of its review"
      (is (= {:status :conflicting :with (:id pa)} (talk/suggestion-status (d/session c2) pb))))
    (testing "and yes cannot accept it"
      (is (= {:kind :not-answered :id (:id pb) :reason :conflicting :with (:id pa)}
             (d/last-note (d/run c2 [:spar/send (str "yes " (:id pb))])))))))
