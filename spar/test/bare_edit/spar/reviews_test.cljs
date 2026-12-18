(ns bare-edit.spar.reviews-test
  "Tests of reviews: of the document, of code, and of the changes since the last commit.
  It covers advice on a point, and the lenses and principles a review looks through."
  (:require [bare-edit.spar.drive :as d]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [clojure.test :refer [deftest is testing]]))

;; ── E. A review of the document ────────────────────────────────────────

(deftest a-review-of-the-whole-document
  (let [c (d/run (s/accepted) (s/command :spar/review-changes))
        req (d/request-of c :spar/call)]
    (testing "with no review yet, a review of the changes reviews the whole document"
      (is (= [:review "whole" nil] [(:recipe req) (get-in req [:parts :scope]) (get-in req [:parts :diff])])))
    (let [point {:why "Decomplecting" :point "Two goals in one."
                 :edit {:section "The idea as first stated" :op "replace" :find "Flashcards" :text "Cards"}}
          c2 (d/run c (d/event (:call req) :spar/point {:point point})
                    (d/ended req {:points [point] :checks [{:check "The problem is stable" :holds false}]}))
          a (d/session c2)
          sugg (last (:suggestions a))]
      (testing "each point is a suggestion of the review, and the review is a fact"
        (is (= [:review "Decomplecting" "Two goals in one."] ((juxt :suggestion/source :suggestion/why :suggestion/point) sugg)))
        (is (= {:review/call (:call req) :review/principles []
                :review/checks [{:check "The problem is stable" :holds false}]}
               (dissoc (talk/latest-review a) :t)))
        (is (= (talk/latest-review a) (talk/review-of a (:call req))))
        (is (= [(:suggestion/id sugg)] (talk/points-of a (:call req)))))
      (testing "yes all accepts the review's pending points"
        (is (= {:kind :accepted :ids [(:suggestion/id sugg)]} (d/last-note (d/run c2 [:spar/send "yes all"]))))))))

(deftest a-review-of-the-changes
  (let [c (d/run (s/accepted) (s/command :spar/review-document))
        c2 (d/run c (d/ended (d/request-of c :spar/call) {:points [] :checks []}))]
    (testing "with nothing changed since the last review, nothing is sent"
      (let [c3 (d/run c2 (s/command :spar/review-changes))]
        (is (nil? (d/request-of c3 :spar/call)))
        (is (= {:kind :no-changes} (d/last-note c3)))))
    (testing "after an edit, the diff since the last review is sent"
      (let [req (d/request-of (d/run (d/edited c2 s/document-path "## The problem" "More.\n\n## The problem") (s/command :spar/review-changes))
                              :spar/call)]
        (is (= "changes" (get-in req [:parts :scope])))
        (is (re-find #"\+ More\." (get-in req [:parts :diff])))))))

;; ── E. A review of code ────────────────────────────────────────────────

(deftest reviewing-the-form-at-the-cursor
  (let [c (d/run (s/coding) [:spar/send "review"])
        req (d/request-of c :spar/call)
        points (:suggestions (d/session (s/reviewed)))]
    (testing "the review is of the form at the cursor, through the default lens"
      (is (= [:coding :review "principles"] [(:assistant req) (:recipe req) (get-in req [:parts :lens])]))
      (is (= "merge-settings" (get-in req [:parts :focus :name])))
      (is (= {:kind :reviewing :lens :principles :name "merge-settings" :path s/settings-path} (d/last-note c))))
    (testing "its points are places in the code, with no edit"
      (is (= [:point :point] (map :suggestion/op points)))
      (is (= "(merge defaults user)" (apply subs s/code (:suggestion/at (first points))))))))

(deftest lenses-and-scopes
  (let [review (fn [typed] (d/request-of (d/run (s/coding) [:spar/send typed]) :spar/call))]
    (testing "a word chooses another lens"
      (is (= "bugs" (get-in (review "review bugs") [:parts :lens]))))
    (testing "a word that names no lens gets a note that lists them"
      (is (= {:kind :unknown-lens :word "bugz" :words ["principles" "bugs"]}
             (d/last-note (d/run (s/coding) [:spar/send "review bugz"])))))
    (testing "review file reviews the whole file"
      (is (= {:path s/settings-path :lines [1 10] :name ""}
             (select-keys (get-in (review "review file") [:parts :focus]) [:path :lines :name]))))
    (testing "the palette's Review this does the same as review"
      (is (= :review (:recipe (d/request-of (d/run (s/coding) (s/command :spar/review-this {:label "Review this"})) :spar/call)))))))

(deftest advice-on-a-point
  (let [c (d/run (s/reviewed) [:spar/send "advice 1"])
        a (d/session c)
        req (d/request-of c :spar/call)]
    (testing "a thread starts on the point, at Direction, and asks the model for help with it"
      (is (= 1 (:thread/point (threads/current a))))
      (is (= "Direction" (get-in req [:parts :level])))
      (is (= "merge-settings" (get-in req [:parts :focus :name])))
      (is (= "Help me with point 1: Two things in one." (get-in req [:parts :text]))))
    (testing "the review's call keeps where it looked, as values"
      (is (= {:name "merge-settings" :path s/settings-path} (:call/scope-of (first (:calls a)))))))
  (testing "with the cursor in another function, the thread is still about the point's code"
    (let [c (d/run (d/at (s/reviewed) "(slurp path)") [:spar/send "advice 1"])]
      (is (= "merge-settings" (:name (:thread/scope (threads/current (d/session c))))))
      (is (= "(merge defaults user)" (get-in (d/request-of c :spar/call) [:parts :focus :text])))))
  (testing "a suggestion that is not a point has no advice"
    (let [c (d/run (s/written) [:spar/send "advice 1"])]
      (is (= {:kind :not-answered :id 1 :reason :not-point} (d/last-note c)))
      (is (nil? (d/request-of c :spar/call)))))
  (testing "an unknown point, or one whose file is closed, is a note"
    (is (= {:kind :not-answered :id 9 :reason :unknown} (d/last-note (d/run (s/reviewed) [:spar/send "advice 9"]))))
    (is (= {:kind :closed :path s/settings-path :for :advice}
           (d/last-note (d/run (assoc-in (s/reviewed) [:view :open] {}) [:spar/send "advice 1"]))))))

(deftest what-a-review-looks-through
  (testing "lenses names the default lens, and lenses with a word that one"
    (is (= {:kind :lenses :lens :principles} (d/last-note (d/run (s/coding) [:spar/send "lenses"]))))
    (is (= {:kind :lenses :lens :bugs} (d/last-note (d/run (s/coding) [:spar/send "lenses bugs"])))))
  (testing "principles notes the principles of the session's stage, and asks nothing of the model"
    (let [c (d/run (s/coding) [:spar/send "principles"])]
      (is (= {:kind :principles :stage :coding} (d/last-note c)))
      (is (nil? (d/request-of c :spar/call)))))
  (testing "the palette command gives the same note"
    (is (= {:kind :principles :stage :coding} (d/last-note (d/run (s/coding) (s/command :spar/show-principles))))))
  (testing "without a session, it is a toast"
    (let [c (d/run s/nothing-open (s/command :spar/show-principles))]
      (is (nil? (d/session c)))
      (is (seq (d/effects-of c :toast))))))

;; ── E. A review of the changes since the last commit ───────────────────

(def ^:private other-path
  "A second Clojure file, which no tab holds."
  "src/app/other.clj")

(def ^:private other
  "The text of [[other-path]]."
  "(ns app.other)\n\n(defn g [x]\n  (inc x))\n")

(def ^:private commit-diff
  "The diff of the changes since the last commit, as the server gives it."
  "+  (merge defaults user))")

(defn- changes-asked
  "The context after `typed` from `ctx` asked for the changes, and the server answered.
  `texts` is `{path text}` of the changed files, as on disk."
  [ctx typed texts]
  (let [c (d/run ctx [:spar/send typed])]
    (d/run c (d/reply-to (d/request-of c :git/changes) :ok {:paths (vec (keys texts)) :diff commit-diff :texts texts}))))

(defn- changes-reviewed
  "The context after a review of the changes `texts` from `ctx` found `points`."
  ([texts points] (changes-reviewed (s/coding) texts points))
  ([ctx texts points]
   (let [c (changes-asked ctx "review changes" texts)]
     (d/run c (d/ended (d/request-of c :spar/call) {:points points :text "."})))))

(deftest reviewing-the-changes-since-the-last-commit
  (let [c (changes-asked (s/coding) "review changes bugs" {s/settings-path "stale disk text" other-path other})
        req (d/request-of c :spar/call)]
    (testing "the changes are asked for first, then reviewed through the lens"
      (is (= [:review-changes "bugs" commit-diff]
             [(:recipe req) (get-in req [:parts :lens]) (get-in req [:parts :commit-diff])])))
    (testing "an open file goes as the view holds it, a closed one as on disk"
      (is (= {s/settings-path s/code other-path other} (select-keys (get-in req [:parts :buffers]) [s/settings-path other-path]))))
    (let [c2 (d/run c (d/ended req {:points [{:why "Off by one" :point "One more?" :path s/settings-path :find "(merge defaults user)"}
                                             {:why "Inputs not handled" :point "nil x?" :path other-path :find "(inc x)"}]
                                    :text "Two."}))
          [p1 p2] (:suggestions (d/session c2))]
      (testing "each point is placed in the file it names, open or not"
        (is (= [s/settings-path other-path] [(:suggestion/path p1) (:suggestion/path p2)]))
        (is (= "(inc x)" (apply subs other (:suggestion/at p2)))))
      (testing "a file that opens later is followed from what the review saw"
        (let [text (str ";; new\n" other)
              [m] (session/marks (d/session (d/opened c2 other-path text)) other-path)]
          (is (= "(inc x)" (subs text (:from m) (:to m))))))))
  (testing "with nothing changed since the last commit, a note says so"
    (is (= {:kind :no-code-changes} (d/last-note (changes-asked (s/coding) "review changes" {}))))))

(deftest points-of-changes-that-cannot-be-placed-or-followed
  (testing "a point naming a file the review did not see is a note"
    (is (= {:kind :unplaced :path "src/app/nowhere.clj" :find "(inc x)" :reason :no-file :count 0}
           (d/last-note (changes-reviewed {other-path other} [{:why "Off by one" :point "?" :path "src/app/nowhere.clj" :find "(inc x)"}])))))
  (testing "of two reviews that saw different texts of a closed file, only the newer one's points are followed"
    (let [newer (str ";; edited on disk\n" other)
          c (as-> (changes-reviewed {other-path other} [{:why "Off by one" :point "old" :path other-path :find "(inc x)"}]) c
              (changes-reviewed c {other-path newer} [{:why "Off by one" :point "new" :path other-path :find "(inc x)"}])
              (d/opened c other-path newer))
          a (d/session c)
          [old new] (:suggestions a)
          marks (session/marks a other-path)]
      (is (= [:stale :pending] (map #(:status (talk/suggestion-status a %)) [old new])))
      (is (= {:by :disk} (talk/why-not-pending (talk/suggestion-status a old))))
      (is (= 1 (count marks)))
      (is (= "(inc x)" (subs newer (:from (first marks)) (:to (first marks))))))))
