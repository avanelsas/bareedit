(ns bare-edit.spar.coding-test
  "Tests the coding assistant's session as values in and values out.
  It covers its start and exit, what a question is about, its threads and levels, and what
  a call sends."
  (:require [bare-edit.editor :as editor]
            [bare-edit.page :as page]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- session-of
  "BareSpar's session in the page state `s`, or `nil` when none is open."
  [s]
  (get-in s [:spar :session]))

(defn- run
  "The result of running `events` in order, starting from the state `s`."
  [s & events]
  (reduce (fn [r e] (steps/advance (assoc r :fx []) e)) (steps/result s) events))

(defn- request-of
  "The latest request for the operation `op` that the result `r` sends, or `nil`."
  [r op]
  (last (filter #(= op (:op %)) (keep #(when (= :send (first %)) (second %)) (:fx r)))))

(defn- reply-to
  "The `:message` event that answers the request `req` with `status` and `extra`."
  [req status extra]
  [:message (p/encode (p/reply (:id req) status extra))])

(defn- last-note
  "The latest note of the session in the state `s`, without its `:t`."
  [s]
  (dissoc (last (get-in s [:spar :session :notes])) :t))

(def ^:private code
  "A Clojure file with two functions."
  "(ns app.settings)\n\n(defn merge-settings\n  [defaults user]\n  (merge defaults user))\n\n(defn load-settings\n  [path]\n  (slurp path))\n")

(def ^:private connected
  "A connected state whose project holds `src/app/settings.clj`, `src/app/other.clj` and a `.env`."
  (:state (run (assoc steps/initial-state :spar {:settings fixtures/settings} :paths ["src/app/settings.clj" "src/app/other.clj" ".env"]) [:connected])))

(defn- with-file
  "The state `s` with `src/app/settings.clj` open, holding [[code]]."
  [s]
  (let [r (run s [:open-file "src/app/settings.clj"])]
    (:state (run (:state r) (reply-to (request-of r :read) :ok {:files {"src/app/settings.clj" {:text code :version "v1"}}})))))

(defn- at
  "The state `s` with the cursor of the open tab at the start of the text `marker`."
  [s marker]
  (let [id (:active s)
        st (get-in s [:buffers id :state])
        pos (str/index-of (editor/text st) marker)
        moved (.-state (.update st #js {:selection #js {:anchor pos}}))]
    (:state (run s [:editor-state st moved]))))

(defn- edited
  "The state `s` with `old` replaced by `new` in the text of the open tab.
  It is a change in the editor, as the developer would type it."
  [s old new]
  (let [st (get-in s [:buffers (:active s) :state])
        from (str/index-of (editor/text st) old)
        changed (.-state (.update st #js {:changes #js {:from from :to (+ from (count old)) :insert new}}))]
    (:state (run s [:editor-state st changed]))))

(defn- coding
  "The state of a coding session started on the open file, with the cursor in merge-settings."
  []
  (-> connected with-file (at "(merge defaults") (run [:command {:id :spar/start-coding}]) :state))

(deftest starting-and-ending
  (let [s (coding)]
    (testing "the bar names the assistant and the level"
      (is (str/includes? (pr-str (page/page s (fn [_]))) "Coding assistant · Direction")))
    (testing "the document's commands are refused, saying where they work"
      (is (= [:toast :info "Suggest next step works in the exploration assistant, the spec assistant and the plan assistant."]
             (last (:fx (run s [:command {:id :spar/suggest-next-step :label "Suggest next step"}]))))))
))

(deftest a-secret-is-never-read
  (let [s (:state (run (coding) [:spar/send "read .env"]))]
    (is (= {:kind :never-send :path ".env" :pattern ".env"} (last-note s)))
    (is (empty? (get-in s [:spar :session :reads])))))

(defn- answered-with
  "The state after the reply `text` with the edit `edit` to the call of the result `r`."
  [r text edit]
  (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                    {:value {:text text :suggestion edit} :asked {:role :user :texts []}
                                     :answered {:role :assistant :text ""} :usage {} :stop-reason :end :sent {}}))))

(deftest an-answer-at-code-is-a-suggestion-in-the-file
  (let [s (:state (run (coding) [:spar/send "more"] [:spar/send "more"] [:spar/send "more"]))
        edit {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"}
        s2 (answered-with (run s [:spar/send "Write it."]) "Merge one level down." edit)]
    (testing "the line above the input names the file"
      (is (= "#1 Replace in src/app/settings.clj: type yes or no" (pane/awaiting-text (pane/awaiting (session-of s2))))))
    (testing "the file shows it"
      (is (= :pending (:status (first (session/marks (session-of s2) "src/app/settings.clj"))))))))

(defn- reviewed
  "The state after a review asked for with `typed`, from the state `s`, and its reply's `points`."
  [s typed points]
  (let [r (run s [:spar/send typed])
        req (request-of r :spar/call)]
    [req (:state (run (:state r) (reply-to req :ok {:value {:points points :text "Points."}
                                                    :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                                    :usage {} :stop-reason :end :sent {}})))]))

(def ^:private two-points
  "Two points about merge-settings, as a review of code returns them."
  [{:why "Decomplecting" :point "Two things in one." :find "(merge defaults user)"}
   {:why "Names" :point "Says little." :find "[defaults user]"}])

(deftest reviewing-the-form-at-the-cursor
  (let [[req s] (reviewed (coding) "review" two-points)
        points (get-in s [:spar :session :suggestions])]
    (testing "the review is of the form at the cursor, through the default lens"
      (is (= [:coding :review "principles"] [(:assistant req) (:recipe req) (get-in req [:parts :lens])]))
      (is (= "merge-settings" (get-in req [:parts :focus :name]))))
    (testing "its points are places in the code, with no edit"
      (is (= [:point :point] (map :op points)))
      (is (= "(merge defaults user)" (subs code (first (:at (first points))) (second (:at (first points)))))))
    (testing "they show in the code, and the pane says how to answer them"
      (is (= [:pending :pending] (map :status (session/marks (session-of s) "src/app/settings.clj"))))
      (is (= "2 points are open: type advice and a number for help, such as advice 1, or no all to dismiss them"
             (pane/awaiting-text (pane/awaiting (session-of s))))))
    (testing "the footer under the points names their answers"
      (is (str/includes? (pr-str (page/page s (fn [_]))) "advice and a number, such as advice 1 · no all · or no and numbers")))
    (testing "no all takes them out of the code"
      (is (empty? (session/marks (session-of (:state (run s [:spar/send "no all"]))) "src/app/settings.clj"))))
    (testing "a point whose code is edited is changed"
      (let [s2 (edited s "(merge defaults user)" "(into defaults user)")]
        (is (= :stale (:status (first (session/marks (session-of s2) "src/app/settings.clj")))))))))

(deftest lenses-and-scopes
  (testing "a word chooses another lens"
    (is (= "bugs" (get-in (first (reviewed (coding) "review bugs" [])) [:parts :lens]))))
  (testing "a word that names no lens gets a note that lists them"
    (is (= {:kind :unknown-lens :word "bugz" :words ["principles" "bugs"]} (last-note (:state (run (coding) [:spar/send "review bugz"]))))))
  (testing "review file reviews the whole file"
    (is (= {:path "src/app/settings.clj" :lines [1 10] :name ""}
           (select-keys (get-in (first (reviewed (coding) "review file" [])) [:parts :focus]) [:path :lines :name]))))
  (testing "the palette's Review this does the same as review"
    (is (= :review (:recipe (request-of (run (coding) [:command {:id :spar/review-this :label "Review this"}]) :spar/call))))))

(deftest advice-on-a-point
  (let [[_ s] (reviewed (coding) "review" two-points)
        r (run s [:spar/send "advice 1"])
        a (get-in r [:state :spar :session])
        req (request-of r :spar/call)]
    (testing "a thread starts on the point, at Direction"
      (is (= 1 (:point (threads/current a))))
      (is (= "Direction" (get-in req [:parts :level]))))
    (testing "the point's code is selected, and the request for help goes to the model"
      (is (= "merge-settings" (get-in req [:parts :focus :name])))
      (is (= "Help me with point 1: Two things in one." (get-in req [:parts :text]))))))

(deftest advice-comes-from-the-point-not-the-cursor
  (let [[_ s] (reviewed (coding) "review" two-points)
        r (run (at s "(slurp path)") [:spar/send "advice 1"])
        a (get-in r [:state :spar :session])
        req (request-of r :spar/call)]
    (testing "with the cursor in another function, the thread is still about the point's code"
      (is (= {:point 1 :name "merge-settings"} {:point (:point (threads/current a)) :name (:name (:scope (threads/current a)))}))
      (is (= "(merge defaults user)" (get-in req [:parts :focus :text]))))
    (testing "the review call keeps values, and the pane makes the words"
      (is (= {:name "merge-settings" :path "src/app/settings.clj"} (:scope-of (first (:calls a)))))
      (is (str/includes? (pr-str (page/page (:state r) (fn [_]))) "REVIEW · Clojure principles · merge-settings in src/app/settings.clj")))))

(deftest what-a-review-looks-for-is-shown
  (let [r (run (coding) [:spar/send "review"])
        s (:state r)
        page #(pr-str (page/page % (fn [_])))
        note (first (filter #(= :reviewing (:kind %)) (get-in s [:spar :session :notes])))]
    (testing "the review says what it reviews against, by name"
      (is (= (str "Reviewing merge-settings in src/app/settings.clj against the Clojure principles: "
                  "simplicity, decomplecting, values not places, composition over inheritance, transparency, "
                  "epochal time, data over functions over macros, idioms and names.")
             (notes/text note))))
    (testing "a fold under it shows what each asks, from the lens's data"
      (is (str/includes? (page s) "Show what each asks"))
      (let [open (:state (run s [:spar/unfold [:asks (:t note)]]))]
        (is (str/includes? (page open) "Information is an immutable value, not a location that is updated"))
        (is (str/includes? (page open) "Show less")))))
  (testing "lenses lists the lenses, and what the default one asks"
    (let [s (:state (run (coding) [:spar/send "lenses"]))]
      (is (= {:kind :lenses :lens :principles} (last-note s)))
      (is (str/includes? (pr-str (page/page s (fn [_]))) "review bugs · bugs"))))
  (testing "lenses and a word shows what that lens asks"
    (let [s (:state (run (coding) [:spar/send "lenses bugs"]))]
      (is (str/includes? (pr-str (page/page s (fn [_]))) "an effect inside swap!, which may run it more than once")))))

(deftest the-design-principles-in-the-pane
  (testing "principles lists the seven, as they read in code, with the practices of code"
    (let [r (run (coding) [:spar/send "principles"])
          shown (pr-str (page/page (:state r) (fn [_])))]
      (is (= {:kind :principles :stage :coding} (last-note (:state r))))
      (is (str/includes? shown "and what to watch for in code:"))
      (is (str/includes? shown "Watch for an atom, mutation or state in a closure, where a value passed along would do."))
      (is (str/includes? shown "Practices: Idioms, Names."))
      (testing "and asks nothing of the model"
        (is (not-any? #(= :spar/call (:op (second %))) (:fx r))))))
  (testing "the palette command gives the same note"
    (is (= {:kind :principles :stage :coding}
           (last-note (:state (run (coding) [:command {:id :spar/show-principles}]))))))
  (testing "without a session, it says to start one"
    (let [r (run connected [:command {:id :spar/show-principles}])]
      (is (nil? (get-in r [:state :spar :session])))
      (is (some #(= :toast (first %)) (:fx r))))))

(deftest reviewing-the-changes-since-the-last-commit
  (let [other "(ns app.other)\n\n(defn g [x]\n  (inc x))\n"
        r (run (coding) [:spar/send "review changes bugs"])
        changes-req (request-of r :git/changes)
        r2 (run (:state r) (reply-to changes-req :ok {:paths ["src/app/settings.clj" "src/app/other.clj"]
                                                      :diff "+  (merge defaults user))"
                                                      :texts {"src/app/settings.clj" "stale disk text"
                                                              "src/app/other.clj" other}}))
        req (request-of r2 :spar/call)]
    (testing "the changes are asked for first, then reviewed through the lens"
      (is (some? changes-req))
      (is (= [:review-changes "bugs"] [(:recipe req) (get-in req [:parts :lens])]))
      (is (= "+  (merge defaults user))" (get-in req [:parts :commit-diff]))))
    (testing "an open file goes as its buffer, a closed one as on disk"
      (is (= code (get-in req [:parts :buffers "src/app/settings.clj"])))
      (is (= other (get-in req [:parts :buffers "src/app/other.clj"]))))
    (let [s (:state (run (:state r2) (reply-to req :ok {:value {:points [{:why "Off by one" :point "One more?" :path "src/app/settings.clj" :find "(merge defaults user)"}
                                                                          {:why "Inputs not handled" :point "nil x?" :path "src/app/other.clj" :find "(inc x)"}]
                                                                 :text "Two."}
                                                         :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                                         :usage {} :stop-reason :end :sent {}})))
          [p1 p2] (get-in s [:spar :session :suggestions])]
      (testing "each point is placed in the file it names, open or not"
        (is (= ["src/app/settings.clj" "src/app/other.clj"] [(:file p1) (:file p2)]))
        (is (= "(inc x)" (subs other (first (:at p2)) (second (:at p2))))))
      (testing "the review says what it reviewed"
        (is (str/includes? (pr-str (page/page s (fn [_]))) "REVIEW · bugs · changes since the last commit")))
      (testing "a file that opens later is followed from what the review saw"
        (let [opened (let [r (run s [:open-file "src/app/other.clj"])]
                       (:state (run (:state r) (reply-to (request-of r :read) :ok
                                                         {:files {"src/app/other.clj" {:text (str ";; new\n" other) :version "v2"}}}))))
              [m] (session/marks (session-of opened) "src/app/other.clj")
              text (str ";; new\n" other)]
          (is (= "(inc x)" (subs text (:from m) (:to m))))))))
  (testing "nothing changed since the last commit"
    (let [r (run (coding) [:spar/send "review changes"])
          s (:state (run (:state r) (reply-to (request-of r :git/changes) :ok {:paths [] :diff "" :texts {}})))]
      (is (= {:kind :no-code-changes} (last-note s))))))

(defn- changes-reviewed
  "The state after a review of changes from the state `s`, with its reply's `points`.
  The changed files are `texts`, `{path text}`."
  [s texts points]
  (let [r (run s [:spar/send "review changes"])
        r2 (run (:state r) (reply-to (request-of r :git/changes) :ok {:paths (vec (keys texts)) :diff "+x" :texts texts}))
        req (request-of r2 :spar/call)]
    (:state (run (:state r2) (reply-to req :ok {:value {:points points :text "."}
                                                :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                                :usage {} :stop-reason :end :sent {}})))))

(def ^:private other
  "A second Clojure file, which no tab holds."
  "(ns app.other)\n\n(defn g [x]\n  (inc x))\n")

(deftest points-of-changes-that-cannot-be-placed-or-followed
  (testing "a point naming a file the review did not see says so"
    (let [s (changes-reviewed (coding) {"src/app/other.clj" other}
                              [{:why "Off by one" :point "?" :path "src/app/nowhere.clj" :find "(inc x)"}])]
      (is (= {:kind :unplaced :path "src/app/nowhere.clj" :find "(inc x)" :reason :no-file :count 0} (last-note s)))
      (is (= "Could not place a point: src/app/nowhere.clj is not one of the files the review saw."
             (notes/text (last-note s))))))
  (testing "two reviews that saw different texts of a closed file: the older one's points are lost"
    (let [s1 (changes-reviewed (coding) {"src/app/other.clj" other}
                               [{:why "Off by one" :point "old" :path "src/app/other.clj" :find "(inc x)"}])
          newer (str ";; edited on disk\n" other)
          s2 (changes-reviewed s1 {"src/app/other.clj" newer}
                               [{:why "Off by one" :point "new" :path "src/app/other.clj" :find "(inc x)"}])
          opened (let [r (run s2 [:open-file "src/app/other.clj"])]
                   (:state (run (:state r) (reply-to (request-of r :read) :ok {:files {"src/app/other.clj" {:text newer :version "v3"}}}))))
          a (session-of opened)
          [old new] (:suggestions a)]
      (is (= :stale (:status (talk/suggestion-status a old))))
      (is (= :pending (:status (talk/suggestion-status a new))))
      (testing "and only the followed one shows in the file, where it is"
        (let [[m] (session/marks a "src/app/other.clj")]
          (is (= 1 (count (session/marks a "src/app/other.clj"))))
          (is (= "(inc x)" (subs newer (:from m) (:to m)))))))))

(deftest going-to-a-point-in-a-closed-file
  (let [s (changes-reviewed (coding) {"src/app/other.clj" other}
                            [{:why "Off by one" :point "?" :path "src/app/other.clj" :find "(inc x)"}])
        id (:id (last (get-in s [:spar :session :suggestions])))
        r (run s [:spar/goto id])
        loaded (run (:state r) (reply-to (request-of r :read) :ok {:files {"src/app/other.clj" {:text other :version "v1"}}}))]
    (testing "the file opens, and the cursor goes to the point's line once it has loaded"
      (is (= [:goto 4] (last (filter #(= :goto (first %)) (:fx loaded))))))))

(defn- talked
  "The state after a coding question from the state `s`, and a reply with `value`."
  [s value]
  (let [r (run s [:spar/send "Show me."])]
    (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                      {:value value :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                       :usage {} :stop-reason :end :sent {}})))))

(deftest an-experiment
  (let [s (talked (coding) {:text "Try it." :experiment {:code "(merge-settings {:ruler 100} {})" :why "Shows it."}})
        sugg (last (get-in s [:spar :session :suggestions]))]
    (testing "one that asks a question has no mark in its file, and the pane asks to see it"
      (is (empty? (session/marks (session-of s) "src/app/settings.clj")))
      (is (str/includes? (pr-str (page/page s (fn [_]))) "(see it? yes / skip? no)"))
      (is (= "#1 Experiment on src/app/settings.clj: yes to see it, no to skip it"
             (pane/awaiting-text (pane/awaiting (session-of s)))))
      (testing "the pane shows what it finds out, not its code"
        (let [pane (pr-str (page/page s (fn [_])))]
          (is (str/includes? pane "Shows it."))
          (is (not (str/includes? pane "(merge-settings {:ruler 100} {})"))))))
    (testing "no skips it"
      (is (str/includes? (pr-str (page/page (:state (run s [:spar/send (str "no " (:id sugg))])) (fn [_])))
                         "skipped")))
    (testing "the dialog shows the whole code, the file, the warnings and the rights it runs with"
      (let [s2 (:state (run s [:spar/send (str "yes " (:id sugg))]))
            warned (update-in s2 [:spar :session :suggestions] (fn [ss] (mapv #(assoc % :warnings [:delete]) ss)))
            dialog (page/question-view warned (fn [_]))
            text (pr-str dialog)]
        (is (str/includes? text "(merge-settings {:ruler 100} {})"))
        (is (str/includes? text "src/app/settings.clj"))
        (is (str/includes? text "Shows it."))
        (is (str/includes? text "It may delete something."))
        (is (str/includes? text "It runs with your rights on this machine."))
        (testing "and its buttons answer the question, Run with :run and Cancel with :cancel"
          (is (= #{[:answer :run] [:answer :cancel]}
                 (set (keep #(when (and (vector? %) (= :x-button (first %))) (:on-click (second %)))
                            (tree-seq coll? seq dialog))))))))))

(def ^:private a-plan
  "A plan whose first step is being worked on."
  "# Plan\n\n## Goal\n\n## Steps\n\n- **1. Merge settings** (doing)\n  Covers: Acceptance 1.\n\n- **2. Load settings** (open)\n\n## Risks\n")

(defn- asked-what-next
  "The result of What next from the state `s`, after the server read `files`, `{path text}`.
  A path missing from `files` is absent on disk."
  [s files]
  (let [r (run s [:command {:id :spar/what-next :label "What next"}])]
    (run (:state r) (reply-to (request-of r :read) :ok
                              {:files (into {} (for [path ["docs/plan.md" "docs/spec.md"]]
                                                 [path (if-let [t (get files path)]
                                                         {:text t :version "v1"}
                                                         {:text "" :version :absent})]))}))))

(defn- answered-what-next
  "The state after What next from the state `s`, with the plan `plan-text`, answered with `value`."
  [s plan-text value]
  (let [r (asked-what-next s {"docs/plan.md" plan-text})]
    (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                      {:value value :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                       :usage {} :stop-reason :end :sent {}})))))

(deftest what-next-needs-a-plan
  (testing "without a plan nothing is sent, and the note points to a spec or a plan"
    (let [r (asked-what-next (coding) {})]
      (is (nil? (request-of r :spar/call)))
      (is (= {:kind :no-plan :path "docs/plan.md" :spec? false} (last-note (:state r)))))
    (is (= {:kind :no-plan :path "docs/plan.md" :spec? true}
           (last-note (:state (asked-what-next (coding) {"docs/spec.md" "# Spec\n"}))))))
  (testing "a plan with no step written as a step says so"
    (is (= {:kind :no-steps :path "docs/plan.md"}
           (last-note (:state (asked-what-next (coding) {"docs/plan.md" "# Plan\n\n## Steps\n\n- do things\n"})))))))

(deftest what-next-with-a-plan
  (let [r (asked-what-next (coding) {"docs/plan.md" a-plan "docs/spec.md" "# Spec\n"})
        req (request-of r :spar/call)]
    (testing "the plan and the spec go with the call, as they were read"
      (is (= :what-next (:recipe req)))
      (is (= a-plan (get-in req [:parts :buffers "docs/plan.md"])))
      (is (= "# Spec\n" (get-in req [:parts :buffers "docs/spec.md"])))))
  (let [s (answered-what-next (coding) a-plan
                              {:done {:step 1 :reason "merge-settings and its test cover it."}
                               :next {:step 2 :why "It is all that is left."}
                               :text "Step 1 looks done."})
        sugg (last (get-in s [:spar :session :suggestions]))]
    (testing "a done step is a suggestion in the plan that changes its status and nothing else"
      (is (= {:file "docs/plan.md" :op :replace :find "- **1. Merge settings** (doing)"
              :text "- **1. Merge settings** (done)" :why "Step 1 done"
              :point "merge-settings and its test cover it."}
             (select-keys sugg [:file :op :find :text :why :point])))
      (is (= :pending (:status (talk/suggestion-status (session-of s) sugg)))))
    (testing "the note names the next step from the plan, and why now"
      (is (= "Step 1 looks done. Next: step 2, Load settings. It is all that is left."
             (notes/text (last-note s))))))
  (testing "a step that is done already, or that the plan does not have, is not proposed, and the note says so"
    (let [s (answered-what-next (coding) (str/replace a-plan "(doing)" "(done)")
                                {:done {:step 1 :reason "."} :next {:step 2 :why "Left."} :text "Done."})]
      (is (empty? (get-in s [:spar :session :suggestions])))
      (is (= "Done. Step 1 is marked done already. Next: step 2, Load settings. Left."
             (notes/text (last-note s)))))
    (let [s (answered-what-next (coding) a-plan {:done {:step 9 :reason "."} :next {:step 7 :why "."} :text "Hm."})]
      (is (empty? (get-in s [:spar :session :suggestions])))
      (testing "and a next step the plan does not have is not named as if it were one"
        (is (= "Hm. The plan has no step 9 or 7. Steps 1 and 2 are not done yet." (notes/text (last-note s))))))
    (let [s (answered-what-next (coding) a-plan {:done {:step 2 :reason "."} :next {:step 2 :why "Left."} :text "Ok."})]
      (testing "only the current step is proposed done"
        (is (empty? (get-in s [:spar :session :suggestions])))
        (is (= "Ok. Step 2 is not the current step, so it is not marked done. Next: step 2, Load settings. Left."
               (notes/text (last-note s)))))))
  (testing "every step done is read from the plan, not taken from the model"
    (is (= "All done. Steps 1 and 2 are not done yet."
           (notes/text (last-note (answered-what-next (coding) a-plan {:done nil :next nil :text "All done."})))))
    (let [s (answered-what-next (coding) (str/replace a-plan "(open)" "(done)")
                                {:done {:step 1 :reason "."} :next nil :text "All done."})]
      (is (= 1 (count (get-in s [:spar :session :suggestions]))))
      (is (= "All done. Every step of the plan is done." (notes/text (last-note s)))))))

(deftest a-done-step-accepted
  (let [opened (let [r (run (update (coding) :paths conj "docs/plan.md") [:open-file "docs/plan.md"])]
                 (:state (run (:state r) (reply-to (request-of r :read) :ok {:files {"docs/plan.md" {:text a-plan :version "v1"}}}))))
        answered (answered-what-next opened (str/replace a-plan "Covers" "Covers soon")
                                     {:done {:step 1 :reason "Covered."} :next nil :text "Done."})
        s (:state (run answered [:spar/send "yes 1"]))
        plan-id (first (for [[id b] (:buffers s) :when (= "docs/plan.md" (:path b))] id))]
    (testing "an open tab of the plan is what the call sends, over the disk"
      (is (= a-plan (get-in (last (get-in answered [:spar :session :calls])) [:code "docs/plan.md"]))))
    (testing "yes marks the step done in the plan"
      (is (= {:kind :accepted :ids [1]} (last-note s)))
      (is (str/includes? (editor/text (get-in s [:buffers plan-id :state])) "- **1. Merge settings** (done)")))))
