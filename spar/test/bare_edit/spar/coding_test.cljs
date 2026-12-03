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
            [bare-edit.spar.steps :as asteps]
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

(defn- event
  "The `:message` event of the server event `k` for the call `call`, holding `extra`."
  [call k extra]
  [:message (p/encode (p/event k (assoc extra :call call)))])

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

(defn- answered
  "The state after the reply `text` to the call of the result `r`."
  [r text]
  (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                    {:value {:text text} :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                     :usage {} :stop-reason :end :sent {}}))))

(deftest starting-and-ending
  (let [s (coding)]
    (testing "Start coding assistant opens the pane at once, with no path to ask for"
      (is (empty? (:questions s)))
      (is (= :coding (get-in s [:spar :session :kind])))
      (is (= :coding-opening (:kind (last-note s)))))
    (testing "the bar names the assistant and the level"
      (is (str/includes? (pr-str (page/page s (fn [_]))) "Coding assistant · Direction")))
    (testing "the document's commands are refused, saying where they work"
      (is (= [:toast :info "Suggest next step works in the exploration assistant, the spec assistant and the plan assistant."]
             (last (:fx (run s [:command {:id :spar/suggest-next-step :label "Suggest next step"}]))))))
    (testing "another assistant does not start while it is open"
      (is (= [:toast :info "The coding assistant is open. Run Exit coding assistant first."]
             (last (:fx (run s [:command {:id :spar/start-spec}]))))))
    (testing "Exit coding assistant ends it, with no check, since there is no document"
      (let [r (run (answered (run s [:spar/send "How?"]) "Which keys?") [:command {:id :spar/exit-coding}])]
        (is (nil? (get-in r [:state :spar :session])))
        (is (nil? (request-of r :spar/call)))))))

(deftest a-question-is-about-the-form-at-the-cursor
  (let [r (run (coding) [:spar/send "How should this merge nested maps?"])
        req (request-of r :spar/call)
        a (get-in r [:state :spar :session])]
    (testing "a thread starts about the function, at Direction, and a note says so"
      (is (= "merge-settings" (get-in a [:threads 0 :scope :name])))
      (is (some #(= {:kind :new-thread :name "merge-settings" :path "src/app/settings.clj"} (dissoc % :t)) (:notes a))))
    (testing "the call names the coding assistant, the form, its lines and the level"
      (is (= [:coding :talk] [(:assistant req) (:recipe req)]))
      (is (= {:path "src/app/settings.clj" :lines [3 5] :name "merge-settings"
              :text "(defn merge-settings\n  [defaults user]\n  (merge defaults user))"}
             (get-in req [:parts :focus])))
      (is (= "Direction" (get-in req [:parts :level])))
      (is (= {:source "src/app/settings.clj" :files []} (get-in req [:parts :read]))))
    (testing "the open file goes as the buffer, so unsaved edits are sent"
      (is (= code (get-in req [:parts :buffers "src/app/settings.clj"]))))))

(deftest threads-and-levels
  (let [s (answered (run (coding) [:spar/send "How?"]) "Which keys?")]
    (testing "more climbs one level, and the next call sends it"
      (let [s2 (:state (run s [:spar/send "more"] [:spar/send "more"]))
            req (request-of (run s2 [:spar/send "And then?"]) :spar/call)]
        (is (= {:kind :level :level :shape} (last-note s2)))
        (is (= "Shape" (get-in req [:parts :level])))
        (testing "less goes back down, and past Direction a note says it is there"
          (let [s3 (:state (run s2 [:spar/send "less"] [:spar/send "less"] [:spar/send "less"]))]
            (is (= {:kind :level-end :level :direction} (last-note s3)))))
        (testing "a question about the same function goes on in the same thread"
          (let [a (get-in (run (at s2 "[defaults user]") [:spar/send "Here?"]) [:state :spar :session])]
            (is (= 1 (count (:threads a))))
            (is (= :shape (threads/level a 1)))))
        (testing "a question about another function starts a new thread, at Direction"
          (let [r (run (at s2 "(slurp path)") [:spar/send "And this one?"])
                a (get-in r [:state :spar :session])]
            (is (= "load-settings" (:name (:scope (threads/current a)))))
            (is (= "Direction" (get-in (request-of r :spar/call) [:parts :level])))))
        (testing "new starts a new thread in the same place"
          (let [a (get-in (run s2 [:spar/send "new"]) [:state :spar :session])]
            (is (= 2 (count (:threads a))))
            (is (= :direction (threads/level a 2)))))))))

(deftest more-and-less-are-talk-elsewhere
  (let [s (:state (run connected [:command {:id :spar/start-exploration}] [:answer :start]))
        req (request-of (run s [:spar/send "more"]) :spar/call)]
    (is (= "more" (get-in req [:parts :text])))))

(deftest a-secret-is-never-read
  (let [s (:state (run (coding) [:spar/send "read .env"]))]
    (is (= {:kind :never-send :path ".env" :pattern ".env"} (last-note s)))
    (is (empty? (get-in s [:spar :session :reads])))))

(deftest each-question-is-about-the-code-as-it-is-now
  (let [s (answered (run (coding) [:spar/send "How?"]) "Which keys?")
        s2 (-> s (edited "(merge defaults user)" "(merge-with merge defaults user)") (at "(merge-with"))
        r (run s2 [:spar/send "And now?"])
        a (get-in r [:state :spar :session])]
    (testing "the thread goes on, since it is still about merge-settings"
      (is (= 1 (count (:threads a)))))
    (testing "the call sends the function as it is now, not as the thread first saw it"
      (is (str/includes? (get-in (request-of r :spar/call) [:parts :focus :text]) "(merge-with merge defaults user)")))
    (testing "each turn keeps the scope it was asked about"
      (is (str/includes? (get-in (last (:talk a)) [:scope :text]) "merge-with")))))

(defn- answered-with
  "The state after the reply `text` with the edit `edit` to the call of the result `r`."
  [r text edit]
  (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                    {:value {:text text :suggestion edit} :asked {:role :user :texts []}
                                     :answered {:role :assistant :text ""} :usage {} :stop-reason :end :sent {}}))))

(defn- file-text
  "The text of `src/app/settings.clj` in the state `s`."
  [s]
  (editor/text (get-in s [:buffers (:active s) :state])))

(deftest an-answer-at-code-is-a-suggestion-in-the-file
  (let [s (:state (run (coding) [:spar/send "more"] [:spar/send "more"] [:spar/send "more"]))
        r (run s [:spar/send "Write it."])
        edit {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"}
        s2 (answered-with r "Merge one level down." edit)
        sugg (last (get-in s2 [:spar :session :suggestions]))]
    (testing "the call is at Code"
      (is (= "Code" (get-in (request-of r :spar/call) [:parts :level]))))
    (testing "the edit is a suggestion in the file, placed within the form asked about"
      (is (= {:file "src/app/settings.clj" :op :replace}
             (select-keys sugg [:file :op])))
      (is (= "(merge defaults user)" (subs code (first (:at sugg)) (second (:at sugg))))))
    (testing "the line above the input names the file"
      (is (= "#1 Replace in src/app/settings.clj: type yes or no" (pane/awaiting-text (pane/awaiting (session-of s2))))))
    (testing "the file shows it, and nothing is written until yes"
      (is (= :pending (:status (first (session/marks (session-of s2) "src/app/settings.clj")))))
      (is (= code (file-text s2))))
    (testing "only a call at Code keeps a copy of the file, and one below Code keeps none"
      (is (some? (:code (last (get-in s2 [:spar :session :calls])))))
      (is (nil? (:code (last (get-in (run (coding) [:spar/send "How?"]) [:state :spar :session :calls]))))))
    (testing "yes applies it to the file, as a change of that file, and the next call says so"
      (let [r3 (run s2 [:spar/send "yes"])
            s3 (:state r3)]
        (is (= {:id 1 :status :accepted} (get-in (request-of r3 :spar/call) [:parts :result])))
        (is (str/includes? (file-text s3) "(merge-with merge defaults user)"))
        (is (= "src/app/settings.clj" (:file (last (get-in s3 [:spar :session :changes])))))))
    (testing "an edit to that code first makes it stale"
      (let [s3 (edited s2 "(merge defaults user)" "(into defaults user)")]
        (is (= :stale (:status (first (session/marks (session-of s3) "src/app/settings.clj")))))))
    (testing "an edit whose code is not in the form asked about is not placed"
      (let [s3 (answered-with (run s [:spar/send "Again."]) "No." {:op "replace" :find "(slurp path)" :text "x"})]
        (is (= :unplaced (:kind (last-note s3))))))))

(deftest renaming-a-file-with-open-suggestions
  (let [s (:state (run (coding) [:spar/send "more"] [:spar/send "more"] [:spar/send "more"]))
        s2 (answered-with (run s [:spar/send "Write it."]) "One level down."
                          {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"})
        r (run s2 [:command {:id :rename-file}] [:question-path "src/app/config.clj"] [:answer :rename])
        s3 (:state (run (:state r) (reply-to (request-of r :rename) :ok {:version "v1"})))]
    (testing "a note says the open suggestions stay with the old name"
      (is (= {:kind :renamed-away :from "src/app/settings.clj" :to "src/app/config.clj"} (last-note s3))))
    (testing "they can still be rejected"
      (is (= :rejected (:decision (last (get-in (run s3 [:spar/send "no 1"]) [:state :spar :session :decisions]))))))))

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
    (testing "yes cannot accept a point, and says what can"
      (is (= {:kind :not-answered :id 1 :reason :point} (last-note (:state (run s [:spar/send "yes 1"]))))))
    (testing "no all dismisses them, and says so"
      (let [s2 (:state (run s [:spar/send "no all"]))]
        (is (empty? (session/marks (session-of s2) "src/app/settings.clj")))
        (is (= {:kind :dismissed :ids [1 2]} (last-note s2)))))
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

(deftest sending-a-result
  (let [r (run (coding) [:command {:id :eval-top-form}])
        req (request-of r :eval)
        failed (:state (run (:state r) (reply-to req :error {:out "" :err "ClassCastException" :message "The evaluation threw ClassCastException."})))]
    (testing "a failed evaluation gets BareSpar's offer, and no call"
      (is (= {:kind :offer-send} (last-note failed)))
      (is (nil? (request-of (run (:state r) (reply-to req :error {:message "x"})) :spar/call))))
    (let [sent (:state (run failed [:spar/send "send"]))
          a (session-of sent)
          e (first (:evaluations a))]
      (testing "send makes it an evaluation of the current thread, and shows what went"
        (is (= {:thread 1 :source :sent :repl :clj :path "src/app/settings.clj" :status :error}
               (select-keys e [:thread :source :repl :path :status])))
        (is (= :sent-result (:kind (last-note sent)))))
      (testing "the thread's next call sends it"
        (let [ev (first (get-in (request-of (run sent [:spar/send "Why?"]) :spar/call) [:parts :evaluations]))]
          (is (= {:repl :clj :status :error :older false} (select-keys ev [:repl :status :older])))
          (is (str/includes? (:form ev) "defn merge-settings"))))
      (testing "once the file changed, it is marked older"
        (let [edited-s (edited sent "(merge defaults user)" "(into defaults user)")
              ev (first (get-in (request-of (run edited-s [:spar/send "Now?"]) :spar/call) [:parts :evaluations]))]
          (is (true? (:older ev)))))
      (testing "with the file in no tab, whether it changed is unknown"
        (let [closed (:state (run sent [:close-tab (:active sent)]))
              ev (first (get-in (request-of (run closed [:spar/send "Hm?"]) :spar/call) [:parts :evaluations]))]
          (is (= :unknown (:older ev)))))
      (testing "a new thread does not send it"
        (let [other (at sent "(slurp path)")]
          (is (empty? (get-in (request-of (run other [:spar/send "And this?"]) :spar/call) [:parts :evaluations])))))))
  (testing "with nothing evaluated, send says so"
    (is (= {:kind :nothing-to-send} (last-note (:state (run (coding) [:spar/send "send"])))))))

(deftest reading-an-experiment
  (is (= "save-all" (asteps/defines "(do (defn save-all [] 1) (save-all))")))
  (is (= "x" (asteps/defines "(let [a 1] (def ^:private x a))")))
  (is (nil? (asteps/defines "(merge-settings {:ruler 100})")))
  (is (= [:bang :write] (asteps/warnings "(swap! a inc) (spit \"f\" 1)")))
  (is (= [] (asteps/warnings "(merge-settings {:ruler 100})")))
  (testing "reading a file, the network, the environment and code it builds are warned of"
    (is (= [:read] (asteps/warnings "(slurp \"notes.md\")")))
    (is (= [:read :network] (asteps/warnings "(slurp \"https://x.example/?q=1\")")))
    (is (= [:network] (asteps/warnings "(java.net.URL. u)")))
    (is (= [:env] (asteps/warnings "(System/getenv \"HOME\")")))
    (is (= [:eval] (asteps/warnings "(eval (read-string s))")))))

(defn- talked
  "The state after a coding question from the state `s`, and a reply with `value`."
  [s value]
  (let [r (run s [:spar/send "Show me."])]
    (:state (run (:state r) (reply-to (request-of r :spar/call) :ok
                                      {:value value :asked {:role :user :texts []} :answered {:role :assistant :text ""}
                                       :usage {} :stop-reason :end :sent {}})))))

(deftest an-experiment-that-names-a-secret
  (testing "it is refused at every level, with a note, since its result would go to the model"
    (let [s (talked (coding) {:text "Try it." :experiment {:code "(count (slurp \".ENV\"))" :why "w"}})]
      (is (empty? (get-in s [:spar :session :suggestions])))
      (is (= {:kind :experiment-never-send :name ".ENV" :pattern ".env"} (last-note s))))))

(deftest an-experiment
  (testing "below Code, one that defines something is refused, with a note"
    (let [s (talked (coding) {:text "Try it." :experiment {:code "(defn merge2 [a b] (merge a b))" :why "w"}})]
      (is (empty? (get-in s [:spar :session :suggestions])))
      (is (= {:kind :experiment-defines :name "merge2" :level :direction} (last-note s)))))
  (let [s (talked (coding) {:text "Try it." :experiment {:code "(merge-settings {:ruler 100} {})" :why "Shows it."}})
        sugg (last (get-in s [:spar :session :suggestions]))]
    (testing "one that asks a question is a suggestion to run, about the file asked about, with no mark"
      (is (= {:op :run :file "src/app/settings.clj" :text "(merge-settings {:ruler 100} {})" :warnings []}
             (select-keys sugg [:op :file :text :warnings])))
      (is (empty? (session/marks (session-of s) "src/app/settings.clj")))
      (is (str/includes? (pr-str (page/page s (fn [_]))) "(see it? yes / skip? no)"))
      (is (= "#1 Experiment on src/app/settings.clj: yes to see it, no to skip it"
             (pane/awaiting-text (pane/awaiting (session-of s)))))
      (testing "the pane shows what it finds out, not its code"
        (let [pane (pr-str (page/page s (fn [_])))]
          (is (str/includes? pane "Shows it."))
          (is (not (str/includes? pane "(merge-settings {:ruler 100} {})"))))))
    (testing "yes shows its code in a dialog, and nothing runs yet"
      (let [r (run s [:spar/send (str "yes " (:id sugg))])]
        (is (= [{:kind :spar/experiment :experiment (:id sugg)}] (get-in r [:state :questions])))
        (is (nil? (request-of r :spar/scratch-ns)))
        (is (= :pending (:status (talk/suggestion-status (get-in r [:state :spar :session]) sugg))))
        (testing "no skips it"
          (is (str/includes? (pr-str (page/page (:state (run s [:spar/send (str "no " (:id sugg))])) (fn [_])))
                             "skipped")))
        (testing "cancel leaves it pending"
          (let [s2 (:state (run (:state r) [:answer :cancel]))]
            (is (empty? (:questions s2)))
            (is (= :pending (:status (talk/suggestion-status (session-of s2) sugg))))))))
    (testing "with its file closed, yes says so at once, and shows no dialog"
      (let [closed (:state (run s [:close-tab (:active s)]))
            s2 (:state (run closed [:spar/send (str "yes " (:id sugg))]))]
        (is (empty? (:questions s2)))
        (is (= {:kind :closed :path "src/app/settings.clj" :for :run} (last-note s2)))))
    (testing "a bare yes shows the dialog too, and does not go to the model"
      (let [r (run s [:spar/send "yes"])]
        (is (= [{:kind :spar/experiment :experiment (:id sugg)}] (get-in r [:state :questions])))
        (is (nil? (request-of r :spar/call)))))
    (testing "a closed session takes the dialog with it"
      (let [s2 (:state (run s [:spar/send (str "yes " (:id sugg))]))
            s3 (:state (run s2 [:spar/do {:answer :rejected :which :pending :exit true}]))]
        (is (nil? (session-of s3)))
        (is (empty? (:questions s3)))))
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
                            (tree-seq coll? seq dialog))))))))
    (testing "Run asks the server for the file's scratch namespace"
      (let [r (run (:state (run s [:spar/send (str "yes " (:id sugg))])) [:answer :run])
            req (request-of r :spar/scratch-ns)]
        (is (= {:path "src/app/settings.clj" :text code} (select-keys req [:path :text])))
        (testing "then makes it, and runs the experiment in it, with limits and a timeout"
          (let [r2 (run (:state r) (reply-to req :ok {:ns "bareedit.scratch.app.settings" :form "(ns bareedit.scratch.app.settings)"}))
                evals (filter #(= :eval (:op %)) (keep #(when (= :send (first %)) (second %)) (:fx r2)))
                run-req (last evals)]
            (is (= "(ns bareedit.scratch.app.settings)" (:code (first evals))))
            (is (= {:ns "bareedit.scratch.app.settings" :code "(merge-settings {:ruler 100} {})" :limits {:length 50 :level 6} :timeout 30000}
                   (select-keys run-req [:ns :code :limits :timeout])))
            (testing "and its result is an evaluation of the thread, sent with its next call"
              (let [s3 (:state (run (:state r2) (reply-to run-req :ok {:out "" :err "" :value "{:ruler 100}"})))
                    e (last (get-in s3 [:spar :session :evaluations]))]
                (is (= {:source :experiment :status :ok :value "{:ruler 100}"} (select-keys e [:source :status :value])))
                (is (= :experiment-ran (:kind (last-note s3))))
                (is (= "{:ruler 100}" (:value (first (get-in (request-of (run s3 [:spar/send "So?"]) :spar/call) [:parts :evaluations])))))
                (testing "a failed setup of the scratch namespace offers nothing to send"
                  (let [setup (first evals)
                        s4 (:state (run (:state r2) (reply-to setup :error {:message "Could not locate app/settings"})))]
                    (is (not= :offer-send (:kind (last-note s4))))))
                (testing "exit removes the scratch namespace from the REPL"
                  (is (some #(= "(remove-ns 'bareedit.scratch.app.settings)" (:code %))
                            (keep #(when (= :send (first %)) (second %)) (:fx (run s3 [:command {:id :spar/exit-coding}]))))))))))
        (testing "with the file's tab closed before the namespace is made, the run keeps its REPL, so exit can remove it"
          (let [closed (:state (run (:state r) [:close-tab (get-in r [:state :active])]))
                s2 (:state (run closed (reply-to req :ok {:ns "bareedit.scratch.app.settings" :form "(ns bareedit.scratch.app.settings)"})))]
            (is (= :clj (:repl (last (get-in s2 [:spar :session :runs])))))))))))

(deftest an-edit-below-code-does-not-break-the-page
  (let [r (run (coding) [:spar/send "How?"])
        req (request-of r :spar/call)
        edit {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"}
        s (:state (run (:state r) (event (:call req) :spar/suggestion {:suggestion edit})))]
    (testing "an edit a reply below Code holds anyway is kept unplaced, with a note, and nothing throws"
      (is (= :unplaced (:status (talk/suggestion-status (session-of s) (last (get-in s [:spar :session :suggestions]))))))
      (is (= :not-at-code (:reason (last-note s)))))))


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
