(ns bare-edit.spar.coding-test
  "Tests what the page shows of a coding session, through the editor.
  It covers the bar, the marks in the code, the line above the input, the review's words
  and the experiment's dialog. What the session does is tested as values of BareSpar's
  step elsewhere."
  (:require [bare-edit.editor :as editor]
            [bare-edit.page :as page]
            [bare-edit.protocol :as p]
            [bare-edit.spar-host]
            [bare-edit.spar.fixtures :as fixtures]
            [bare-edit.spar.notes :as notes]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar.session :as session]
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

))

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
  (let [[_ s] (reviewed (coding) "review" two-points)]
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

(deftest advice-comes-from-the-point-not-the-cursor
  (let [[_ s] (reviewed (coding) "review" two-points)
        r (run (at s "(slurp path)") [:spar/send "advice 1"])]
    (testing "the pane makes the words of the review's call"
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
      (is (str/includes? (pr-str (page/page s (fn [_]))) "review bugs · bugs"))))
  (testing "lenses and a word shows what that lens asks"
    (let [s (:state (run (coding) [:spar/send "lenses bugs"]))]
      (is (str/includes? (pr-str (page/page s (fn [_]))) "an effect inside swap!, which may run it more than once")))))

(deftest the-design-principles-in-the-pane
  (testing "principles lists the seven, as they read in code, with the practices of code"
    (let [r (run (coding) [:spar/send "principles"])
          shown (pr-str (page/page (:state r) (fn [_])))]
      (is (str/includes? shown "and what to watch for in code:"))
      (is (str/includes? shown "Watch for an atom, mutation or state in a closure, where a value passed along would do."))
      (is (str/includes? shown "Practices: Idioms, Names.")))))

(deftest reviewing-the-changes-since-the-last-commit
  (let [r (run (coding) [:spar/send "review changes bugs"])
        r2 (run (:state r) (reply-to (request-of r :git/changes) :ok {:paths ["src/app/settings.clj"] :diff "+x"
                                                                     :texts {"src/app/settings.clj" code}}))
        s (:state (run (:state r2) (reply-to (request-of r2 :spar/call) :ok
                                              {:value {:points [] :text "None."} :asked {:role :user :texts []}
                                               :answered {:role :assistant :text ""} :usage {} :stop-reason :end :sent {}})))]
    (testing "the review says what it reviewed"
      (is (str/includes? (pr-str (page/page s (fn [_]))) "REVIEW · bugs · changes since the last commit")))))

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

