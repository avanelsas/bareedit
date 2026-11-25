(ns bare-edit.assistant.coding-test
  "Tests the coding assistant's session as values in and values out.
  It covers its start and exit, what a question is about, its threads and levels, and what
  a call sends."
  (:require [bare-edit.assistant.steps]
            [bare-edit.assistant.threads :as threads]
            [bare-edit.editor :as editor]
            [bare-edit.page :as page]
            [bare-edit.protocol :as p]
            [bare-edit.steps :as steps]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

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
  (dissoc (last (get-in s [:assistant :notes])) :t))

(def ^:private code
  "A Clojure file with two functions."
  "(ns app.settings)\n\n(defn merge-settings\n  [defaults user]\n  (merge defaults user))\n\n(defn load-settings\n  [path]\n  (slurp path))\n")

(def ^:private connected
  "A connected state whose project holds the file `src/app/settings.clj` and a `.env`."
  (:state (run (assoc steps/initial-state :paths ["src/app/settings.clj" ".env"]) [:connected])))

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
  (-> connected with-file (at "(merge defaults") (run [:command {:id :start-coding}]) :state))

(defn- answered
  "The state after the reply `text` to the call of the result `r`."
  [r text]
  (:state (run (:state r) (reply-to (request-of r :assistant/call) :ok
                                    {:value {:text text} :message {:role "user" :content []} :content []
                                     :usage {} :stop-reason "end_turn" :sent {}}))))

(deftest starting-and-ending
  (let [s (coding)]
    (testing "Start coding assistant opens the pane at once, with no path to ask for"
      (is (empty? (:questions s)))
      (is (= :coding (get-in s [:assistant :kind])))
      (is (= :coding-opening (:kind (last-note s)))))
    (testing "the bar names the assistant and the level"
      (is (str/includes? (pr-str (page/page s (fn [_]))) "Coding assistant · Direction")))
    (testing "the document's commands are refused, saying where they work"
      (is (= [:toast :info "Suggest next step works in the exploration assistant and the spec assistant."]
             (last (:fx (run s [:command {:id :suggest-next-step :label "Suggest next step"}]))))))
    (testing "another assistant does not start while it is open"
      (is (= [:toast :info "The coding assistant is open. Run Exit coding assistant first."]
             (last (:fx (run s [:command {:id :start-spec}]))))))
    (testing "Exit coding assistant ends it, with no check, since there is no document"
      (let [r (run (answered (run s [:assistant-send "How?"]) "Which keys?") [:command {:id :exit-coding}])]
        (is (nil? (get-in r [:state :assistant])))
        (is (nil? (request-of r :assistant/call)))))))

(deftest a-question-is-about-the-form-at-the-cursor
  (let [r (run (coding) [:assistant-send "How should this merge nested maps?"])
        req (request-of r :assistant/call)
        a (get-in r [:state :assistant])]
    (testing "a thread starts about the function, at Direction, and a note says so"
      (is (= "merge-settings" (get-in a [:threads 0 :scope :name])))
      (is (some #(= {:kind :new-thread :name "merge-settings" :path "src/app/settings.clj"} (dissoc % :t)) (:notes a))))
    (testing "the call names the coding assistant, the form, its lines and the level"
      (is (= [:coding :talk] [(:assistant req) (:recipe req)]))
      (is (= {:path "src/app/settings.clj" :lines "3-5" :name "merge-settings"
              :text "(defn merge-settings\n  [defaults user]\n  (merge defaults user))"}
             (get-in req [:parts :focus])))
      (is (= "Direction" (get-in req [:parts :level])))
      (is (= {:source "src/app/settings.clj" :files []} (get-in req [:parts :read]))))
    (testing "the open file goes as the buffer, so unsaved edits are sent"
      (is (= code (get-in req [:parts :buffers "src/app/settings.clj"]))))))

(deftest threads-and-levels
  (let [s (answered (run (coding) [:assistant-send "How?"]) "Which keys?")]
    (testing "more climbs one level, and the next call sends it"
      (let [s2 (:state (run s [:assistant-send "more"] [:assistant-send "more"]))
            req (request-of (run s2 [:assistant-send "And then?"]) :assistant/call)]
        (is (= {:kind :level :level :shape} (last-note s2)))
        (is (= "Shape" (get-in req [:parts :level])))
        (testing "less goes back down, and past Direction a note says it is there"
          (let [s3 (:state (run s2 [:assistant-send "less"] [:assistant-send "less"] [:assistant-send "less"]))]
            (is (= {:kind :level-end :level :direction} (last-note s3)))))
        (testing "a question about the same function goes on in the same thread"
          (let [a (get-in (run (at s2 "[defaults user]") [:assistant-send "Here?"]) [:state :assistant])]
            (is (= 1 (count (:threads a))))
            (is (= :shape (threads/level a 1)))))
        (testing "a question about another function starts a new thread, at Direction"
          (let [r (run (at s2 "(slurp path)") [:assistant-send "And this one?"])
                a (get-in r [:state :assistant])]
            (is (= "load-settings" (:name (:scope (threads/current a)))))
            (is (= "Direction" (get-in (request-of r :assistant/call) [:parts :level])))))
        (testing "new starts a new thread in the same place"
          (let [a (get-in (run s2 [:assistant-send "new"]) [:state :assistant])]
            (is (= 2 (count (:threads a))))
            (is (= :direction (threads/level a 2)))))))))

(deftest more-and-less-are-talk-elsewhere
  (let [s (:state (run connected [:command {:id :start-exploration}] [:answer :start]))
        req (request-of (run s [:assistant-send "more"]) :assistant/call)]
    (is (= "more" (get-in req [:parts :text])))))

(deftest a-secret-is-never-read
  (let [s (:state (run (coding) [:assistant-send "read .env"]))]
    (is (= {:kind :never-send :path ".env" :pattern ".env"} (last-note s)))
    (is (empty? (get-in s [:assistant :reads])))))

(deftest each-question-is-about-the-code-as-it-is-now
  (let [s (answered (run (coding) [:assistant-send "How?"]) "Which keys?")
        s2 (-> s (edited "(merge defaults user)" "(merge-with merge defaults user)") (at "(merge-with"))
        r (run s2 [:assistant-send "And now?"])
        a (get-in r [:state :assistant])]
    (testing "the thread goes on, since it is still about merge-settings"
      (is (= 1 (count (:threads a)))))
    (testing "the call sends the function as it is now, not as the thread first saw it"
      (is (str/includes? (get-in (request-of r :assistant/call) [:parts :focus :text]) "(merge-with merge defaults user)")))
    (testing "each turn keeps the scope it was asked about"
      (is (str/includes? (get-in (last (:talk a)) [:scope :text]) "merge-with")))))
