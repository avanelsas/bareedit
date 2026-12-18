(ns bare-edit.spar.blind-spots-session-test
  "Tests of Find blind spots in a session: the call, the limit, dismissing and talking."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.blind-spots :as blind-spots]
            [bare-edit.spar.drive :as d]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.talk :as talk]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private find-them
  "The event of Find blind spots."
  (s/command :spar/find-blind-spots {:label "Find blind spots"}))

(defn- spot
  "A blind spot of the area `area`, as the model answers it."
  [area]
  {:area area :missing (str area " is not touched.") :question (str "Does " area " matter?")})

(defn- found
  "The context after Find blind spots from `ctx`, answered with blind spots of `areas`."
  [ctx areas]
  (let [c (d/run ctx find-them)]
    (d/run c (d/ended (d/request-of c :spar/call) {:blind-spots (mapv spot areas) :text ""}))))

(defn- open-areas
  "The areas of the blind spots open in the session of `ctx`, in order."
  [ctx]
  (map :suggestion/why (talk/open-blind-spots (d/session ctx))))

(deftest a-run-names-at-most-three
  (let [c (d/run (s/accepted) find-them)
        req (d/request-of c :spar/call)]
    (testing "the call asks for three, with no area known yet"
      (is (= :blind-spots (:recipe req)))
      (is (= {:count blind-spots/limit :known []} (get-in req [:parts :blind-spots-ask]))))
    (testing "of more than three, repeats left out, the first three are kept as points"
      (let [c2 (found (s/accepted) ["Time" "Time" "Cost" "Failure" "Evidence"])]
        (is (= ["Time" "Cost" "Failure"] (open-areas c2)))
        (is (= [:blind-spots :blind-spots :blind-spots]
               (map :suggestion/source (take-last 3 (:suggestions (d/session c2))))))))
    (testing "none found is said, and nothing is open"
      (let [c2 (found (s/accepted) [])]
        (is (= :blind-spots-none (:kind (d/last-note c2))))
        (is (empty? (open-areas c2)))))))

(deftest dismissed-blind-spots-are-written-down-and-not-named-again
  (let [c (found (s/accepted) ["Time" "Cost" "Failure"])
        ids (mapv :suggestion/id (talk/open-blind-spots (d/session c)))
        c2 (d/run c [:spar/send "dismiss all"])]
    (testing "dismiss all writes a line for each in the Blind spots section"
      (is (= {:kind :dismissed :ids ids} (d/last-note c2)))
      (is (= #{:dismissed} (set (map #(:decision/answer (talk/decision-of (d/session c2) %)) ids))))
      (is (d/includes? c2 s/document-path "## Blind spots\n\n- Time: dismissed\n- Cost: dismissed\n- Failure: dismissed"))
      (is (empty? (open-areas c2))))
    (testing "the next run is told the dismissed areas, and asks for three again"
      (is (= {:count 3 :known ["Cost" "Failure" "Time"]}
             (get-in (d/request-of (d/run c2 find-them) :spar/call) [:parts :blind-spots-ask]))))
    (testing "and an area the model names again is left out"
      (is (= ["Evidence"] (open-areas (found c2 ["Time" "Evidence"])))))))

(deftest open-blind-spots-come-first
  (let [c (found (s/accepted) ["Time" "Cost" "Failure"])
        [one] (mapv :suggestion/id (talk/open-blind-spots (d/session c)))]
    (testing "with three open, nothing is sent and a note says to answer them"
      (let [c2 (d/run c find-them)]
        (is (nil? (d/request-of c2 :spar/call)))
        (is (= :blind-spots-open (:kind (d/last-note c2))))))
    (testing "with one dismissed, the run looks for one more, and knows the open areas"
      (let [c2 (d/run c [:spar/send (str "dismiss " one)] find-them)
            req (d/request-of c2 :spar/call)]
        (is (= {:count 1 :known ["Cost" "Failure" "Time"]} (get-in req [:parts :blind-spots-ask])))
        (is (= {:kind :blind-spots-open :ids [(inc one) (+ 2 one)] :more 1} (d/last-note c2)))))))

(deftest talking-about-a-blind-spot
  (let [c (found (s/accepted) ["Time" "Cost"])
        [one two] (mapv :suggestion/id (talk/open-blind-spots (d/session c)))
        c2 (d/run c [:spar/send (str "talk " one)])
        req (d/request-of c2 :spar/call)]
    (testing "it goes to the model as the developer's message, and is no longer open"
      (is (= :talk (:recipe req)))
      (is (str/starts-with? (get-in req [:parts :text]) "Let's talk about the blind spot Time."))
      (is (= ["Cost"] (open-areas c2)))
      (is (= :discussed (:decision/answer (talk/decision-of (d/session c2) one)))))
    (testing "it writes nothing in the document, and is not answered twice"
      (is (empty? (d/effects-of c2 :edit)))
      (doseq [line ["talk " "dismiss " "no "]]
        (is (= {:kind :not-answered :id one :reason :discussed}
               (d/last-note (d/run c2 [:spar/send (str line one)]))))))
    (testing "a dismissed one is not answered twice either"
      (doseq [line ["talk " "dismiss " "no "]]
        (is (= {:kind :not-answered :id one :reason :dismissed}
               (d/last-note (d/run c [:spar/send (str "dismiss " one)] [:spar/send (str line one)]))))))
    (testing "an answer typed after it goes along, and closes it too"
      (let [c3 (d/run c [:spar/send (str "talk " one ": Use a clock")])
            text (get-in (d/request-of c3 :spar/call) [:parts :text])]
        (is (str/starts-with? text "Let's talk about the blind spot Time."))
        (is (str/ends-with? text "\n\nMy answer: Use a clock"))
        (is (= ["Cost"] (open-areas c3)))))
    (testing "when it cannot be sent, it stays open and the typed line is given back"
      (let [line (str "talk " one ": Use a clock")
            draft #(get-in % [:spar :pane :draft])
            offline (d/run (assoc-in c [:view :connected?] false) [:spar/submit line])
            unknown (d/run c [:spar/submit "talk 99: Use a clock"])]
        (is (= :not-connected (:kind (d/last-note offline))))
        (is (= ["Time" "Cost"] (open-areas offline)))
        (is (= line (draft offline)))
        (is (= {:kind :not-answered :id 99 :reason :unknown} (d/last-note unknown)))
        (is (= "talk 99: Use a clock" (draft unknown)))
        (is (= "" (draft (d/run c [:spar/submit line]))))
        (is (= "talk 99: x\n\nhalf" (draft (d/run c [:spar/draft "half"] [:spar/send "talk 99: x"]))))))
    (testing "dismiss and talk answer only blind spots"
      (let [c3 (d/run (s/suggested) [:spar/send "dismiss 1"])]
        (is (= {:kind :not-answered :id 1 :reason :not-blind-spot} (d/last-note c3))))
      (is (= {:kind :not-answered :id 1 :reason :not-blind-spot}
             (d/last-note (d/run (s/suggested) [:spar/send "talk 1"])))))
    (testing "dismiss all with none open says so"
      (is (= {:kind :no-blind-spots}
             (d/last-note (d/run c [:spar/send (str "dismiss " two)] [:spar/send (str "talk " one)]
                                 [:spar/send "dismiss all"])))))))

(deftest dismissing-when-the-section-is-gone
  (let [c (d/edited (found (s/accepted) ["Time" "Cost"]) s/document-path "## Blind spots\n" "")
        c2 (d/run c [:spar/send "dismiss all"])]
    (testing "the section comes back, and holds the lines"
      (is (str/ends-with? (d/text-of c2 s/document-path) "\n\n## Blind spots\n\n- Time: dismissed\n- Cost: dismissed\n")))
    (testing "so the next run knows them"
      (is (= ["Cost" "Time"] (get-in (d/request-of (d/run c2 find-them) :spar/call) [:parts :blind-spots-ask :known]))))
    (testing "with the document closed, they stay open and a note says so"
      (let [c3 (d/run (assoc-in c [:view :open] {}) [:spar/send "dismiss all"])]
        (is (= {:kind :closed :path s/document-path :for :dismissed} (d/last-note c3)))
        (is (= ["Time" "Cost"] (open-areas c3)))))))

(deftest dismissing-under-a-heading-on-the-last-line
  (let [c (d/edited (found (s/accepted) ["Time"]) s/document-path "## Blind spots\n" "## Blind spots")
        doc (d/text-of c s/document-path)
        c2 (d/run c [:spar/send "dismiss all"])]
    (testing "the heading has no newline after it, and the line goes under it, with no second heading"
      (is (str/ends-with? doc "## Blind spots"))
      (is (= (str doc "\n\n- Time: dismissed") (d/text-of c2 s/document-path))))))

(deftest dismissing-after-a-section-is-added-below
  (let [c (d/edited (found (s/accepted) ["Time"]) s/document-path "## Blind spots\n"
                    "## Blind spots\n\n## Extra\n\nStuff.\n")
        c2 (d/run c [:spar/send "dismiss all"])]
    (testing "the line goes under Blind spots, not under the section after it"
      (is (str/includes? (d/text-of c2 s/document-path) "## Blind spots\n\n- Time: dismissed\n\n## Extra\n")))
    (testing "so the next run knows it"
      (is (= ["Time"] (get-in (d/request-of (d/run c2 find-them) :spar/call) [:parts :blind-spots-ask :known]))))))

(deftest yes-and-no-do-not-answer-a-blind-spot
  (let [c (found (s/accepted) ["Time" "Cost"])
        [one two] (mapv :suggestion/id (talk/open-blind-spots (d/session c)))
        refused (fn [id] {:kind :not-answered :id id :reason :blind-spot})]
    (testing "by number, or all, they leave it open, write nothing and say what to type"
      (doseq [[line ids] [[(str "yes " one) [one]] [(str "no " one) [one]]
                          ["yes all" [one two]] ["no all" [one two]]]
              :let [c2 (d/run c [:spar/send line])]]
        (is (= (map refused ids)
               (map #(select-keys % [:kind :id :reason]) (take-last (count ids) (:notes (d/session c2)))))
            line)
        (is (= ["Time" "Cost"] (open-areas c2)) line)
        (is (empty? (d/effects-of c2 :edit)) line)))
    (testing "dismiss still answers it"
      (is (= ["Cost"] (open-areas (d/run c [:spar/send (str "dismiss " one)])))))
    (testing "no stale clears one that an edit has made stale"
      (let [noted (found (d/edited (s/accepted) s/document-path "## Blind spots\n" "## Blind spots\n\n## Notes\n")
                         ["Time"])
            spot-of #(last (:suggestions (d/session %)))
            stale (d/edited noted s/document-path "## Blind spots\n\n## Notes\n" "")
            status #(:status (talk/suggestion-status (d/session %) (spot-of %)))]
        (is (= :stale (status stale)))
        (is (= :rejected (status (d/run stale [:spar/send "no stale"]))))))
    (testing "a point of a review of code is not dismissed as a blind spot"
      (is (= {:kind :not-answered :id 1 :reason :not-blind-spot}
             (d/last-note (d/run (s/reviewed) [:spar/send "dismiss 1"])))))
    (testing "discard at exit still leaves it all and closes"
      (let [asked (d/run c (s/command :spar/exit))
            c2 (d/run asked (d/ended (d/request-of asked :spar/call) {:points [] :text "Fine."}))]
        (is (= :exit-question (:kind (d/last-note c2))))
        (is (nil? (d/session (d/run c2 [:spar/send "discard"]))))))))

(deftest talking-about-a-blind-spot-while-a-reply-runs
  (let [c (found (s/accepted) ["Time" "Cost"])
        [one] (mapv :suggestion/id (talk/open-blind-spots (d/session c)))
        line (str "talk " one ": Use a clock")
        busy (d/run c [:spar/submit "Hi"])
        reply (d/ended (d/request-of busy :spar/call) {:move "ask" :text "Ok."})
        waiting (d/run busy [:spar/submit line] [:spar/submit "And more"])
        closed #(assoc-in % [:view :open] {})
        draft #(get-in % [:spar :pane :draft])]
    (testing "it waits, and is discussed while it waits"
      (is (= ["Cost"] (open-areas waiting)))
      (is (= [line "And more"] (map :message/line (:queued (d/session waiting))))))
    (testing "when the reply ends, the messages go as one, and it is closed"
      (let [c2 (d/run waiting reply)
            text (get-in (d/request-of c2 :spar/call) [:parts :text])]
        (is (str/starts-with? text "Let's talk about the blind spot Time."))
        (is (str/ends-with? text "\n\nMy answer: Use a clock\n\nAnd more"))
        (is (= ["Cost"] (open-areas c2)))))
    (testing "when they cannot be sent then, it stays open, and what was typed is given back"
      (let [c2 (d/run (closed waiting) reply)]
        (is (= :closed (:kind (d/last-note c2))))
        (is (= ["Time" "Cost"] (open-areas c2)))
        (is (= (str line "\n\nAnd more") (draft c2)))))
    (testing "so dismiss does not answer it, and dismiss all leaves it to the talk"
      (let [c2 (d/run waiting [:spar/send (str "dismiss " one)])]
        (is (= {:kind :not-answered :id one :reason :discussed} (d/last-note c2))))
      (let [c2 (d/run waiting [:spar/send "dismiss all"] reply)]
        (is (= [:discussed] (keep #(when (= one (:decision/suggestion %)) (:decision/answer %))
                                  (:decisions (d/session c2)))))
        (is (not (str/includes? (d/text-of c2 s/document-path) "- Time: dismissed")))))
    (testing "and a second talk about it is refused, and given back"
      (let [c2 (d/run waiting [:spar/submit (str "talk " one)])]
        (is (= {:kind :not-answered :id one :reason :discussed} (d/last-note c2)))
        (is (= (str "talk " one) (draft c2)))))
    (testing "with the document closed, it waits as chat does"
      (is (= [line] (map :message/line (:queued (d/session (d/run (closed busy) [:spar/submit line])))))))))

(deftest a-document-without-the-section-gets-it-first
  (let [c (d/edited (s/accepted) s/document-path "## Blind spots\n" "")
        c2 (d/run c find-them)
        req (d/request-of c2 :spar/call)]
    (is (= 1 (count (d/effects-of c2 :edit))))
    (is (d/includes? c2 s/document-path "\n## Blind spots\n"))
    (testing "the call sees it, so a dismissal has its place"
      (let [c3 (d/run c2 (d/ended req {:blind-spots [(spot "Time")] :text ""}) [:spar/send "dismiss all"])]
        (is (d/includes? c3 s/document-path "## Blind spots\n\n- Time: dismissed"))))))

(deftest only-in-a-document-assistant
  (is (= [[:toast :info (assistants/document-only-text "Find blind spots")]]
         (d/effects-of (d/run (s/coding) find-them) :toast))))

(deftest the-pane-waits-for-every-open-blind-spot
  (let [c (found (s/accepted) ["Time" "Cost" "Failure"])
        [one] (mapv :suggestion/id (talk/open-blind-spots (d/session c)))
        c2 (found (d/run c [:spar/send (str "dismiss " one)]) ["Evidence"])]
    (testing "the open ones of earlier runs are counted with the new one"
      (is (= {:kind :blind-spots :ids [(inc one) (+ 2 one) (+ 3 one)]} (pane/awaiting (d/session c2))))
      (is (str/starts-with? (pane/awaiting-text (pane/awaiting (d/session c2))) "3 blind spots are open")))))
