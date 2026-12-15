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
      (is (= ["Cost"] (open-areas c2))))
    (testing "dismiss and talk answer only blind spots"
      (let [c3 (d/run (s/suggested) [:spar/send "dismiss 1"])]
        (is (= {:kind :not-answered :id 1 :reason :not-blind-spot} (d/last-note c3))))
      (is (= {:kind :not-answered :id 1 :reason :not-blind-spot}
             (d/last-note (d/run (s/suggested) [:spar/send "talk 1"])))))
    (testing "dismiss all with none open says so"
      (is (= {:kind :no-blind-spots}
             (d/last-note (d/run c [:spar/send (str "dismiss " two)] [:spar/send (str "talk " one)]
                                 [:spar/send "dismiss all"])))))))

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
