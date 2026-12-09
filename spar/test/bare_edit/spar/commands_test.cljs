(ns bare-edit.spar.commands-test
  "Tests of the commands of a session: files, pending, next steps, what next and refusals."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.drive :as d]
            [bare-edit.spar.scenes :as s]
            [bare-edit.spar.steps :as steps]
            [bare-edit.spar.talk :as talk]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

;; ── E. Files and what is pending ───────────────────────────────────────

(deftest pointing-to-files
  (let [c (d/run (s/started) [:spar/send "read notes/idea.md"])]
    (testing "read points to a file, and files lists them"
      (is (= ["notes/idea.md"] (talk/files-now (:reads (d/session c)))))
      (is (= {:kind :reads :path "notes/idea.md"} (d/last-note c)))
      (is (= {:kind :files :paths ["notes/idea.md"]} (d/last-note (d/run c [:spar/send "files"])))))
    (testing "forget stops pointing to it"
      (let [c2 (d/run c [:spar/send "forget notes/idea.md"])]
        (is (= [] (talk/files-now (:reads (d/session c2)))))
        (is (= {:kind :forgets :path "notes/idea.md"} (d/last-note c2)))))
    (testing "a path the project does not have is a note"
      (is (= {:kind :no-file :path "notes/idee.md"} (d/last-note (d/run (s/started) [:spar/send "read notes/idee.md"])))))
    (testing "a secret the project has is never read"
      (let [c2 (d/run (update-in (s/coding) [:view :paths] conj ".env") [:spar/send "read .env"])]
        (is (= {:kind :never-send :path ".env" :pattern ".env"} (d/last-note c2)))
        (is (empty? (:reads (d/session c2))))))))

(deftest asking-for-the-callers
  (let [c (d/run (s/coding) [:spar/send "callers"])]
    (testing "callers sends nothing, and says what the next message brings"
      (is (empty? (d/requests c)))
      (is (= {:kind :callers-next} (d/last-note c))))
    (testing "the next message asks for them"
      (is (= #{:callers} (get-in (d/request-of (d/run c [:spar/send "Who calls it?"]) :spar/call) [:parts :requested]))))
    (testing "the message after it does not"
      (let [c2 (d/run (d/talked c "Who calls it?" {:text "Two places."}) [:spar/send "And then?"])]
        (is (nil? (get-in (d/request-of c2 :spar/call) [:parts :requested])))))))

(deftest showing-the-last-request
  (testing "request notes the call whose request was sent last"
    (let [c (s/suggested)]
      (is (= {:kind :request :call (get-in (d/session c) [:last-sent :call])} (d/last-note (d/run c [:spar/send "request"]))))))
  (testing "before any call has ended, there is none to show"
    (is (= :no-request (:kind (d/last-note (d/run (s/started) [:spar/send "request"])))))))

(deftest listing-the-pending-suggestions
  (is (= {:kind :pending :ids []} (d/last-note (d/run (s/started) [:spar/send "pending"]))))
  (is (= {:kind :pending :ids [1]} (d/last-note (d/run (s/suggested) [:spar/send "pending"])))))

;; ── E. Next steps ──────────────────────────────────────────────────────

(deftest suggesting-a-next-step
  (let [c (d/run (s/accepted) (s/command :spar/suggest-next-step))]
    (testing "its words are a turn, sent as talk"
      (is (= steps/next-step-words (get-in (d/request-of c :spar/call) [:parts :text])))
      (is (= steps/next-step-words (:turn/text (last (:talk (d/session c)))))))
    (testing "while its reply runs, a command that calls the model waits, with a toast"
      (let [c2 (d/run c (s/command :spar/review-document))]
        (is (nil? (d/request-of c2 :spar/call)))
        (is (seq (d/effects-of c2 :toast)))))))

(def ^:private plan-path
  "docs/plan.md")

(def ^:private a-plan
  "A plan whose first step is being worked on."
  "# Plan\n\n## Goal\n\n## Steps\n\n- **1. Merge settings** (doing)\n  Covers: Acceptance 1.\n\n- **2. Load settings** (open)\n\n## Risks\n")

(defn- asked-what-next
  "What next from the context `ctx`, after the server read `files`, `{path text}`.
  A path missing from `files` is absent on disk."
  [ctx files]
  (let [c (d/run ctx (s/command :spar/what-next {:label "What next"}))]
    (d/run c (d/reply-to (d/request-of c :read) :ok
                         {:files (into {} (for [path [plan-path "docs/spec.md"]]
                                            [path (if-let [t (get files path)]
                                                    {:file/text t :file/version "v1"}
                                                    {:file/text "" :file/version :absent})]))}))))

(defn- answered-what-next
  "What next from the context `ctx`, with the plan `plan-text` on disk, answered with `value`."
  [ctx plan-text value]
  (let [c (asked-what-next ctx {plan-path plan-text})]
    (d/run c (d/ended (d/request-of c :spar/call) value))))

(deftest what-next-needs-a-plan
  (testing "without a plan nothing is sent, and the note says whether a spec is there"
    (let [c (asked-what-next (s/coding) {})]
      (is (nil? (d/request-of c :spar/call)))
      (is (= {:kind :no-plan :path plan-path :spec? false} (d/last-note c))))
    (is (= {:kind :no-plan :path plan-path :spec? true} (d/last-note (asked-what-next (s/coding) {"docs/spec.md" "# Spec\n"})))))
  (testing "a plan with no step written as a step says so"
    (is (= {:kind :no-steps :path plan-path}
           (d/last-note (asked-what-next (s/coding) {plan-path "# Plan\n\n## Steps\n\n- do things\n"}))))))

(deftest what-next-with-a-plan
  (testing "the plan and the spec go with the call, as they were read"
    (let [req (d/request-of (asked-what-next (s/coding) {plan-path a-plan "docs/spec.md" "# Spec\n"}) :spar/call)]
      (is (= :what-next (:recipe req)))
      (is (= {plan-path a-plan "docs/spec.md" "# Spec\n"} (select-keys (get-in req [:parts :buffers]) [plan-path "docs/spec.md"])))))
  (testing "the current step done is a suggestion in the plan that changes its status, and the note names the next"
    (let [c (answered-what-next (s/coding) a-plan {:done {:step 1 :reason "Its test covers it."}
                                                   :next {:step 2 :why "It is all that is left."}
                                                   :text "Step 1 looks done."})
          sugg (last (:suggestions (d/session c)))]
      (is (= {:suggestion/path plan-path :suggestion/op :replace
              :suggestion/find "- **1. Merge settings** (doing)"
              :suggestion/text "- **1. Merge settings** (done)" :suggestion/point "Its test covers it."}
             (select-keys sugg [:suggestion/path :suggestion/op :suggestion/find :suggestion/text
                                :suggestion/point])))
      (is (= {:kind :what-next :next {:number 2 :name "Load settings" :why "It is all that is left."} :text "Step 1 looks done."}
             (d/last-note c)))))
  (testing "a step the plan does not let it propose is not, and the note says why"
    (let [c (answered-what-next (s/coding) (str/replace a-plan "(doing)" "(done)") {:done {:step 1 :reason "."} :next nil :text "Done."})]
      (is (empty? (:suggestions (d/session c))))
      (is (= 1 (:done-already (d/last-note c)))))))

(deftest a-done-step-accepted
  (let [c (-> (s/coding)
              (d/opened plan-path a-plan)
              (answered-what-next (str/replace a-plan "Covers" "Covers soon") {:done {:step 1 :reason "Covered."} :next nil :text "Done."}))]
    (testing "an open tab of the plan is what the call sends, over the disk"
      (is (= a-plan (get-in (last (:calls (d/session c))) [:call/code plan-path]))))
    (testing "yes marks the step done in the plan"
      (let [c2 (d/run c [:spar/send "yes 1"])]
        (is (= {:kind :accepted :ids [1]} (d/last-note c2)))
        (is (d/includes? c2 plan-path "- **1. Merge settings** (done)"))))))

;; ── E. What a session refuses, and the focus ───────────────────────────

(deftest commands-a-session-refuses
  (testing "a command of a session with nothing open names the commands that start one"
    (is (= [[:toast :info (assistants/nothing-open-text)]] (:fx (d/run s/nothing-open (s/command :spar/review-document))))))
  (testing "a document's command in the coding session names the assistants it works in"
    (is (= [[:toast :info (assistants/document-only-text "Suggest next step")]]
           (:fx (d/run (s/coding) (s/command :spar/suggest-next-step {:label "Suggest next step"})))))))

(deftest the-commands-put-the-focus-in-the-pane
  (testing "after a command of the session, what is typed next goes to the pane"
    (is (= [:focus] (last (:fx (s/started)))))
    (is (= [:focus] (last (:fx (d/run (s/accepted) (s/command :spar/review-document))))))
    (is (= [:focus] (last (:fx (d/run (s/accepted) (s/command :spar/exit-exploration {:exit :exploration})))))))
  (testing "a refused command leaves the focus where it is"
    (is (empty? (d/effects-of (d/run s/nothing-open (s/command :spar/review-document)) :focus)))))
