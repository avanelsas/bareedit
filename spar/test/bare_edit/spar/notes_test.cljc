(ns bare-edit.spar.notes-test
  "Tests the words of the notes in BareSpar's pane."
  (:require [bare-edit.spar.notes :as notes]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is]]))

(deftest the-words-of-a-note
  (are [note words] (= words (notes/text note))
    {:kind :accepted :ids [12]}                                  "Accepted #12."
    {:kind :starting-from :path "docs/exploration.md"}           "Starting from docs/exploration.md. The LLM now reads it."
    {:kind :starting-empty :document :spec}                      "Starting from an empty spec."
    {:kind :rejected :ids [12 14]}                               "Rejected #12 and #14."
    {:kind :accepted :ids [3 2]}                                 "Accepted #2 and #3."
    {:kind :skipped :ids [1 2 3]}                                "Skipped #1, #2 and #3: it overlaps one accepted with it."
    {:kind :not-answered :id 9 :reason :unknown}                 "There is no suggestion #9."
    {:kind :not-answered :id 9 :reason :accepted}                "#9 is accepted already."
    {:kind :not-answered :id 9 :reason :discussed}               "#9 is discussed already."
    {:kind :not-answered :id 9 :reason :dismissed}               "#9 is dismissed already."
    {:kind :not-answered :id 9 :reason :blind-spot}              "#9 is a blind spot. Type dismiss 9 or talk 9."
    {:kind :closed :path "docs/spec.md" :for :accepted}          "Open docs/spec.md to accept a suggestion."
    {:kind :closed :path "docs/spec.md" :for :dismissed}         "Open docs/spec.md to dismiss a blind spot."
    {:kind :closed :path "docs/spec.md" :for :talk}              "Open docs/spec.md to go on."
    {:kind :exit-waits}                                          "A message of yours was waiting, so the session stays open. Run Exit assistant again to close it."
    {:kind :not-answered :id 9 :reason :stale :by :developer}    "#9 is stale: your edit changed this text."
    {:kind :not-answered :id 9 :reason :stale :by :disk}         "#9 is stale: the file changed on disk."
    {:kind :not-answered :id 9 :reason :stale :by [7]}           "#9 is stale: accepting #7 changed this text."
    {:kind :not-answered :id 9 :reason :conflicting :with 8}     "#9 conflicts with #8. Answer that one first."
    {:kind :not-answered :id 9 :reason :unplaced}                "#9 could not be placed."
    {:kind :unplaced :section "Assumptions" :find "My notes" :reason :not-found :count 2}
    "Could not place a suggestion for Assumptions: \"My notes\" occurs 2 times."
    {:kind :unplaced :section "Nowhere" :reason :no-section :count 0}
    "Could not place a suggestion: there is no section Nowhere."
    {:kind :unplaced :path "src/app/nowhere.clj" :find "(inc x)" :reason :no-file :count 0}
    "Could not place a point: src/app/nowhere.clj is not one of the files the review saw."
    {:kind :pending :ids []}                                     "Nothing is pending."
    {:kind :pending :ids [3 5]}                                  "Pending: #3 and #5."
    {:kind :files :paths []}                                     "The LLM reads no files. Type read and a path to add one."
    {:kind :files :paths ["a.md" "b.md"]}                        "The LLM reads a.md and b.md."
    {:kind :reads :path "notes/idea.md"}                         "The LLM now reads notes/idea.md."
    {:kind :callers-next}                                        "The LLM gets the callers of the code you ask about with your next message."
    {:kind :no-file :path "notes/idee.md"}                       "No file notes/idee.md in the project."
    {:kind :closed :path "docs/e.md" :for :talk}                 "Open docs/e.md to go on."
    {:kind :error :message "The service is busy."}               "The service is busy."
    {:kind :unusable :call 4 :recipe :talk}
    "The reply could not be used, so it is left out of our chat. Try again."
    {:kind :unusable :call 4 :recipe :exit-check}
    "The check before you go could not be used, so the exit goes on without it."
    {:kind :unusable :call 4 :recipe :review}
    "The reply could not be used. Run it again."
    {:kind :exit-question :pending 3 :new 2}
    "3 suggestions are pending, 2 of them new from our chat. Type discard to reject them and exit, or answer them first."
    {:kind :exit-question :pending 1 :new 0}
    "1 suggestion is pending. Type discard to reject it and exit, or answer it first."))

(deftest what-next-says-what-the-plan-says
  (let [next-step {:number 2 :name "Load settings" :why "Left."}]
    (are [facts words] (= words (notes/text (assoc facts :kind :what-next)))
      {:next next-step :text "Step 1 looks done."}       "Step 1 looks done. Next: step 2, Load settings. Left."
      {:done-already 1 :next next-step :text "Done."}    "Done. Step 1 is marked done already. Next: step 2, Load settings. Left."
      {:not-current 2 :next next-step :text "Ok."}
      "Ok. Step 2 is not the current step, so it is not marked done. Next: step 2, Load settings. Left."
      {:not-in-plan [9 7] :left [1 2] :text "Hm."}       "Hm. The plan has no step 9 or 7. Steps 1 and 2 are not done yet."
      {:left [1 2] :text "All done."}                    "All done. Steps 1 and 2 are not done yet."
      {:all-done? true :text "All done."}                "All done. Every step of the plan is done.")))

(deftest every-kind-has-words
  (doseq [kind [:privacy :opening :no-review :none-stale :request :no-request :not-connected
                :stopped :forgets :reads-already :not-reading]]
    (is (string? (notes/text {:kind kind :path "a.md"})) (str kind))))

(deftest how-a-note-reads
  (are [kind tone] (= tone (notes/tone {:kind kind}))
    :error        :error
    :closed       :error
    :not-answered :problem
    :unusable     :problem
    :no-file      :problem
    :accepted     :info
    :privacy      :info))

(deftest a-review-says-what-it-checks-against
  (is (= "Reviewing merge-settings in src/a.clj against common bugs: inputs not handled, off by one, laziness, side effects in swap!, equality, exceptions, resources and shared state."
         (notes/text {:kind :reviewing :lens :bugs :name "merge-settings" :path "src/a.clj"})))
  (is (str/starts-with? (notes/text {:kind :reviewing :lens :principles :path "src/a.clj"})
                        "Reviewing src/a.clj against the Clojure principles: simplicity, ")))

