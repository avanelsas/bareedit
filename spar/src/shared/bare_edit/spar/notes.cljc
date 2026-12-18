(ns bare-edit.spar.notes
  "The notes BareSpar writes in its pane, as data, and their words.
  A note is a fact of the session: what happened, as a map with a `:kind` and the values
  it names, such as `{:kind :accepted :ids [12]}`. Its words are made when it is shown,
  by [[text]], so the facts keep their meaning and the wording can change without them."
  (:require [bare-edit.spar.documents :as documents]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.plan :as plan]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.threads :as threads]
            [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(defn- ids-text
  "The suggestion ids `ids` as words, in number order, such as `#12 and #14`."
  [ids]
  (words/series (map #(str "#" %) (sort ids)) "and"))

(defn- paths-text
  [paths]
  (words/series paths "and"))

(defn- stale-text
  "Why a suggestion is stale, from `by`, the maker of the change that touched it."
  [by]
  (case by
    :developer "your edit changed this text."
    :blind-spots "adding the Blind spots section changed this text."
    :disk      "the file changed on disk."
    (str "accepting " (ids-text by) " changed this text.")))

(defn- not-answered-text
  "Why the suggestion `id` could not take an answer, from its `reason`."
  [{:keys [id reason by with]}]
  (let [tag (str "#" id)]
    (case reason
      :unknown     (str "There is no suggestion " tag ".")
      :accepted    (str tag " is accepted already.")
      :rejected    (str tag " is rejected already.")
      :discussed   (str tag " is discussed already.")
      :dismissed   (str tag " is dismissed already.")
      :stale       (str tag " is stale: " (stale-text by))
      :conflicting (str tag " conflicts with #" with ". Answer that one first.")
      :unplaced    (str tag " could not be placed.")
      :blind-spot  (str tag " is a blind spot. Type dismiss " id " or talk " id ".")
      :not-blind-spot (str tag " is not a blind spot. Answer it with yes or no.")
      :not-point   (str tag " is not a point of a review, so there is no advice on it. Answer it with yes or no.")
      :point       (str tag " is a point, with no edit to apply. Type advice " id
                        " for help with it, or no " id " to dismiss it."))))

(defn text
  "The words of the note `note`, a map of its `:kind` and the values that kind names."
  [{:keys [kind ids path paths message section find reason document level pattern from to] :as note}]
  (case kind
    :privacy       "What you ask about, the chat and the files you point to are sent to the model's API."
    :coding-opening "Ask how to write something, or run Review this or What next. The selection, or else the form at the cursor, is what you ask about. Type more or less to change how specific the answers are."
    :new-thread    (let [about (threads/about-text note)]
                     (str "New question" (when about (str " about " about)) ", at Direction."))
    :level         (let [{:keys [title allows]} (threads/level-info level)]
                     (str "Now at " title ": " allows "."))
    :level-end     (str "Already at " (:title (threads/level-info level)) ".")
    :never-send    (str path " is never sent: it matches " pattern ".")
    :unknown-lens  (str "There is no lens " (:word note) ". Type review alone, or review and one of: "
                        (str/join ", " (:words note)) ".")
    :reviewing     (let [l (lenses/lens (:lens note))]
                     (str "Reviewing " (if-let [n (:changes note)]
                                         (str "the changes since the last commit, in " n (if (= 1 n) " file" " files"))
                                         (threads/about-text note))
                          " against " (:against l) ": "
                          (lenses/names-text l) "."))
    :lenses        "The lenses a review can look through:"
    :principles    (str "The design principles of Clojure, and what to watch for in "
                        (get principles/stage-words (:stage note)) ":")
    :no-code-changes "Nothing changed since the last commit, so there is nothing to review."
    :no-plan       (if (:spec? note)
                     (str "There is no plan at " path ". Run Start plan assistant on the spec to make one.")
                     (str "There is no plan at " path ". Write a spec first, with Start spec assistant."))
    :no-steps      (str path " has no step What next can read. A step is a list item such as "
                        (plan/step-text (assoc plan/example-step :lines [])) ".")
    :checking-plan (str "Checking " path " against the code.")
    :what-next     (let [{:keys [number why] step-name :name} (:next note)
                         {:keys [not-in-plan done-already not-current left]} note]
                     (str/join " " (remove str/blank?
                                           [(str/trim (str (:text note)))
                                            (when done-already
                                              (str "Step " done-already " is marked done already."))
                                            (when not-current
                                              (str "Step " not-current " is not the current step, so it is not marked done."))
                                            (when (seq not-in-plan)
                                              (str "The plan has no step " (words/series not-in-plan "or") "."))
                                            (cond
                                              (:next note)      (str "Next: step " number ", " step-name ". " why)
                                              (:all-done? note) "Every step of the plan is done."
                                              (seq left)        (str (if (= 1 (count left)) "Step " "Steps ")
                                                                     (words/series left "and")
                                                                     (if (= 1 (count left)) " is" " are")
                                                                     " not done yet."))])))
    :offer-send    "Evaluation failed. Type send to share it with the assistant."
    :edit-below-code "An edit was refused: it waits for Code."
    :experiment-defines (str "An experiment was refused: it defines " (:name note) ", which waits for Code.")
    :experiment-never-send (str "An experiment was refused: it names " (:name note)
                                ", which is never sent, since it matches " (:pattern note) ".")
    :running-experiment (str "Running #" (:id note) " in a scratch namespace.")
    :experiment-ran (str "#" (:id note) (if (= :ok (:status note)) " ran. " " ended with an error. ")
                         "Its result goes with your next message.")
    :nothing-to-send "There is no evaluation to send yet. Evaluate a form first."
    :sent-result   (str "Sent to the assistant: " (:form note) " → "
                        (if (= :error (:status note))
                          (str/trim (str (or (:message note) "error") " " (:err note)))
                          (:value note)))
    :no-code       "There is no code here to review. Put the cursor in a form, select some code, or type review file."
    :renamed-away  (str from " is now " to ". Its open suggestions stay with the old name: answer them with no.")
    :opening       "What do you want to explore? If you don't know yet, say so, or run Suggest next step."
    :spec-opening  "What are we specifying? Type to start with the purpose."
    :plan-opening  "Which building block comes first? Type to start, or ask what the building blocks are."
    :continuing    (str "Continuing " path ".")
    :starting-from (str "Starting from " path ". The LLM now reads it.")
    :starting-empty (str "Starting from an empty "
                         (str/lower-case (get-in documents/kinds [document :title])) ".")
    :accepted      (str "Accepted " (ids-text ids) ".")
    :rejected      (str "Rejected " (ids-text ids) ".")
    :dismissed     (str "Dismissed " (ids-text ids) ".")
    :skipped       (str "Skipped " (ids-text ids) ": it overlaps one accepted with it.")
    :not-answered  (not-answered-text note)
    :no-review     "There is no review or exit check to answer."
    :none-stale    "No suggestion is stale."
    :no-blind-spots "No blind spot is open."
    :blind-spots-open (let [n (count ids)
                            are (if (= 1 n) " is" " are")]
                        (if-let [more (:more note)]
                          (str (ids-text ids) are " still open, so this looks for " more " more.")
                          (str (ids-text ids) are " still open. Answer them first: dismiss all, "
                               "dismiss and numbers, or talk and a number.")))
    :blind-spots-none (str "No blind spots left that seem worth naming."
                           (when-let [t (not-empty (str/trim (str (:text note))))] (str " " t)))
    :no-changes    "Nothing changed since the last review."
    :unplaced      (case reason
                     :no-section (str "Could not place a suggestion: there is no section " section ".")
                     :no-file    (str "Could not place a point: " path " is not one of the files the review saw.")
                     (str "Could not place a suggestion for " (or section path) ": \"" find "\" occurs "
                          (:count note) (if (= 1 (:count note)) " time." " times.")))
    :pending       (if (seq ids) (str "Pending: " (ids-text ids) ".") "Nothing is pending.")
    :files         (if (seq paths)
                     (str "The LLM reads " (paths-text paths) ".")
                     "The LLM reads no files. Type read and a path to add one.")
    :reads         (str "The LLM now reads " path ".")
    :callers-next  "The LLM gets the callers of the code you ask about with your next message."
    :forgets       (str "The LLM no longer reads " path ".")
    :reads-already (str "The LLM reads " path " already.")
    :not-reading   (str "The LLM does not read " path ".")
    :no-file       (str "No file " path " in the project.")
    :request       "The last request, as it was sent:"
    :no-request    "No request was sent yet."
    :closed        (str "Open " path (case (:for note)
                                           :accepted  " to accept a suggestion."
                                           :dismissed " to dismiss a blind spot."
                                           " to go on."))
    :not-connected "Not connected to bareedit. Restart it to keep editing."
    :stopped       "Stopped."
    :exit-waits    "A message of yours was waiting, so the session stays open. Run Exit assistant again to close it."
    :exit-question (let [{n :pending k :new} note]
                     (str n (if (= 1 n) " suggestion is" " suggestions are") " pending"
                          (when (pos? k) (str ", " k " of them new from our chat"))
                          ". Type discard to reject " (if (= 1 n) "it" "them")
                          " and exit, or answer " (if (= 1 n) "it" "them") " first."))
    (:problem :error) message
    :unusable      (case (:recipe note)
                     :talk       "The reply could not be used, so it is left out of our chat. Try again."
                     :exit-check "The check before you go could not be used, so the exit goes on without it."
                     "The reply could not be used. Run it again.")))

(defn tone
  "How the note `note` reads: `:error`, `:problem` or `:info`.
  An error is something that failed, a problem is something that did not apply."
  [{:keys [kind]}]
  (case kind
    (:error :closed :not-connected)                       :error
    (:problem :unusable :not-answered :unplaced :skipped :no-file
     :not-reading :never-send :renamed-away
     :edit-below-code :experiment-defines :experiment-never-send) :problem
    :info))
