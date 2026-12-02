(ns bare-edit.assistant.notes
  "The notes the editor writes in the assistant pane, as data, and their words.
  A note is a fact of the session: what happened, as a map with a `:kind` and the values
  it names, such as `{:kind :accepted :ids [12]}`. Its words are made when it is shown,
  by [[text]], so the facts keep their meaning and the wording can change without them."
  (:require [bare-edit.assistant.lenses :as lenses]
            [bare-edit.assistant.principles :as principles]
            [bare-edit.assistant.threads :as threads]
            [bare-edit.documents :as documents]
            [bare-edit.plan :as plan]
            [bare-edit.words :as words]
            [clojure.string :as str]))

(defn- ids-text
  "The suggestion ids `ids` as words, in number order, such as `#12 and #14`."
  [ids]
  (words/series (map #(str "#" %) (sort ids)) "and"))

(defn- paths-text
  "The paths `paths` as words, such as `a.md`, or `a.md and b.md`."
  [paths]
  (words/series paths "and"))

(defn- stale-text
  "Why a suggestion is stale, from `by`, the maker of the change that touched it."
  [by]
  (case by
    :developer "your edit changed this text."
    :disk      "the file changed on disk."
    (str "accepting " (ids-text by) " changed this text.")))

(defn- not-answered-text
  "Why the suggestion `id` could not take an answer, from its `reason` and `note`."
  [{:keys [id reason by with]}]
  (let [tag (str "#" id)]
    (case reason
      :unknown     (str "There is no suggestion " tag ".")
      :accepted    (str tag " is accepted already.")
      :rejected    (str tag " is rejected already.")
      :stale       (str tag " is stale: " (stale-text by))
      :conflicting (str tag " conflicts with #" with ". Answer that one first.")
      :unplaced    (str tag " could not be placed.")
      :point       (str tag " is a point, with no edit to apply. Type advice " id
                        " for help with it, or no " id " to dismiss it."))))

(defn text
  "The words of the note `note`. The kinds and what each holds:

  - `:privacy`, and `:opening`, `:spec-opening`, `:plan-opening` or `:coding-opening`, the notes a session
    starts with
  - `:new-thread`, with the `:name` and `:path` of what the new thread is about, when known
  - `:level`, with the thread's new `:level`, or `:level-end`, with the `:level` it is at
    already, at an end of the levels
  - `:never-send`, a file with the `:path` that matches the `:pattern` of a file never sent
  - `:renamed-away`, a file renamed `:from` one path `:to` another, while it had open
    suggestions
  - `:unknown-lens`, a review asked for with a `:word` that names no lens, and the `:words`
    that do, or `:no-code`, a review asked for where there is no code
  - `:reviewing`, a review of code sent, through the `:lens`, of the var `:name` in the
    file `:path`, of the file, or of the changes since the last commit, in `:changes` files
  - `:no-code-changes`, a review of changes asked for when nothing changed
  - `:no-plan`, What next asked for with no plan at `:path`, and `:spec?`, whether there is
    a spec to start one from, `:no-steps`, a plan at `:path` with no step that can be read,
    `:checking-plan`, What next sent about the plan at `:path`, and `:what-next`, its
    answer: the model's `:text`, and what the plan makes of the rest, see
    [[bare-edit.plan/answer]]: the `:next` step, `:all-done?`, the steps `:left`, and
    what was not proposed, `:not-in-plan`, `:done-already` and `:not-current`
  - `:experiment-never-send`, an experiment refused because it names the file `:name`,
    which matches the never-send `:pattern`
  - `:experiment-defines`, an experiment refused below the Code `:level` because it defines
    `:name`, `:running-experiment` and `:experiment-ran`, with the suggestion `:id` and how it
    ended, its `:status`
  - `:offer-send`, after an evaluation failed, `:nothing-to-send`, and `:sent-result`,
    with the `:form`, `:status`, `:value`, `:err` and `:message` that were sent
  - `:lenses`, the lenses listed, with what the `:lens` asks
  - `:principles`, the design principles listed, as they read at the `:stage`
  - `:continuing`, with the `:path` of the document a session continues
  - `:starting-from`, with the `:path` a new document starts from, or `:starting-empty`,
    with the kind of the new `:document`
  - `:accepted`, `:rejected` and `:skipped`, with the suggestion `:ids`, and `:dismissed`,
    with the `:ids` of points of a review of code answered with no
  - `:not-answered`, with the suggestion `:id` and its `:reason`: `:unknown`, `:accepted`,
    `:rejected`, `:unplaced`, `:stale` with `:by`, `:conflicting` with `:with`, or `:point`,
    a point of a review of code, which has no edit to accept
  - `:no-review` and `:none-stale`, an answer with nothing to answer
  - `:no-changes`, a review of the changes when nothing changed since the last one
  - `:unplaced`, a suggestion that could not be placed, with its `:section`, or in code its
    `:path`, and `:find`, and the `:reason`, `:no-section`, `:no-file`, `:not-at-code` or
    `:not-found`, and
    the `:count` of the problem
  - `:pending`, with the pending `:ids`, and `:files`, with the `:paths` the model reads
  - `:reads`, `:forgets`, `:reads-already`, `:not-reading` and `:no-file`, with a `:path`
  - `:request`, with the `:call` whose request the pane shows under it, or `:no-request`
    when no call has ended yet
  - `:closed`, the document is in no tab, with its `:path` and what it was `:for`,
    `:talk` or `:accept`
  - `:not-connected` and `:stopped`
  - `:exit-question`, with the number of suggestions still `:pending` and how many of
    them are `:new` from the exit check
  - `:problem` and `:error`, with the server's `:message`
  - `:unusable`, the reply of the `:call` of `:recipe` could not be used. Why is the
    reply's `:problem`, which the pane shows under the note"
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
    :plan-opening  "What should be built first? Type to start with the goal, or with the riskiest step."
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
    :no-changes    "Nothing changed since the last review."
    :unplaced      (case reason
                     :no-section (str "Could not place a suggestion: there is no section " section ".")
                     :no-file    (str "Could not place a point: " path " is not one of the files the review saw.")
                     :not-at-code "Could not place a suggestion: an edit comes only at the Code level, and this reply was not."
                     (str "Could not place a suggestion for " (or section path) ": \"" find "\" occurs "
                          (:count note) (if (= 1 (:count note)) " time." " times.")))
    :pending       (if (seq ids) (str "Pending: " (ids-text ids) ".") "Nothing is pending.")
    :files         (if (seq paths)
                     (str "The LLM reads " (paths-text paths) ".")
                     "The LLM reads no files. Type read and a path to add one.")
    :reads         (str "The LLM now reads " path ".")
    :forgets       (str "The LLM no longer reads " path ".")
    :reads-already (str "The LLM reads " path " already.")
    :not-reading   (str "The LLM does not read " path ".")
    :no-file       (str "No file " path " in the project.")
    :request       "The last request, as it was sent:"
    :no-request    "No request was sent yet."
    :closed        (str "Open " path (if (= :accept (:for note)) " to accept a suggestion." " to go on."))
    :not-connected "Not connected to bareedit. Restart it to keep editing."
    :stopped       "Stopped."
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
     :experiment-defines :experiment-never-send)          :problem
    :info))
