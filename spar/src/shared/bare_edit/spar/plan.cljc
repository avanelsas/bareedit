(ns bare-edit.spar.plan
  "The steps of a plan, read from its Markdown as values, and how a step is written.
  A plan's Steps section holds one list item for each step: its number and name in bold,
  its status in brackets, then lines under it that say what it delivers, what it covers,
  how to check it, and its unknowns. The statuses and an example step are data here, and
  the reader, the template and the prompts are all made from them, so they cannot drift
  apart. A step written another way is not a step, and the reader leaves it out."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(def steps-heading
  "The heading of the plan's section that holds the steps, as the plan's template names it."
  "Steps")

(def statuses
  "The statuses a step can have, in the order a step goes through them."
  [:open :doing :done])

(def example-step
  "A step as a value, the one the prompts show the model, see [[step-text]]."
  {:number 2
   :name   "Save a document"
   :status :open
   :lines  ["Delivers: a document written to disk, with conflict detection."
            "Covers: Acceptance 2 and 3."
            "Check: save, change the file outside, save again, and see the conflict."
            "Unknowns: how a disk change during a save shows."]})

(defn statuses-text
  "The statuses a step can have, as words, such as `open, doing or done`."
  []
  (words/series (map name statuses) "or"))

(defn step-text
  "The Markdown of the step `step`, `{:number :name :status :lines}`.
  Its first line is the list item, and each of its `:lines` follows, indented."
  [{:keys [number status lines] step-name :name}]
  (str/join "\n" (cons (str "- **" number ". " step-name "** (" (name status) ")")
                       (map #(str "  " %) lines))))

(def ^:private step-line
  "A step's first line, such as `- **2. Save a document** (open)`, made from [[statuses]]."
  (re-pattern (str "^- \\*\\*(\\d+)\\.\\s+(.+?)\\*\\*\\s*\\(("
                   (str/join "|" (map name statuses))
                   ")\\)\\s*$")))

(defn steps
  "The steps of the plan whose text is `text`, in order, each a value.
  Each is `{:number :name :status :text}`: its number, its name, its status as a keyword,
  one of [[statuses]], and its whole text, its first line and the lines under it. A plan
  with no Steps section has none."
  [text]
  (if-let [[from to] (anchors/section-range (str text) steps-heading)]
    (let [lines (vec (str/split-lines (subs text from to)))
          starts (keep-indexed (fn [i l] (when (re-matches step-line l) i)) lines)]
      (vec (for [[a b] (partition 2 1 (concat starts [(count lines)]))
                 :let [[_ n nm st] (re-matches step-line (nth lines a))]]
             {:number (parse-long n)
              :name   nm
              :status (keyword st)
              :text   (str/trimr (str/join "\n" (subvec lines a b)))})))
    []))

(defn current-step
  "The step of the plan text `text` that is being worked on, or `nil` when there is none.
  It is the first step `:doing`, else the first `:open` one."
  [text]
  (let [ss (steps text)]
    (or (first (filter #(= :doing (:status %)) ss))
        (first (filter #(= :open (:status %)) ss)))))

(defn step-numbered
  "The step numbered `number` of the plan text `text`, or `nil` when there is none."
  [text number]
  (first (filter #(= number (:number %)) (steps text))))

(defn status-edit
  "The edit that gives the step `step`, as [[steps]] reads it, the status `status`.
  It is `{:find :text}`: the step's first line as it is, and that line written again by
  [[step-text]] with the new status, so the edit names the step it changes."
  [step status]
  {:find (first (str/split-lines (:text step)))
   :text (step-text (assoc (select-keys step [:number :name]) :status status :lines []))})

(defn answer
  "What the answer `answer` to What next means for the plan text `text`, as values.
  `answer` is `{:done :next}`, each `{:step}` or `nil`. The model judges only whether the
  current step, see [[current-step]], is done: a done step is proposed when it is that
  step. Returns `{:propose :facts}`: the step to mark done, or `nil`, and what the plan
  says of the answer, as a note holds them:

  - `:next`, the next step `{:number :name :why}`, when the plan has it and a step is left
  - `:all-done?`, when every step is done, counting the proposed one
  - `:left`, the numbers of the steps not done, when the model named no next step the
    plan has
  - `:not-in-plan`, the numbers the model named that the plan has no step for
  - `:done-already`, the number of a step proposed that is marked done
  - `:not-current`, the number of a step proposed that is not the current one"
  [text {:keys [done] next-step :next}]
  (let [ss (steps text)
        numbered (fn [n] (when n (first (filter #(= n (:number %)) ss))))
        finished (numbered (:step done))
        upcoming (numbered (:step next-step))
        propose (when (and finished (= finished (current-step text))) finished)
        left (vec (for [s ss :when (and (not= :done (:status s)) (not= s propose))] (:number s)))
        missing (cond-> []
                  (and (:step done) (nil? finished))      (conj (:step done))
                  (and (:step next-step) (nil? upcoming)) (conj (:step next-step)))]
    {:propose propose
     :facts (cond-> {}
              (and upcoming (seq left))   (assoc :next {:number (:number upcoming) :name (:name upcoming)
                                                        :why (:why next-step)})
              (empty? left)               (assoc :all-done? true)
              (and (nil? upcoming) (seq left)) (assoc :left left)
              (seq missing)               (assoc :not-in-plan (vec (distinct missing)))
              (= :done (:status finished)) (assoc :done-already (:number finished))
              (and finished (not= :done (:status finished)) (nil? propose))
              (assoc :not-current (:number finished)))}))
