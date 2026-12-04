(ns bare-edit.spar.plan
  "The steps of a plan, read from its Markdown as values, and how a step is written.
  A step is one list item of the Steps section, its number and name in bold and its
  status in brackets, with lines under it. A step written another way is not one."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(def steps-heading
  "The heading of the plan's section that holds the steps."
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
  (re-pattern (str "^- \\*\\*(\\d+)\\.\\s+(.+?)\\*\\*\\s*\\(("
                   (str/join "|" (map name statuses))
                   ")\\)\\s*$")))

(defn steps
  "The steps of the plan whose text is `text`, in order, each `{:number :name :status :text}`."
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
  It is `{:find :text}`, the step's first line as it is and as it becomes."
  [step status]
  {:find (first (str/split-lines (:text step)))
   :text (step-text (assoc (select-keys step [:number :name]) :status status :lines []))})

(defn answer
  "What the answer `answer` to What next means for the plan text `text`, as values.
  `answer` is `{:done :next}`, each `{:step}` or `nil`. Returns `{:propose :facts}`: the
  current step to mark done, or `nil`, and the facts of a note, among them `:next`,
  `:all-done?`, `:left`, `:not-in-plan`, `:done-already` and `:not-current`."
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
