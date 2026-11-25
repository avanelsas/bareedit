(ns bare-edit.plan
  "The steps of a plan, read from its Markdown as values, and how a step is written.
  A plan's Steps section holds one list item for each step: its number and name in bold,
  its status in brackets, then lines under it that say what it delivers, what it covers,
  how to check it, and its unknowns. The statuses and an example step are data here, and
  the reader, the template and the prompts are all made from them, so they cannot drift
  apart. A step written another way is not a step, and the reader leaves it out."
  (:require [bare-edit.assistant.anchors :as anchors]
            [bare-edit.words :as words]
            [clojure.string :as str]))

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
  (if-let [[from to] (anchors/section-range (str text) "Steps")]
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
