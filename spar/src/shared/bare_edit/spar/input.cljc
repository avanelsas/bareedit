(ns bare-edit.spar.input
  "Reading what the developer types in BareSpar's pane.
  A whole line is an answer to suggestions, a control of the pane, or talk for the model.
  Answers and controls are read here, never by the model, so a \"yes\" always means yes.
  [[parse]] says what a line says, and [[in-context]] what it means at the moment."
  (:require [clojure.string :as str]))

(defn- ids
  "The numbers written in `text`, or `nil` when there are none or something else is there.
  A number may have a `#` before it, commas may separate them, and a mark may end the last."
  [text]
  (let [listed (str/replace (str text) #"[\s.,:;]+$" "")
        numbers (for [word (str/split listed #"[\s,]+")]
                  (some-> (re-matches #"#?(\d+)" word) second parse-long))]
    (when (every? some? numbers)
      (vec numbers))))

(defn- talk-about
  "The control that the line `text` gives, such as `talk 4` or `talk 4: use a lock`, or `nil`.
  What follows the first colon is the `:reply`, when there is something."
  [text]
  (let [[_ command reply] (re-matches #"([^:]*):?\s*([\s\S]*)" text)
        [w args] (str/split (str/lower-case command) #"\s+" 2)
        [id & others] (ids args)]
    (when (and (= w "talk") id (empty? others))
      (cond-> {:control :talk-about :id id :text text}
        (seq reply) (assoc :reply reply)))))

(defn- path?
  "Whether `word` looks like a path to a file: one word with a dot or a slash in it."
  [word]
  (boolean (re-find #"[./]" word)))

(defn normalize-path
  "The path `path` as the project's path list writes it, so `./src//a.clj` is `src/a.clj`."
  [path]
  (str/join "/" (remove #{"" "."} (str/split (str/trim path) #"/"))))

(def ^:private verdicts
  {"yes" :accepted "y" :accepted "no" :rejected "n" :rejected})

(defn parse
  "What the line `line` says, as data, whatever the moment, or `nil` for an empty line.
  It is an answer, `{:answer :accepted}` or `:rejected` with the `:ids`, `:which` or
  `:bare` it answers, and `:only` when only blind spots may take it, a `{:control k}` of
  the pane, `{:discard true}`, or `{:talk t}`, with `t` the trimmed line. The control
  `:talk-about` has the trimmed line as `:text`, and the developer's answer as `:reply`,
  when there is one. A result with
  `:bare`, `:discard` or `:levels` waits for [[in-context]]. Answers and controls ignore case and the white space around words."
  [line]
  (let [text (str/trim line)
        words (str/split (str/lower-case text) #"\s+")
        [w & more] words
        numbers (ids (second (str/split text #"\s+" 2)))
        verdict (verdicts w)
        path (second (str/split text #"\s+"))]
    (cond
      (str/blank? text) nil

      (and verdict (empty? more))
      {:answer verdict :bare true :text text}

      (and (#{"yes" "no"} w) (= more ["all"]))
      {:answer verdict :which :latest}

      (and (= w "no") (= more ["stale"]))
      {:answer :rejected :which :stale}

      (and (#{"yes" "no"} w) numbers)
      {:answer verdict :ids numbers}

      (and (= w "dismiss") (= more ["all"]))
      {:answer :accepted :which :blind-spots}

      (and (= w "dismiss") numbers)
      {:answer :accepted :ids numbers :only :blind-spots}

      (= words ["discard"])
      {:discard true :text text}

      (and (empty? more) (#{"pending" "request" "files" "principles"} w))
      {:control (keyword w)}

      (and (empty? more) (#{"more" "less" "new" "send" "callers"} w))
      {:control (keyword w) :levels true :text text}

      (and (= w "review") (<= (count more) 2)
           (or (empty? more) (not (#{"file" "changes"} (second more)))))
      (let [[scope lens] (if (#{"file" "changes"} (first more))
                           [(keyword (first more)) (second more)]
                           [nil (first more)])]
        {:control :review :scope scope :lens lens :levels true :text text})

      (and (= w "lenses") (<= (count more) 1))
      {:control :lenses :lens (first more) :levels true :text text}

      (and (= w "advice") (= 1 (count numbers)))
      {:control :advice :id (first numbers) :levels true :text text}

      (and (#{"read" "forget"} w) (= 1 (count more)) (path? path))
      {:control (keyword w) :path (normalize-path path)}

      :else (or (talk-about text) {:talk text}))))

(defn in-context
  "What the parsed line `parsed` means at a moment, or talk when the moment does not allow it.
  The moment is `:latest`, the id of the latest reply's pending suggestion,
  `:exit-question?`, whether the question at exit is the latest thing in the pane, and
  `:levels?`, whether the chat climbs levels. A bare answer answers `:latest`, and keeps
  the typed word as `:said`. `discard` rejects every pending suggestion and exits."
  [parsed {:keys [latest exit-question? levels?]}]
  (cond
    (:levels parsed)  (if levels?
                        (dissoc parsed :levels :text)
                        {:talk (:text parsed)})
    (:bare parsed)    (if latest
                        {:answer (:answer parsed) :ids [latest] :said (:text parsed)}
                        {:talk (:text parsed)})
    (:discard parsed) (if exit-question?
                        {:answer :rejected :which :pending :exit true}
                        {:talk (:text parsed)})
    :else parsed))

(defn interpret
  "What the line `line` means at the moment `moment`, see [[parse]] and [[in-context]]."
  [line moment]
  (some-> (parse line) (in-context moment)))
