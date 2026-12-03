(ns bare-edit.spar.input
  "Reading what the developer types in BareSpar's pane.
  A line is an answer to suggestions, a control of the pane, or talk for the model. The
  editor reads answers and controls itself, with no call to the model, so a \"yes\" always
  means yes. Only a whole line is read that way: anything more is talk.

  Reading has two steps. [[parse]] says what the line says, the same at any moment.
  [[in-context]] says what it means now: a bare yes answers a suggestion only while the
  latest reply's suggestion is pending, and `discard` ends the session only right after
  the question at exit. In any other moment both are talk."
  (:require [clojure.string :as str]))

(defn- ids
  "The suggestion ids written as numbers in `words`.
  Returns `nil` when one of the words is not a number."
  [words]
  (let [digits (map #(re-matches #"\d+" %) words)]
    (when (every? some? digits)
      (mapv #?(:clj #(Long/parseLong %) :cljs #(js/parseInt % 10)) digits))))

(defn- path?
  "Whether `word` looks like a path to a file: one word with a dot or a slash in it."
  [word]
  (boolean (re-find #"[./]" word)))

(defn normalize-path
  "The path `path` as the project's path list writes it.
  It has no spaces around it, no empty parts and no `.` parts, so `./src//a.clj` is
  `src/a.clj`.
  BareEdit's own rule for the paths it lists is the same, and a test of BareEdit's checks
  that the two agree."
  [path]
  (str/join "/" (remove #{"" "."} (str/split (str/trim path) #"/"))))

(def ^:private verdicts
  "The words that answer a suggestion, and what each answer is."
  {"yes" :accepted "y" :accepted "no" :rejected "n" :rejected})

(defn parse
  "What the line `line` says, as data, whatever the moment. Returns one of:

  - `{:answer :accepted :bare true :text t}`, or `:rejected`, for a bare `yes`, `y`, `no`
    or `n`, which [[in-context]] resolves
  - `{:answer :accepted :ids [...]}`, or `:rejected`, for `yes 12 14` or `no 3`
  - `{:answer :accepted :which :latest}`, or `:rejected`, for `yes all` and `no all`,
    which answer the points of the latest review or exit check
  - `{:answer :rejected :which :stale}` for `no stale`
  - `{:discard true :text t}` for `discard`, which [[in-context]] resolves
  - `{:control :pending}`, `{:control :request}`, `{:control :files}` or
    `{:control :principles}`
  - `{:control :more :levels true}`, or `:less`, `:new` or `:send`, which [[in-context]]
    resolves
  - `{:control :review :scope s :lens w :levels true}` for `review`, then `file` or
    `changes` as the scope `s`, `:file` or `:changes`, then a word `w` that names a lens,
    each optional
  - `{:control :advice :id n :levels true}` for `advice` and one number
  - `{:control :lenses :lens w :levels true}` for `lenses`, then a word `w` that names a
    lens, optional
  - `{:control :read :path p}` or `{:control :forget :path p}` for `read` or `forget`
    followed by one path
  - `{:talk t}` for anything else
  - `nil` for an empty line

  Answers and controls ignore case and the white space around words. `t` is the line,
  trimmed."
  [line]
  (let [text (str/trim line)
        words (str/split (str/lower-case text) #"\s+")
        [w & more] words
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

      (and (#{"yes" "no"} w) (seq more) (ids more))
      {:answer verdict :ids (ids more)}

      (= words ["discard"])
      {:discard true :text text}

      (and (empty? more) (#{"pending" "request" "files" "principles"} w))
      {:control (keyword w)}

      (and (empty? more) (#{"more" "less" "new" "send"} w))
      {:control (keyword w) :levels true :text text}

      (and (= w "review") (<= (count more) 2)
           (or (empty? more) (not (#{"file" "changes"} (second more)))))
      (let [[scope lens] (if (#{"file" "changes"} (first more))
                           [(keyword (first more)) (second more)]
                           [nil (first more)])]
        {:control :review :scope scope :lens lens :levels true :text text})

      (and (= w "lenses") (<= (count more) 1))
      {:control :lenses :lens (first more) :levels true :text text}

      (and (= w "advice") (= 1 (count more)) (ids more))
      {:control :advice :id (first (ids more)) :levels true :text text}

      (and (#{"read" "forget"} w) (= 1 (count more)) (path? path))
      {:control (keyword w) :path (normalize-path path)}

      :else {:talk text})))

(defn in-context
  "What the parsed line `parsed` means at a moment, given what the moment allows.
  `:latest` is the id of the latest reply's suggestion while it is pending, or `nil`.
  `:exit-question?` is true while the question at exit is the latest thing in the pane.
  `:levels?` is true in an assistant whose chat climbs levels, where `more`, `less` and
  `new` are controls. Elsewhere they are talk. A
  bare answer becomes an answer for `:latest`, which keeps the typed word as `:said`:
  it answers the latest reply, so it also goes to the model as the next turn. `discard`
  becomes an answer that rejects every pending suggestion and ends the session. When the
  moment does not allow them, both are talk. Anything else is unchanged."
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
  "What the line `line` means at the moment described by `moment`.
  Composes [[parse]] and [[in-context]]."
  [line moment]
  (some-> (parse line) (in-context moment)))
