(ns bare-edit.assistant.threads
  "The threads of a coding session and their levels, as pure functions of the session.
  A thread is a run of chat turns about one scope. Its level says how specific an answer
  may be, from Direction to Code, and the developer moves it. Threads and level changes
  are facts of the session, `:threads` and `:levels`. The current thread, and the level of
  each, are computed from them.

  A thread is identified by what it is about, not by where it is: the file and the var its
  scope's form defines. Only a scope that names no var is compared by its range, by
  position, without mapping it through the edits made since. Such a scope is rare, a
  selection outside any `def`, and the pane marks every new thread."
  (:require [clojure.string :as str]))

(def levels
  "The levels, from the least specific to the most, each with its name and what it allows.
  The prompt lists them from here, see [[levels-text]], and the pane says the same words
  when the developer moves to one, so the model and the developer read one definition."
  [{:level :direction :title "Direction"
    :allows "questions, what to consider, which principle is at stake. No structure, no data shapes, no function names"}
   {:level :data :title "Data"
    :allows "example values in EDN: what goes in, what comes out, what is invalid. No functions"}
   {:level :shape :title "Shape"
    :allows "the steps in prose, which functions in which namespace, their names, signatures and docstrings. No function bodies"}
   {:level :code :title "Code"
    :allows "the solution"}])

(defn levels-text
  "The levels, described for a prompt, one line each.
  Each line is a list item: the level's title, then what it allows."
  []
  (str/join "\n" (for [{:keys [title allows]} levels] (str "- " title ": " allows "."))))

(defn level-info
  "The entry of [[levels]] for the level `level`."
  [level]
  (first (filter #(= level (:level %)) levels)))

(defn moved
  "The level one step from `level` in the direction `step`, `:more` or `:less`, or `nil`.
  It is `nil` past either end."
  [level step]
  (let [order (mapv :level levels)
        i (+ (.indexOf order level) (if (= :more step) 1 -1))]
    (get order i)))

(defn defined-name
  "The name the form `text` defines, when it is a `def` form such as `defn`, or `nil`."
  [text]
  (some->> (re-find #"^\(\s*def[\w-]*!?\s+(?:\^\S+\s+)*([^\s()\[\]{}\"]+)" (str text))
           second))

(defn current
  "The current thread of the session `a`, the latest one, or `nil`."
  [a]
  (peek (:threads a)))

(defn level
  "The level of the thread `thread-id` in the session `a`: its latest change, or `:direction`."
  [a thread-id]
  (or (:level (last (filter #(= thread-id (:thread %)) (:levels a))))
      :direction))

(defn same?
  "Whether the scope `scope` is about what the scope `thread-scope` is about.
  Two scopes that name a var are the same when they name the same var in the same file.
  Two that name none are the same when their file is and their ranges overlap. A scope
  that names a var is never the same as one that names none."
  [thread-scope scope]
  (and (= (:path thread-scope) (:path scope))
       (= (some? (:name thread-scope)) (some? (:name scope)))
       (if (:name scope)
         (= (:name thread-scope) (:name scope))
         (and (<= (:from thread-scope) (:to scope))
              (<= (:from scope) (:to thread-scope))))))

(defn about-text
  "What the scope `scope` is about, in words: its name and file, its file, or nothing."
  [{:keys [name path]}]
  (cond
    (and name path) (str name " in " path)
    path            path
    :else           nil))

(defn lines-text
  "The lines `from` to `to` of a scope, as the words a prompt shows, such as `12-30` or `12`.
  It is only for showing: a program keeps the lines as numbers."
  [from to]
  (if (= from to) (str from) (str from "-" to)))

(defn blank-scope?
  "Whether the scope `scope` holds no code, such as a place between forms."
  [scope]
  (str/blank? (:text scope)))
