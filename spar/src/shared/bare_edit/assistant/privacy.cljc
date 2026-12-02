(ns bare-edit.assistant.privacy
  "Which files are never sent to the model, as a pure function of the settings.
  The settings name patterns, globs such as `.env` or `*.pem`, under `:never-send`. A
  pattern is matched against a file's whole name, not its folders, ignoring case, since a
  file system that ignores case finds `.ENV` as `.env`, and `*` stands for any run of
  characters. Both the browser and the server ask, so a file is refused when it is
  read with `read` and again when a call would send it."
  (:require [clojure.string :as str]))

(defn- glob-regex
  "The regular expression that matches a whole name against the glob `glob`, ignoring case."
  [glob]
  (re-pattern (str "(?i)^"
                   (str/join ".*" (map #(str/replace % #"[.?+^$\[\](){}|\\]" (fn [c] (str "\\" c)))
                                       (str/split glob #"\*" -1)))
                   "$")))

(defn file-name
  "The name of the file at the project path `path`, without its folders."
  [path]
  (last (str/split (str path) #"/")))

(defn never-send
  "The first of the glob `patterns` that the name of the file at `path` matches, or `nil`."
  [patterns path]
  (let [n (file-name path)]
    (first (filter #(re-matches (glob-regex %) n) patterns))))

(defn named-in
  "The first file name in the code `code` that matches a glob of `patterns`, as `[name pattern]`.
  The names are the strings in the code, read as paths, so a name built while the code
  runs is not seen. It is `nil` when there is none. Code whose result goes to the model,
  such as an experiment, could send a file it names."
  [code patterns]
  (first (for [[_ s] (re-seq #"\"((?:[^\"\\]|\\.)*)\"" (str code))
               :let [pattern (never-send patterns s)]
               :when pattern]
           [(file-name s) pattern])))
