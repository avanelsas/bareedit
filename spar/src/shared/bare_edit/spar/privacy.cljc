(ns bare-edit.spar.privacy
  "Which files are never sent to the model, as a pure function of the settings.
  The settings name globs, such as `.env` or `*.pem`, under `:never-send`, each matched
  against a file's whole name, ignoring case."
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
  The names are the strings in the code, read as paths. It is `nil` when there is none."
  [code patterns]
  (first (for [[_ s] (re-seq #"\"((?:[^\"\\]|\\.)*)\"" (str code))
               :let [pattern (never-send patterns s)]
               :when pattern]
           [(file-name s) pattern])))
