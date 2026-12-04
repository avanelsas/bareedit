(ns bare-edit.folders
  "Folders of a project named by entries, as plain data and pure functions.
  An entry is a string, such as `\"drafts\"` or `\"./resources/public/js\"`, which becomes a
  rule, see [[rule]], and a folder is matched against rules, see [[matches?]]."
  (:require [clojure.string :as str]))

(def always-skipped
  "The folder entries whose files are never listed, wherever they are in a project."
  [".git" "node_modules" "target" ".cpcache" ".shadow-cljs"
   ".clj-kondo/.cache" ".lsp/.cache" ".calva/output-window"])

(defn rule
  "The rule that the folder entry `entry` stands for, or `nil` when it names no folder.
  An entry that starts with `./` is `{:from-root path}`, and any other is `{:anywhere path}`.
  An entry that is not a string, starts with `/` or holds a `..` part names no folder."
  [entry]
  (when (and (string? entry) (not (str/starts-with? entry "/")))
    (let [parts (remove #(or (str/blank? %) (= "." %)) (str/split entry #"/"))]
      (when (and (seq parts) (not-any? #{".."} parts))
        (if (str/starts-with? entry "./")
          {:from-root (str/join "/" parts)}
          {:anywhere (str/join "/" parts)})))))

(defn rules
  "The rules of the folder entries `entries`, see [[rule]], leaving out those that name no folder."
  [entries]
  (vec (distinct (keep rule entries))))

(def skipped
  "The rules of [[always-skipped]]."
  (rules always-skipped))

(defn matches?
  "Whether the folder at the project-relative path `rel` is one that `rules` name.
  `{:from-root path}` matches `rel` itself, and `{:anywhere path}` matches `rel` or the
  whole folders at its end."
  [rules rel]
  (boolean (some (fn [{:keys [from-root anywhere]}]
                   (if from-root
                     (= from-root rel)
                     (or (= anywhere rel) (str/ends-with? rel (str "/" anywhere)))))
                 rules)))
