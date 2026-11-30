(ns bare-edit.folders
  "Folders of a project named by entries, as plain data and pure functions.
  An entry is a string, such as `\"drafts\"` or `\"./resources/public/js\"`. Each entry
  becomes a rule once, see [[rule]], and a folder is matched against the rules, see
  [[matches?]]. The file list uses them for the folders it always skips and for the
  folders git ignores that the settings show. Nothing here reads the disk."
  (:require [clojure.string :as str]))

(def always-skipped
  "The folder entries whose files are never listed, since tools generate what they hold.
  Each matches wherever it is in a project, such as `.clj-kondo/.cache` in a subproject."
  [".git" "node_modules" "target" ".cpcache" ".shadow-cljs"
   ".clj-kondo/.cache" ".lsp/.cache" ".calva/output-window"])

(defn rule
  "The rule that the folder entry `entry` stands for, or `nil` when it names no folder.
  An entry that starts with `./` names one path from the project's root, and is
  `{:from-root path}`, such as `{:from-root \"out\"}` for `\"./out\"`. Any other entry names a
  path wherever it is in the project, and is `{:anywhere path}`, such as
  `{:anywhere \".clj-kondo/.cache\"}` for `\".clj-kondo/.cache/\"`. Blank parts and `.`
  parts are dropped. An entry is `nil` when it is not a string, starts with `/`, holds a
  `..` part, or has no part left, since it would then name no folder inside the project."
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
  Each rule is a map of [[rule]]: `{:from-root path}` matches `rel` itself, and
  `{:anywhere path}` matches `rel` or the end of it after a `/`, so it matches whole folders
  only, never part of a folder's name."
  [rules rel]
  (boolean (some (fn [{:keys [from-root anywhere]}]
                   (if from-root
                     (= from-root rel)
                     (or (= anywhere rel) (str/ends-with? rel (str "/" anywhere)))))
                 rules)))
