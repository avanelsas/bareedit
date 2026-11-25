(ns bare-edit.assistant.context
  "The files a call sends, read in one place, as the developer sees them when it is sent.
  One rule holds for every file: a file open in a buffer is sent as the buffer, which the
  browser sends with the call, and any other as it is on disk. So a call is one snapshot,
  and a file with unsaved edits goes as it shows in the editor."
  (:require [bare-edit.assistant.index :as index]
            [bare-edit.assistant.privacy :as privacy]
            [bare-edit.assistants :as assistants]
            [bare-edit.documents :as documents]
            [bare-edit.paths :as paths]
            [clojure.string :as str]))

(def unreadable
  "The text a file that cannot be read is sent with, so the model knows it is missing."
  "(This file could not be read.)")

(defn reader
  "A function from a project path to its text, as a call sees it, or `nil` without a file.
  It takes the text of `buffers`, `{path text}`, over the file under `root` on disk."
  [root buffers]
  (fn [rel]
    (or (get buffers rel)
        (when-let [f (paths/resolve-in root rel)]
          (try (when (.isFile (java.io.File. (str f))) (slurp (str f)))
               (catch Exception _ nil))))))

(defn fill
  "Returns `parts` with the files they ask for read by `read-text`, see [[reader]].
  What a call asks for is under `:read`, as paths: `:files`, the files read, and `:source`,
  the file a coding question is about. What the model gets is files, `{:path :text}`:
  `:files`, and for an assistant whose questions are about code, `:source`, `:deps`, the
  dependency files of the assistant `assistant` that exist, `:spec`, the spec at its
  default path, or `nil`, and `:signatures`, the definitions that the forms asked about
  use from the other files of `project`, as text, or `nil`, see
  [[bare-edit.assistant.index/signatures]]. `project` is `{:paths :cache}`, the project's
  paths and the server's cache of readings. The forms are those on the `:lines` of the
  `:focus`, `[from to]`. When it holds no code, such as a place between forms, they are those the
  whole source uses. A file that matches one of the `never-send`
  patterns is left out of `:deps`, `:spec` and the signatures. `:read` and `:buffers` are
  dropped, since their files are now in the parts."
  [parts assistant read-text never-send project]
  (let [{:keys [source files]} (:read parts)
        as-file (fn [rel] {:path rel :text (or (read-text rel) unreadable)})
        found (fn [rel] (when-not (privacy/never-send never-send rel)
                          (some->> (read-text rel) (hash-map :path rel :text))))]
    (cond-> (-> parts
                (dissoc :read :buffers)
                (assoc :files (mapv as-file files)))
      (assistants/levels? assistant)
      (assoc :source     (some-> source as-file)
             :deps       (vec (keep found (get-in assistants/assistants [assistant :deps])))
             :spec       (found (get-in documents/kinds [:spec :default-path]))
             :signatures (when-let [text (some-> source read-text)]
                           (let [{:keys [lines] focus-text :text} (:focus parts)
                                 file (cond-> (index/reading source text)
                                        (and lines (not (str/blank? focus-text)))
                                        (index/used-in lines))
                                 sigs (index/signatures
                                       file
                                       (index/read-project (:cache project)
                                                           (remove #(privacy/never-send never-send %) (:paths project))
                                                           read-text))]
                             (when (seq sigs) (index/signatures-text sigs))))))))

(defn refused
  "The first of the paths a call asks for in `parts` that it may not send, as `[path why]`.
  It is `nil` when there is none. A path is refused when it is outside the project at
  `root`, or matches one of the `never-send` patterns, which `why` then names."
  [root parts never-send]
  (first (for [rel (cons (get-in parts [:read :source]) (get-in parts [:read :files]))
               :when rel
               :let [why (cond (nil? (paths/resolve-in root rel)) :outside
                               :else (privacy/never-send never-send rel))]
               :when why]
           [rel why])))
