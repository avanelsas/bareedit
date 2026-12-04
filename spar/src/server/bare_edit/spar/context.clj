(ns bare-edit.spar.context
  "The files a call sends, read in one place, as the developer sees them when it is sent.
  A file open in a buffer is sent as the buffer, and any other as it is on disk, so a call
  is one snapshot of what the editor shows."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.index :as index]
            [bare-edit.spar.plan :as plan]
            [bare-edit.spar.privacy :as privacy]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(def unreadable
  "The text a file that cannot be read is sent with, so the model knows it is missing."
  "(This file could not be read.)")

(defn reader
  "A function from a project path to its text, as a call sees it, or `nil` without a file.
  It takes the text of `buffers`, `{path text}`, over the file on disk that `resolve`
  gives for the path, or `nil` outside the project."
  [resolve buffers]
  (fn [rel]
    (or (get buffers rel)
        (when-let [f (resolve rel)]
          (try (when (.isFile (java.io.File. (str f))) (slurp (str f)))
               (catch Exception _ nil))))))

(def caller-limit
  "How many callers a call sends at most, see [[bare-edit.spar.index/callers-text]]."
  5)

(defn fill
  "Returns `parts` with the files they ask for read by `read-text`, see [[reader]].
  `parts` asks under `:read` for `:files` and `:source`, as paths, and each becomes
  `{:path :text}`. Of the other parts, only those in `wanted` are filled: `:source`,
  `:deps` of the assistant `assistant`, `:spec`, `:plan`, `:plan-step` and `:acceptance`,
  and from the project `project`, `{:paths :cache}`, `:outline`, and the `:signatures` and
  `:callers` of the code at `:focus`, see [[bare-edit.spar.index]]. A file that matches a
  `never-send` pattern is left out of these. `:read` and `:buffers` are dropped."
  [parts assistant read-text never-send project wanted]
  (let [{:keys [source files]} (:read parts)
        want? (set wanted)
        document-paths (assistants/document-paths assistant documents/kinds)
        as-file (fn [rel] {:path rel :text (or (read-text rel) unreadable)})
        found (fn [rel] (when-not (privacy/never-send never-send rel)
                          (some->> (read-text rel) (hash-map :path rel :text))))
        text (some-> source read-text)
        {:keys [lines] focus-text :text} (:focus parts)
        code? (and lines (not (str/blank? focus-text)))
        project-readings (delay (index/read-project (:cache project)
                                                    (remove #(privacy/never-send never-send %) (:paths project))
                                                    read-text))
        file (delay (index/reading source text))]
    (cond-> (-> parts
                (dissoc :read :buffers)
                (assoc :files (mapv as-file files)))
      (want? :source) (assoc :source (some-> source as-file))
      (want? :deps)   (assoc :deps (vec (keep found (get-in assistants/assistants [assistant :deps]))))
      (want? :spec)   (assoc :spec (some-> (:spec document-paths) found))

      (want? :plan-step)
      (assoc :plan-step (when-let [path (:plan document-paths)]
                          (when-let [step (some-> (found path) :text plan/current-step)]
                            {:path path :text (:text step)})))

      (want? :plan)
      (assoc :plan (some-> (:plan document-paths) found))

      (want? :acceptance)
      (assoc :acceptance (when-let [{:keys [path] spec :text} (some-> (:spec document-paths) found)]
                           (when-let [[from to] (anchors/section-range spec documents/acceptance-heading)]
                             {:path path :text (str/trim (subs spec from to))})))

      (want? :outline)
      (assoc :outline (let [o (index/outline @project-readings)]
                        (when (seq o) (index/outline-text o))))

      (and text (want? :signatures))
      (assoc :signatures (let [sigs (index/signatures (cond-> @file code? (index/used-in lines))
                                                      @project-readings)]
                           (when (seq sigs) (index/signatures-text sigs))))

      (and text (want? :callers))
      (assoc :callers (when-let [nm (and code? (index/defined-at @file lines))]
                        (let [found (index/callers @project-readings (:ns @file) nm)]
                          (when (seq found) (index/callers-text found read-text caller-limit))))))))

(defn refused
  "The first of the paths a call asks for in `parts` that it may not send, as `[path why]`.
  It is `nil` when there is none. `why` is `:outside` when `resolve` gives no file for the
  path, or the `never-send` pattern that the path or its file's name matches."
  [resolve parts never-send]
  (first (for [rel (cons (get-in parts [:read :source]) (get-in parts [:read :files]))
               :when rel
               :let [file (resolve rel)
                     why (cond (nil? file) :outside
                               :else (or (privacy/never-send never-send rel)
                                         (privacy/never-send never-send (str (fs/file-name file)))))]
               :when why]
           [rel why])))
