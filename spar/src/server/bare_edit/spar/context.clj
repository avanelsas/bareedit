(ns bare-edit.spar.context
  "The files a call sends, read in one place, as the developer sees them when it is sent.
  One rule holds for every file: a file open in a buffer is sent as the buffer, which the
  browser sends with the call, and any other as it is on disk. So a call is one snapshot,
  and a file with unsaved edits goes as it shows in the editor."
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
  gives for the path, a function that gives `nil` for a path outside the project."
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
  What a call asks for is under `:read`, as paths: `:files`, the files read, and `:source`,
  the file a coding question is about. `wanted`, the parts the call's recipe names, is
  all that decides which of the other parts are filled. What the model gets is files,
  `{:path :text}`: `:files`, and when wanted, `:source`, `:deps`, the dependency files of
  the assistant `assistant` that exist, and `:spec`, the spec at its default path, or
  `nil`.

  Some parts come from the project, `project`, `{:paths :cache}`, the project's paths and
  the server's cache of readings, see [[bare-edit.spar.index]]:

  - `:signatures`, the definitions that the forms on the `:lines` of the `:focus`,
    `[from to]`, use from the other files, as text, or `nil`. When the focus holds no code,
    such as a place between forms, they are those the whole source uses.
  - `:callers`, the forms elsewhere in the project that use the var the focus is in, at
    most [[caller-limit]], as text, or `nil`.
  - `:plan-step`, the current step of the plan at its default path, `{:path :text}`, or
    `nil` without a plan or a step being worked on, see [[bare-edit.spar.plan/current-step]].
  - `:plan`, the whole plan, `{:path :text}`, or `nil`.
  - `:acceptance`, the Acceptance section of the spec, `{:path :text}`, or `nil` without
    a spec or the section.
  - `:outline`, each namespace of the project with its public vars and its tests, as text,
    or `nil`, see [[bare-edit.spar.index/outline]].

  The spec and the plan are read only when the assistant's `:documents` name them, see
  [[bare-edit.spar.assistants/document-paths]].

  A file that matches one of the `never-send` patterns is left out of `:deps`, `:spec`
  and what the project's code gives. These are checked by their path, since BareSpar
  chooses them. The paths a call names, which the developer chooses, are checked by the
  file they lead to as well, see [[refused]]. `:read` and `:buffers` are dropped, since their files
  are now in the parts."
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

      (and text code? (want? :callers))
      (assoc :callers (when-let [nm (index/defined-at @file lines)]
                        (let [found (index/callers @project-readings (:ns @file) nm)]
                          (when (seq found) (index/callers-text found read-text caller-limit))))))))

(defn refused
  "The first of the paths a call asks for in `parts` that it may not send, as `[path why]`.
  It is `nil` when there is none. A path is refused when `resolve` gives no file for it,
  since it is outside the project, or when the path or the file it resolves to matches
  one of the `never-send` patterns, which `why` then names. The file it resolves to counts
  too, so a symlink with another name does not carry a file that is never sent."
  [resolve parts never-send]
  (first (for [rel (cons (get-in parts [:read :source]) (get-in parts [:read :files]))
               :when rel
               :let [file (resolve rel)
                     why (cond (nil? file) :outside
                               :else (or (privacy/never-send never-send rel)
                                         (privacy/never-send never-send (str (fs/file-name file)))))]
               :when why]
           [rel why])))
