(ns bare-edit.files
  "Files on disk: the path list, reading, and compare-and-set saving, renaming and deleting.
  A file's version is the SHA-256 of its bytes, or `:absent` when it does not exist."
  (:require [bare-edit.paths :as paths]
            [bare-edit.folders :as folders]
            [bare-edit.protocol :as p]
            [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str])
  (:import [java.security MessageDigest]))

;; ── Versions ──────────────────────────────────────────────────────────────

(defn version-of-bytes
  "The version of a file holding the bytes `bs`: their SHA-256, as hex."
  [^bytes bs]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256") bs)]
    (apply str (map #(format "%02x" %) digest))))

(defn version
  "The version of `file`: the hash of its bytes, or `:absent` when it is not a regular file."
  [file]
  (if (fs/regular-file? file)
    (version-of-bytes (fs/read-all-bytes file))
    :absent))

;; ── The path list ──────────────────────────────────────────────────────────

(defn- git
  [root & args]
  (apply process/shell {:dir (str root) :out :string :err :string :continue true} "git" args))

(defn- zero-split
  "The entries of the zero-separated git output `out`, blank ones left out."
  [out]
  (vec (remove str/blank? (str/split out #"\u0000"))))

(defn changes
  "What changed in the project at `root` since its last commit, as git sees it.
  Returns `{:paths :diff :texts}`, leaving out any path `never-send?` is true for, or
  `{:unavailable why}` outside a git repository or before its first commit."
  [root never-send?]
  (cond
    (not (zero? (:exit (git root "rev-parse" "--is-inside-work-tree"))))
    {:unavailable "This project is not a git repository, so it has no changes to review."}

    (not (zero? (:exit (git root "rev-parse" "--verify" "HEAD"))))
    {:unavailable "This repository has no commit yet, so there is nothing to compare with."}

    :else
    (let [changed (remove never-send? (zero-split (:out (git root "diff" "HEAD" "--name-only" "-z"))))
          added (remove never-send? (zero-split (:out (git root "ls-files" "--others" "--exclude-standard" "-z"))))
          diff (if (seq changed) (:out (apply git root "diff" "HEAD" "--" changed)) "")
          paths (vec (distinct (concat changed added)))]
      {:paths paths
       :diff  (str diff (apply str (for [p added] (str "New file: " p "\n"))))
       :texts (into {} (for [p paths
                             :let [f (paths/resolve-in root p)]
                             :when (and f (fs/regular-file? f))]
                         [p (slurp (str f))]))})))

(defn- entries
  "The entries of the folder `dir`, or `nil` when it cannot be listed."
  [dir]
  (try (fs/list-dir dir)
       (catch java.io.IOException _ nil)))

(defn- walked
  "Every regular file under the folder `dir`, and every folder the walk could not list.
  `dir` is project-relative, `\".\"` for the project at `root`. Returns `{:paths :unreadable}`.
  It skips [[bare-edit.folders/skipped]] and does not follow symlinked folders."
  [root dir]
  (let [root (fs/canonicalize root)
        rel  (fn [p] (let [r (paths/relative root p)] (if (= "" r) "." r)))]
    (letfn [(walk [found dir]
              (if-let [listed (entries dir)]
                (reduce (fn [found p]
                          (cond (fs/directory? p {:nofollow-links true})
                                (cond-> found (not (folders/matches? folders/skipped (rel p))) (walk p))
                                (fs/regular-file? p) (update found :paths conj (rel p))
                                :else                found))
                        found listed)
                (update found :unreadable conj (rel dir))))]
      (walk {:paths [] :unreadable []} (fs/path root dir)))))

(defn- git-paths
  "The paths git knows in the repository at `root`, or `nil` when `root` is not in one.
  These are the tracked files and the untracked files that are not ignored. Throws when the
  `git` program cannot be run."
  [root]
  (let [{:keys [exit out]} (git root "ls-files" "-z" "-co" "--exclude-standard")]
    (when (zero? exit)
      (zero-split out))))

(defn- ignored-folders
  "The folders git ignores in the repository at `root`, project-relative, each once at the top."
  [root]
  (->> (zero-split (:out (git root "ls-files" "-z" "-o" "-i" "--exclude-standard" "--directory")))
       (filter #(str/ends-with? % "/"))
       (mapv #(subs % 0 (dec (count %))))))

(defn listing
  "The files of the project at `root`, and the folders that could not be read.
  Returns `{:paths :unreadable}`, sorted. In a git repository git lists the files, and the
  ignored folders that the rules `shown` name are walked too."
  [root shown]
  (let [{:keys [paths unreadable]}
        (if-let [known (git-paths root)]
          (let [walks (when (seq shown)
                        (map #(walked root %) (filter #(folders/matches? shown %) (ignored-folders root))))]
            {:paths      (into known (mapcat :paths) walks)
             :unreadable (into [] (mapcat :unreadable) walks)})
          (walked root "."))]
    {:paths      (->> paths
                      ;; drops tracked files deleted on disk, and symlinks that lead outside the project
                      (filter #(some-> (paths/resolve-in root %) fs/regular-file?))
                      distinct
                      sort
                      vec)
     :unreadable (vec (sort unreadable))}))

;; ── Reading and saving ──────────────────────────────────────────────────────

(def max-search-bytes
  "The size above which a file is left out of a search, in bytes."
  (* 1024 1024))

(defn texts
  "The text of each file of the project at `root` that a search reads, as `[path text]` pairs.
  The files are those of [[listing]] with `shown`, without binary files or files over
  [[max-search-bytes]]. The pairs are read lazily."
  [root shown]
  (for [rel (:paths (listing root shown))
        :let [file (paths/resolve-in root rel)]
        :when (and file (<= (fs/size file) max-search-bytes))
        :let [^bytes bs (fs/read-all-bytes file)]
        :when (not-any? zero? bs)]
    [rel (String. bs "UTF-8")]))

(defn read-file
  "The file at the project-relative path `rel` under `root`, as `{:file/text :file/version}`.
  A missing file is [[bare-edit.protocol/absent-file]]."
  [root rel]
  (let [file (paths/resolve-in root rel)]
    (if (fs/regular-file? file)
      (let [bs (fs/read-all-bytes file)]
        {:file/text (String. ^bytes bs "UTF-8") :file/version (version-of-bytes bs)})
      p/absent-file)))

(def ^:private save-lock
  "The lock that makes a save's version check and write one step within this server."
  (Object.))

(def ^:private posix?
  "Whether the file system has POSIX permissions, which a save must carry over."
  (contains? (.supportedFileAttributeViews (java.nio.file.FileSystems/getDefault)) "posix"))

(defn- temp-file-for
  "A new, empty temporary file next to `file`, with the permissions a save should leave."
  [file]
  (let [tmp (fs/create-file (fs/path (fs/parent file) (str ".bareedit-" (random-uuid) ".tmp")))]
    (when (and posix? (fs/exists? file))
      (fs/set-posix-file-permissions tmp (fs/posix-file-permissions file)))
    tmp))

(defn save!
  "Writes `text` to `rel` under `root` when the file still has the version `expected`.
  Returns `{:version new}`, or `{:conflict current}` when the file changed on disk. The write
  is atomic and keeps the file's permissions. Throws when `rel` is a folder."
  [root rel text expected]
  (locking save-lock
    (let [file    (paths/resolve-in root rel)
          current (version file)]
      ;; fs/move would put the temporary file inside a folder, like mv
      (when (fs/directory? file) (throw (ex-info (str rel " is a folder.") {:path rel})))
      (if (not= current expected)
        {:conflict current}
        (let [bs  (.getBytes ^String text "UTF-8")
              _   (fs/create-dirs (fs/parent file))
              tmp (temp-file-for file)]
          (try (fs/write-bytes tmp bs)
               (fs/move tmp file {:replace-existing true :atomic-move true})
               (finally (fs/delete-if-exists tmp)))
          {:version (version-of-bytes bs)})))))

(defn- move-to-another-case!
  "Moves the file `src` to `dst`, the same file with its name in another case."
  [src dst]
  (let [tmp (fs/path (fs/parent src) (str ".bareedit-" (random-uuid) ".tmp"))]
    (fs/move src tmp)
    (try (fs/move tmp dst)
         (catch Exception e
           (fs/move tmp src)
           (throw e)))))

(defn rename!
  "Moves the file at `from` to `to`, both under `root`, when it still has the version `expected`.
  Returns `{:version v}`, `{:conflict current}` when the file changed or is gone, or
  `{:exists true}` when another file is at `to`."
  [root from to expected]
  (locking save-lock
    (let [src     (paths/resolve-in root from)
          ;; the folder is resolved, but the name stays as typed: resolving it would give
          ;; back the case of a file that is already there
          dst     (fs/path (fs/parent (paths/resolve-in root to)) (fs/file-name to))
          current (version src)]
      (cond
        (not= current expected)
        {:conflict current}

        (and (fs/exists? dst) (not (fs/same-file? src dst)))
        {:exists true}

        :else
        (do (fs/create-dirs (fs/parent dst))
            (if (fs/exists? dst)
              (move-to-another-case! src dst)
              (fs/move src dst))
            {:version current})))))

(defn- held
  "The project-relative paths of everything but folders at or under `place`, under `root`.
  Links are listed, never followed."
  [root place]
  (letfn [(walk [p] (if (fs/directory? p {:nofollow-links true})
                      (mapcat walk (fs/list-dir p))
                      [(paths/relative root p)]))]
    (vec (walk place))))

(defn delete!
  "Deletes `rel` under `root`, a file or a folder, when it holds exactly the files `files`.
  `known` maps some of `files` to the version they must still have. Returns `{:deleted true}`,
  `{:absent true}` when nothing is at `rel`, `{:linked true}` when `rel` leads through a link,
  `{:unlisted paths}` when it holds other files, or `{:conflict path}` when one of `files`
  changed or is gone."
  [root rel files known]
  (locking save-lock
    (let [root  (fs/canonicalize root)
          place (fs/normalize (fs/path root rel))
          on-disk (when (fs/exists? place {:nofollow-links true}) (held root place))
          listed (set files)]
      (cond
        (nil? on-disk)
        {:absent true}

        (not= place (fs/canonicalize place))
        {:linked true}

        (seq (remove listed on-disk))
        {:unlisted (vec (sort (remove listed on-disk)))}

        :else
        (if-let [changed (or (first (remove (set on-disk) files))
                             (some (fn [[p v]] (when (and (listed p) (not= v (version (fs/path root p)))) p)) known))]
          {:conflict changed}
          (do (if (fs/directory? place {:nofollow-links true})
                (fs/delete-tree place)
                (fs/delete place))
              {:deleted true}))))))
