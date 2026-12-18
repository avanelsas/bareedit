(ns bare-edit.files-test
  "Tests the path list, versions, reading, and compare-and-set writes on real folders.
  The writes are saving, renaming and deleting."
  (:require [bare-edit.files :as files]
            [babashka.fs :as fs]
            [babashka.process :as process]
            [bare-edit.folders :as folders]
            [bare-edit.protocol :as p]
            [clojure.test :refer [deftest is testing]]))

(defn- project
  "A new temporary folder holding `files`, a map from project-relative path to text."
  [files]
  (let [root (fs/create-temp-dir)]
    (doseq [[rel text] files]
      (fs/create-dirs (fs/parent (fs/path root rel)))
      (spit (str (fs/path root rel)) text))
    root))

(deftest versions
  (let [root (project {"a.clj" "(ns a)"})]
    (is (= :absent (files/version (fs/path root "missing.clj"))))
    (is (re-matches #"[0-9a-f]{64}" (files/version (fs/path root "a.clj"))))
    (testing "a version depends on content only, so touching a file does not change it"
      (let [before (files/version (fs/path root "a.clj"))]
        (fs/set-last-modified-time (fs/path root "a.clj") (java.nio.file.attribute.FileTime/fromMillis 0))
        (is (= before (files/version (fs/path root "a.clj"))))))))

(deftest listing-outside-git
  (let [root (project {"src/a.clj" "" "README.md" "" "node_modules/x/index.js" ""
                       "target/out.jar" "" ".shadow-cljs/cache" "" ".clj-kondo/config.edn" ""
                       ".clj-kondo/.cache/v1/a.transit.json" ""})]
    (testing "the folders tools generate are skipped, and hidden files are listed"
      (is (= [".clj-kondo/config.edn" "README.md" "src/a.clj"] (:paths (files/listing root [])))))))

(deftest a-folder-that-cannot-be-read-is-left-out
  (let [root   (project {"src/a.clj" "" "locked/b.clj" ""})
        locked (fs/path root "locked")]
    (fs/set-posix-file-permissions locked "---------")
    (try
      (is (= {:paths ["src/a.clj"] :unreadable ["locked"]} (files/listing root [])))
      (finally (fs/set-posix-file-permissions locked "rwxr-xr-x")))))

(deftest listing-in-git
  (let [root (project {"src/a.clj" "" "src/b.cljs" "" "out/main.js" "" ".gitignore" "out/\n"})]
    (process/shell {:dir (str root) :out :string :err :string} "git" "init" "-q")
    (process/shell {:dir (str root) :out :string :err :string} "git" "add" "src/a.clj")
    (spit (str (fs/path root "src" "wéird name.clj")) "")
    (testing "tracked plus untracked files that are not ignored, with odd names intact"
      (is (= [".gitignore" "src/a.clj" "src/b.cljs" "src/wéird name.clj"] (:paths (files/listing root [])))))
    (testing "a tracked file deleted on disk is dropped"
      (fs/delete (fs/path root "src" "a.clj"))
      (is (not-any? #{"src/a.clj"} (:paths (files/listing root [])))))))

(deftest ignored-folders-that-are-shown
  (let [root (project {"README.md" "" "drafts/post.md" "" "drafts/node_modules/x.js" ""
                       "blog/drafts/old.md" "" "out/main.js" "" ".gitignore" "drafts/\nout/\n"})
        listing #(:paths (files/listing root (folders/rules %)))]
    (process/shell {:dir (str root) :out :string :err :string} "git" "init" "-q")
    (testing "a folder git ignores is left out unless the settings show it"
      (is (= [".gitignore" "README.md"] (listing []))))
    (testing "a shown folder is listed wherever it is, without the folders tools generate"
      (is (= [".gitignore" "README.md" "blog/drafts/old.md" "drafts/post.md"] (listing ["drafts"]))))
    (testing "a folder shown from the root is listed only there"
      (is (= [".gitignore" "README.md" "drafts/post.md"] (listing ["./drafts"]))))))

(deftest read-and-save
  (let [root (project {"src/a.clj" "(ns a)"})
        {:file/keys [text version]} (files/read-file root "src/a.clj")]
    (is (= "(ns a)" text))
    (testing "a missing file reads as empty and :absent"
      (is (= p/absent-file (files/read-file root "src/new.clj"))))
    (testing "a save with the loaded version succeeds and returns the new version"
      (let [{v2 :version} (files/save! root "src/a.clj" "(ns a)\n(def x 1)" version)]
        (is (= v2 (:file/version (files/read-file root "src/a.clj"))))
        (testing "a second save with the stale version is refused"
          (is (= {:conflict v2} (files/save! root "src/a.clj" "lost" version)))
          (is (= "(ns a)\n(def x 1)" (:file/text (files/read-file root "src/a.clj")))))))
    (testing "saving a new file creates it and its folders"
      (is (string? (:version (files/save! root "src/deep/er/new.clj" "(ns new)" :absent))))
      (is (= "(ns new)" (:file/text (files/read-file root "src/deep/er/new.clj")))))
    (testing "creating over a file that appeared meanwhile is a conflict"
      (is (contains? (files/save! root "src/a.clj" "x" :absent) :conflict)))
    (testing "no temporary files are left behind"
      (is (empty? (fs/glob root "**/.bareedit-*" {:hidden true}))))))

(deftest simultaneous-saves
  (testing "two saves from the same version: one wins, the other conflicts"
    (let [root    (project {})
          results (->> ["one" "two"]
                       (map #(future (files/save! root "a.clj" % :absent)))
                       doall
                       (map deref))]
      (is (= 1 (count (filter :version results))))
      (is (= 1 (count (filter :conflict results)))))))

(deftest failed-write
  (testing "a save onto a folder throws and leaves no temporary file"
    (let [root (project {"d/x.clj" ""})]
      (is (thrown? Exception (files/save! root "d" "text" :absent)))
      (is (empty? (fs/glob root "**/.bareedit-*" {:hidden true}))))))

(deftest saving-keeps-permissions
  (let [root (project {"run.sh" "echo hi"})
        perms #(fs/posix->str (fs/posix-file-permissions (fs/path root %)))]
    (testing "an existing file keeps its permissions, such as an executable script"
      (fs/set-posix-file-permissions (fs/path root "run.sh") "rwxr-x---")
      (files/save! root "run.sh" "echo bye" (files/version (fs/path root "run.sh")))
      (is (= "rwxr-x---" (perms "run.sh"))))
    (testing "a new file gets the permissions any new file gets here"
      (fs/create-file (fs/path root "plain.txt"))
      (files/save! root "new.clj" "(ns new)" :absent)
      (is (= (perms "plain.txt") (perms "new.clj"))))))

(deftest renaming
  (let [root (project {"src/a.clj" "(ns a)" "src/b.clj" "(ns b)"})
        v    (files/version (fs/path root "src/a.clj"))]
    (testing "a file moves, into new folders too, and keeps its version"
      (is (= {:version v} (files/rename! root "src/a.clj" "src/util/c.clj" v)))
      (is (not (fs/exists? (fs/path root "src/a.clj"))))
      (is (= "(ns a)" (slurp (str (fs/path root "src/util/c.clj"))))))
    (testing "it never overwrites"
      (is (= {:exists true} (files/rename! root "src/util/c.clj" "src/b.clj" v)))
      (is (= "(ns b)" (slurp (str (fs/path root "src/b.clj"))))))
    (testing "a file changed on disk, or gone, conflicts"
      (is (= {:conflict (files/version (fs/path root "src/b.clj"))}
             (files/rename! root "src/b.clj" "src/d.clj" v)))
      (is (= {:conflict :absent} (files/rename! root "src/gone.clj" "src/d.clj" v))))))

(deftest deleting
  (testing "a file goes when it still has the version it was loaded at"
    (let [root (project {"src/a.clj" "(ns a)" "src/b.clj" "(ns b)"})
          v    (files/version (fs/path root "src/a.clj"))]
      (is (= {:conflict "src/a.clj"} (files/delete! root "src/a.clj" ["src/a.clj"] {"src/a.clj" "old"})))
      (is (fs/exists? (fs/path root "src/a.clj")))
      (is (= {:deleted true} (files/delete! root "src/a.clj" ["src/a.clj"] {"src/a.clj" v})))
      (is (not (fs/exists? (fs/path root "src/a.clj"))))
      (is (fs/exists? (fs/path root "src/b.clj")))))
  (testing "a folder goes with the files listed, and its folders"
    (let [root (project {"src/old/b.clj" "" "src/old/c/d.clj" "" "src/older.clj" ""})]
      (is (= {:deleted true} (files/delete! root "src/old" ["src/old/b.clj" "src/old/c/d.clj"] {})))
      (is (not (fs/exists? (fs/path root "src/old"))))
      (is (fs/exists? (fs/path root "src/older.clj")))))
  (testing "a folder holding a file that is not listed stays whole"
    (let [root (project {"src/old/b.clj" "" "src/old/.env" "KEY=1"})]
      (is (= {:unlisted ["src/old/.env"]} (files/delete! root "src/old" ["src/old/b.clj"] {})))
      (is (fs/exists? (fs/path root "src/old/b.clj")))))
  (testing "a listed file that is gone conflicts"
    (let [root (project {"src/old/b.clj" ""})]
      (is (= {:conflict "src/old/x.clj"} (files/delete! root "src/old" ["src/old/b.clj" "src/old/x.clj"] {})))
      (is (fs/exists? (fs/path root "src/old/b.clj")))))
  (testing "an empty folder goes, and nothing is not there to go"
    (let [root (project {"a.clj" ""})]
      (fs/create-dirs (fs/path root "empty/inner"))
      (is (= {:deleted true} (files/delete! root "empty" [] {})))
      (is (not (fs/exists? (fs/path root "empty"))))
      (is (= {:absent true} (files/delete! root "empty" [] {})))))
  (testing "a link is never deleted"
    (let [root (project {"src/a.clj" ""})]
      (fs/create-sym-link (fs/path root "link") (fs/path root "src"))
      (is (= {:linked true} (files/delete! root "link" ["link"] {})))
      (is (fs/exists? (fs/path root "src/a.clj"))))))

(deftest renaming-to-another-case
  (let [root (project {"src/a.clj" "(ns a)"})
        v    (files/version (fs/path root "src/a.clj"))]
    (testing "a name that differs only in case is renamed, also where case is ignored"
      (is (= {:version v} (files/rename! root "src/a.clj" "src/A.clj" v)))
      (is (= ["A.clj"] (map (comp str fs/file-name) (fs/list-dir (fs/path root "src"))))))))

(deftest texts-to-search
  (let [root (project {"a.clj" "(ns a)" "b.txt" "b"})]
    (fs/write-bytes (fs/path root "logo.png") (byte-array [-119 80 0 1]))
    (testing "binary files are left out"
      (is (= [["a.clj" "(ns a)"] ["b.txt" "b"]] (vec (files/texts root [])))))))

(deftest what-changed-since-the-last-commit
  (let [root (project {"src/a.clj" "(ns a)\n(defn f [] 1)\n" "src/b.clj" "(ns b)\n"})
        git (fn [& args] (apply process/shell {:dir root :out :string :err :string} "git" args))]
    (testing "outside a git repository, and before a first commit, there is nothing to compare with"
      (is (:unavailable (files/changes root (constantly false))))
      (git "init" "-q")
      (is (:unavailable (files/changes root (constantly false)))))
    (git "add" ".")
    (git "-c" "user.email=t@example.com" "-c" "user.name=t" "commit" "-q" "-m" "first")
    (testing "with nothing changed, there are no paths"
      (is (= [] (:paths (files/changes root (constantly false))))))
    (spit (str (fs/path root "src/a.clj")) "(ns a)\n(defn f [] 2)\n")
    (spit (str (fs/path root "src/c.clj")) "(ns c)\n")
    (spit (str (fs/path root ".env")) "KEY=1\n")
    (let [{:keys [paths diff texts]} (files/changes root #(= ".env" %))]
      (testing "a changed file and a new one, with the diff and their texts"
        (is (= ["src/a.clj" "src/c.clj"] paths))
        (is (re-find #"-\(defn f \[\] 1\)" diff))
        (is (re-find #"New file: src/c.clj" diff))
        (is (= "(ns c)\n" (get texts "src/c.clj"))))
      (testing "a file to skip is left out of all three"
        (is (not (re-find #"\.env" diff)))
        (is (not (contains? texts ".env")))))))

