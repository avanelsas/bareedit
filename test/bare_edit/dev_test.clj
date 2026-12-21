(ns bare-edit.dev-test
  "Tests what `bb dev` decides and how it reloads a file.
  It decides which files changed, and which namespace a file declares."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [bare-edit.dev :as dev]
            [clojure.test :refer [deftest is testing]]))

(deftest changed
  (testing "a file whose time moved, and a new file, changed"
    (is (= #{"a.clj" "new.clj"}
           (set (dev/changed {"a.clj" 1 "b.clj" 2} {"a.clj" 3 "b.clj" 2 "new.clj" 4})))))
  (testing "a deleted file and an unchanged one did not"
    (is (empty? (dev/changed {"a.clj" 1 "gone.clj" 2} {"a.clj" 1})))))

(deftest ns-of
  (testing "the name, past metadata, comments and reader conditionals"
    (is (= 'foo.bar (dev/ns-of "(ns ^{:no-doc true} foo.bar \"Doc.\"\n  (:require #?(:clj [a.b] :cljs [c.d])))")))
    (is (= 'x.y (dev/ns-of ";; a comment\n(ns x.y)"))))
  (testing "nil when the first form is not an ns form, or cannot be read"
    (is (nil? (dev/ns-of "(def a 1)")))
    (is (nil? (dev/ns-of "")))
    (is (nil? (dev/ns-of "(ns")))))

(deftest reloading-after-a-failure
  ;; the file is on the classpath, so the test holds however the watcher loads it
  (let [dir  (fs/create-temp-dir)
        path (str (fs/path dir "bare_edit" "dev_test" "after_failure.clj"))
        save #(spit path (str "(ns bare-edit.dev-test.after-failure)\n" %))
        reload #(with-out-str (#'dev/reload! path))]
    (fs/create-dirs (fs/parent path))
    (cp/add-classpath (str dir))
    (try
      (save "(defn answer [] :first)\n")
      (reload)
      (let [answer (resolve 'bare-edit.dev-test.after-failure/answer)]
        (testing "a file that cannot be read is reported, and the code keeps running"
          (save "(defn answer [] {:a ]})\n")
          (is (re-find #"Failed to reload bare-edit.dev-test.after-failure" (reload)))
          (is (= :first (answer))))
        (testing "after a failed load, the next good one reaches the vars the code already holds"
          (save "(defn answer [] :second)\n")
          (is (re-find #"Reloaded bare-edit.dev-test.after-failure" (reload)))
          (is (= :second (answer)))))
      (finally
        (remove-ns 'bare-edit.dev-test.after-failure)
        (fs/delete-tree dir)))))
