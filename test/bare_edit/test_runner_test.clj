(ns bare-edit.test-runner-test
  "Tests finding the test namespaces by their file names."
  (:require [bare-edit.test-runner :as runner]
            [babashka.fs :as fs]
            [clojure.test :refer [deftest is testing]]))

(deftest a-file-names-its-namespace
  (is (= 'bare-edit.spar.talk-test (runner/namespace-of "test" "test/bare_edit/spar/talk_test.cljc")))
  (is (= 'bare-edit.github-pages-demo.snapshot-test
         (runner/namespace-of "github-pages-demo/test" "github-pages-demo/test/bare_edit/github_pages_demo/snapshot_test.clj"))))

(deftest every-test-on-the-classpath-is-found
  (let [root (fs/create-temp-dir)
        put (fn [rel] (let [f (fs/path root rel)] (fs/create-dirs (fs/parent f)) (spit (str f) "")))]
    (run! put ["t/a/x_test.clj" "t/a/b/y_test.cljc" "t/a/z_test.cljs" "t/a/helper.clj" "src/a/w.clj"])
    (testing "Clojure and shared tests are found in each folder, a browser test file and other code are not"
      (is (= '[a.b.y-test a.x-test]
             (runner/found [(str (fs/path root "t")) (str (fs/path root "src")) (str (fs/path root "nope"))]))))))

(deftest a-stale-exclusion-is-named
  (is (= [] (runner/stale '#{a.x-test} '[a.b.y-test a.x-test])))
  (is (= '[a.gone-test] (runner/stale '#{a.gone-test a.x-test} '[a.b.y-test a.x-test]))))
