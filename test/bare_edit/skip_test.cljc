(ns bare-edit.skip-test
  "Tests turning folder entries into rules, and matching folders against them."
  (:require [bare-edit.skip :as skip]
            [clojure.test :refer [are deftest is testing]]))

(deftest the-rule-of-a-folder-entry
  (are [entry rule] (= rule (skip/rule entry))
    "out"                     {:anywhere "out"}
    "out/"                    {:anywhere "out"}
    "./out"                   {:from-root "out"}
    "resources/public/js"     {:anywhere "resources/public/js"}
    "./resources//public/js/" {:from-root "resources/public/js"}
    "/etc"                    nil
    "../other"                nil
    "a/../b"                  nil
    "."                       nil
    "./"                      nil
    ""                        nil
    " "                       nil
    :out                      nil)
  (testing "invalid entries are left out, and a folder named twice gives one rule"
    (is (= [{:anywhere "out"}] (skip/rules ["out" "/etc" "out/"])))))

(deftest folders-to-skip
  (are [rel skipped?] (= skipped? (skip/skip? (skip/rules ["node_modules" ".clj-kondo/.cache" "./out"]) rel))
    "node_modules"            true
    "web/node_modules"        true
    "node_modules_old"        false
    "old_node_modules"        false
    ".clj-kondo/.cache"       true
    "app/.clj-kondo/.cache"   true
    "app/x.clj-kondo/.cache"  false
    ".clj-kondo"              false
    "out"                     true
    "app/out"                 false))

(deftest the-folders-skipped-always-are-rules
  (is (= (count skip/always-skipped) (count (skip/rules skip/always-skipped)))))
