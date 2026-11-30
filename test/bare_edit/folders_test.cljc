(ns bare-edit.folders-test
  "Tests turning folder entries into rules, and matching folders against them."
  (:require [bare-edit.folders :as folders]
            [clojure.test :refer [are deftest is testing]]))

(deftest the-rule-of-a-folder-entry
  (are [entry rule] (= rule (folders/rule entry))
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
    (is (= [{:anywhere "out"}] (folders/rules ["out" "/etc" "out/"])))))

(deftest matching-folders
  (are [rel matches?] (= matches? (folders/matches? (folders/rules ["node_modules" ".clj-kondo/.cache" "./out"]) rel))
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
  (is (= (count folders/always-skipped) (count folders/skipped))))
