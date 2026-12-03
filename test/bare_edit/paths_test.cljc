(ns bare-edit.paths-test
  "Tests that BareSpar reads a typed path as BareEdit writes its paths."
  (:require [bare-edit.model :as model]
            [bare-edit.spar.input :as input]
            [clojure.test :refer [deftest is]]))

(def ^:private typed
  "Paths as a developer might type them."
  ["src/a.clj" " src/a.clj " "./src/a.clj" "src//a.clj" "src/./a.clj" "src/a.clj/" "/src/a.clj"
   "notes/Idea.MD" "a" "." "./" "" "  "])

(deftest barespar-normalizes-a-path-as-the-editor-does
  ;; BareSpar may not require the editor's namespaces, so it keeps its own copy of the rule
  (doseq [path typed]
    (is (= (model/normalize-path path) (input/normalize-path path)) (pr-str path))))
