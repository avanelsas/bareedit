(ns bare-edit.spar-boundary-test
  "Tests reading what a file requires, and comparing the crossings with those allowed."
  (:require [bare-edit.spar-boundary :as boundary]
            [clojure.test :refer [deftest is testing]]))

(deftest what-a-file-requires
  (testing "the require, require-macros and use clauses, without JavaScript modules"
    (is (= '#{bare-edit.editor bare-edit.spar.talk clojure.string cljs.core.async.macros clojure.set}
           (boundary/requires (str "(ns a.b \"Doc.\" (:require [\"@codemirror/view\" :refer [EditorView]]"
                                   " [bare-edit.editor :as editor] bare-edit.spar.talk [clojure.string :as str])"
                                   " (:require-macros [cljs.core.async.macros :refer [go]]) (:use clojure.set))"
                                   " (def x #js {:a 1})")
                              :cljs))))
  (testing "a .cljc file is read for both platforms"
    (let [text "(ns a (:require #?(:clj [bare-edit.paths :as p] :cljs [bare-edit.editor :as e])))"]
      (is (= [:clj :cljs] (boundary/features "a.cljc")))
      (is (= '#{bare-edit.paths bare-edit.editor} (boundary/crossings "a.cljc" text))))))

(deftest prefix-lists
  (testing "both ways of writing a prefix list name each namespace in full"
    (is (= '#{bare-edit.editor bare-edit.steps clojure.string}
           (boundary/requires "(ns a (:require (bare-edit editor [steps :as s]) [clojure.string :as str]))" :clj)))
    (is (= '#{bare-edit.editor bare-edit.steps}
           (boundary/requires "(ns a (:require [bare-edit [editor :as e] steps]))" :clj))))
  (testing "a flag is no namespace, and a require the check cannot read fails with its file"
    (is (= '#{bare-edit.editor} (boundary/requires "(ns a (:require :reload [bare-edit.editor :as e]))" :clj)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"a\.clj: Cannot read the require 42"
                          (boundary/crossings "a.clj" "(ns a (:require 42))")))))

(deftest what-a-crossing-is
  (is (boundary/crossing? 'bare-edit.editor))
  (is (not (boundary/crossing? 'bare-edit.spar.talk)))
  (is (not (boundary/crossing? 'clojure.string)))
  (is (not (boundary/crossing? 'bare-editor.x))))

(deftest the-list-only-gets-shorter
  (let [allowed {"a.cljs" '#{bare-edit.editor bare-edit.steps}}]
    (testing "the crossings the list allows pass"
      (is (empty? (boundary/problems {"a.cljs" '#{bare-edit.editor bare-edit.steps}} allowed))))
    (testing "a crossing the list lacks fails, and so does one that is gone"
      (is (= [{:problem :gone :path "a.cljs" :ns 'bare-edit.steps}
              {:problem :new :path "b.clj" :ns 'bare-edit.paths}]
             (boundary/problems {"a.cljs" '#{bare-edit.editor} "b.clj" '#{bare-edit.paths}} allowed))))
    (testing "each problem says what to do"
      (is (= "a.cljs no longer requires bare-edit.steps. Remove it from spar/crossings.edn."
             (boundary/problem-text {:problem :gone :path "a.cljs" :ns 'bare-edit.steps}))))))
