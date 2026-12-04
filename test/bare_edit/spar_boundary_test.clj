(ns bare-edit.spar-boundary-test
  "Tests reading what a file requires, and that any crossing breaks the boundary."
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

(deftest any-crossing-breaks-the-boundary
  (testing "no crossing is no problem"
    (is (empty? (boundary/problems {}))))
  (testing "each crossing is a problem, in order"
    (is (= [{:path "a.cljs" :ns 'bare-edit.editor} {:path "a.cljs" :ns 'bare-edit.steps} {:path "b.clj" :ns 'bare-edit.paths}]
           (boundary/problems {"b.clj" '#{bare-edit.paths} "a.cljs" '#{bare-edit.steps bare-edit.editor}}))))
  (testing "each problem says what the rule is"
    (is (= "a.cljs requires bare-edit.editor. BareSpar may require only bare-edit.spar namespaces and libraries."
           (boundary/problem-text {:path "a.cljs" :ns 'bare-edit.editor})))))
