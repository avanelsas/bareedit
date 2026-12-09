(ns bare-edit.spar.long-session-test
  "Tests that a long session stays quick: what a render computes, after thousands of edits.
  The bounds are generous, so a slow machine passes, but a return to computing every
  status from the first change does not."
  (:require [bare-edit.spar.pane :as pane]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.talk :as talk]
            [clojure.test :refer [deftest is]]))

(defn- long-session
  "A session with `n-sugg` pending suggestions and `n-changes` one-character edits after them."
  [n-sugg n-changes]
  (let [doc-length 4000]
    (merge talk/empty-session
           {:calls [{:t 0 :call/id 1 :call/recipe :talk :call/version 0 :call/document "" :call/from 1}]
            :replies [{:t 1 :reply/call 1 :reply/answered {:role :assistant :text ""} :reply/usage {}
                       :reply/stop-reason :end}]
            :talk [{:t 2 :turn/role :assistant :turn/call 1 :turn/move :ask :turn/text "x"}]
            :suggestions (vec (for [i (range n-sugg)]
                                {:t (+ 3 i) :suggestion/id (inc i) :suggestion/call 1 :suggestion/source :move
                                 :suggestion/section "A" :suggestion/path :document :suggestion/op :replace
                                 :suggestion/find "x" :suggestion/text "y" :suggestion/version 0
                                 :suggestion/at [(* i 100) (+ 5 (* i 100))]}))
            :changes (vec (for [v (range 1 (inc n-changes))]
                            {:t (+ 100 v) :change/path :document :change/version v :change/by :developer
                             :change/edits [[(+ doc-length v) (+ doc-length v) "x"]]}))})))

(deftest a-keystroke-in-a-long-session
  (let [a0 (long-session 30 5000)
        typed (fn [a v] (update a :changes conj {:t (+ 100 v) :change/path :document :change/version v :change/by :developer
                                                 :change/edits [[(+ 4000 v) (+ 4000 v) "x"]]}))
        render (fn [a] (doall (talk/pending a))
                 (session/marks a :document)
                 (pane/awaiting a)
                 (doall (map (fn [s] (talk/suggestion-status a s)) (:suggestions a))))
        _ (render a0)
        start (js/Date.now)
        _ (reduce (fn [a v] (let [a (typed a v)] (render a) a)) a0 (range 5001 5101))
        ms (/ (- (js/Date.now) start) 100.0)]
    (is (< ms 25) (str ms " ms per keystroke"))))

(deftest a-render-in-a-long-session
  (let [a (long-session 30 5000)
        render #(do (doall (talk/pending a))
                    (session/marks a :document)
                    (pane/awaiting a)
                    (doall (map (fn [s] (talk/suggestion-status a s)) (:suggestions a))))
        _ (render)
        start (js/Date.now)
        _ (dotimes [_ 10] (render))
        ms (/ (- (js/Date.now) start) 10.0)]
    (is (< ms 25) (str ms " ms per render"))))
