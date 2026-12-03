(ns bare-edit.spar-host
  "BareEdit's side of the seam with BareSpar in the browser, which joins the two.
  The editor's steps name what is BareSpar's in the `spar` namespace and dispatch it as
  one value, see [[bare-edit.steps/step]]. This namespace defines that one method: it hands
  each such event to [[bare-edit.spar.steps/step]], and adds to `[:spar/observe by]` the
  texts of the files BareSpar watches, see [[documents]]. It requires both sides, and
  neither requires it, so the page loads it, and so does every test that drives BareSpar.
  Without it, an event of BareSpar's has no method to go to, and says so.
  BareSpar sees the files it watches as texts, never as the editor's states, and this is
  where BareEdit reads those texts out of its buffers, see [[documents]]."
  (:require [bare-edit.editor :as editor]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.steps :as spar]
            [bare-edit.steps :as steps]))

(defn documents
  "The texts of the files BareSpar's session wants to see, as they are in the state `s` now.
  Returns `{file {:text}}`, with the session's document as `:document`, for each file of
  [[bare-edit.spar.session/wanted]]. A file that no tab holds is left out. Without a
  session, it is empty. It reads the editor's buffers through `session/file-state` until
  BareSpar's steps stop reading the editor's state, and then that reading moves here."
  [s]
  (if-let [a (session/of s)]
    (into {}
          (for [file (sort-by str (session/wanted a))
                :let [state (session/file-state s file)]
                :when state]
            [file {:text (editor/text state)}]))
    {}))

(defmethod steps/step ::steps/spar [r event]
  (spar/step r (cond-> event
                 (= :spar/observe (first event)) (conj (documents (:state r))))))
