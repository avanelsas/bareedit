(ns bare-edit.spar-host
  "BareEdit's side of the seam with BareSpar in the browser.
  BareSpar sees the files it watches as texts, never as the editor's states, and this is
  where BareEdit reads those texts out of its buffers, see [[documents]]."
  (:require [bare-edit.editor :as editor]
            [bare-edit.spar.session :as session]))

(defn documents
  "The texts of the files BareSpar's session wants to see, as they are in the state `s` now.
  Returns `{file {:text}}`, with the session's document as `:document`, for each file of
  [[bare-edit.spar.session/wanted]]. A file that no tab holds is left out. Without a
  session, it is empty. It reads the editor's buffers through `session/file-state` until
  BareSpar's steps stop reading the editor's state, and then that reading moves here."
  [s]
  (if-let [a (:assistant s)]
    (into {}
          (for [file (sort-by str (session/wanted a))
                :let [state (session/file-state s file)]
                :when state]
            [file {:text (editor/text state)}]))
    {}))
