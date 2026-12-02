(ns bare-edit.spar.seam
  "What BareEdit's server hands BareSpar, made for BareSpar's own tests.
  BareSpar's server half takes these from BareEdit, see [[bare-edit.spar.server]], so its
  tests make them as BareEdit does, with no namespace of the editor."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(defn resolver
  "A function from a project path to its canonical file under the folder `root`, or `nil`.
  It keeps to the project as BareEdit's server does: `nil` for a blank or absolute path,
  for `root` itself, and for a path that leads outside it through `..` or a symlink."
  [root]
  (let [root (fs/canonicalize root)]
    (fn [rel]
      (when (and (string? rel) (not (str/blank? rel)) (not (fs/absolute? rel)))
        (let [file (fs/canonicalize (fs/path root rel))]
          (when (and (fs/starts-with? file root) (not= file root))
            file))))))
