(ns avanelsas.bareedit
  "The namespace bbin runs for the jar from Clojars. It starts BareEdit."
  (:require [bare-edit.main :as main]))

(defn -main
  "Runs the `bareedit` command with the command-line arguments `args`.
  See [[bare-edit.main/-main]]."
  [& args]
  (apply main/-main args))
