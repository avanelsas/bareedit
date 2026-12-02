(ns bare-edit.spar.config
  "BareSpar's rules for its settings, as pure functions."
  (:require [clojure.walk :as walk]))

(defn same-entry?
  "Whether the provider entry `a` is the entry `b`, as a call carries it.
  Numbers are compared by value, since the browser has one kind of number: a price of
  `4.0` comes back from it as `4`."
  [a b]
  (let [plain (fn [x] (walk/postwalk #(if (number? %) (double %) %) x))]
    (= (plain a) (plain b))))
