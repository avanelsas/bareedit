(ns bare-edit.spar.spend
  "What a call to the model spent, as a value to record.
  A spend holds the tokens a call used and the settings it was made with, the facts that
  cannot be found again later. Its cost is derived from them when it is read, at the prices
  of that moment, so it is never stored."
  (:require [clojure.set :as set]))

(def ^:private result-keys
  "The keys of a call's result that a spend keeps, and the keys it keeps them under."
  {:usage       :spend/usage
   :model       :spend/model
   :stop-reason :spend/stop-reason
   :stopped     :spend/stopped})

(defn entry
  "The spend of a call made at `at`, or `nil` when the call used no tokens.
  The call is `{:assistant :recipe}`, as the page asked for it, and `used` is the provider
  entry as the call used it. `result` is what the call ended with, as
  `{:usage :model :stop-reason :stopped}`, and a key of it with no value is left out.
  `:spend/asked` is the model the entry names, and `:spend/model` the one that answered."
  [at {:keys [assistant recipe]} used result]
  (when (seq (:usage result))
    (merge {:spend/at        at
            :spend/assistant assistant
            :spend/role      recipe
            :spend/provider  (:name used)
            :spend/asked     (:model used)
            :spend/options   (:options used)
            :spend/stopped   false}
           (-> (into {} (remove (comp nil? val)) (select-keys result (keys result-keys)))
               (set/rename-keys result-keys)))))

(defn line
  "The spend `spend` as one line of EDN, ending with a newline."
  [spend]
  (binding [*print-namespace-maps* false]
    (str (pr-str spend) "\n")))
