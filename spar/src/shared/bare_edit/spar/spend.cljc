(ns bare-edit.spar.spend
  "What a call to the model spent, as a value to record.
  A spend holds the tokens a call used and the settings it was made with, the facts that
  cannot be found again later. Its cost is derived from them when it is read, at the prices
  of that moment, so it is never stored."
  (:require [bare-edit.spar.talk :as talk]
            [clojure.set :as set]))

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

(defn- prices-of
  "The prices of the spend `spend` in `providers`, the provider entries by name, or `nil`.
  They are found as [[bare-edit.spar.talk/prices-for]] finds them, for the model the spend
  asked for."
  [providers {:spend/keys [provider asked model]}]
  (some-> (get-in providers [provider :prices]) (talk/prices-for asked model)))

(defn cost
  "The cost of the spends `spends` at the prices in `providers`, the provider entries by name.
  Returns `{:dollars :partial?}`, see [[bare-edit.spar.talk/total]]: `:dollars` is `nil`
  when no spend has prices, and `:partial?` says some tokens had none."
  [providers spends]
  (or (talk/total (for [s spends] (talk/priced (:spend/usage s) (prices-of providers s))))
      {:dollars nil :partial? true}))

(defn- cache-share
  "The share of the input tokens of `usage` read from the cache, or `nil` with no input."
  [usage]
  (let [in (talk/input-tokens usage)]
    (when (pos? in)
      (double (/ (get usage :cache-read 0) in)))))

(defn totals
  "The totals of the spends `spends`, one for each assistant, role and model that answered.
  Each is `{:total/assistant :total/role :total/model :total/calls :total/usage
  :total/cache-share :total/dollars :total/partial?}`, the costiest first. The cost is at
  the prices in `providers`, the provider entries by name, see [[cost]]."
  [providers spends]
  (->> (group-by (juxt :spend/assistant :spend/role :spend/model) spends)
       (map (fn [[[assistant role model] group]]
              (let [usage (apply merge-with + {} (map :spend/usage group))
                    {:keys [dollars partial?]} (cost providers group)]
                {:total/assistant   assistant
                 :total/role        role
                 :total/model       model
                 :total/calls       (count group)
                 :total/usage       usage
                 :total/cache-share (cache-share usage)
                 :total/dollars     dollars
                 :total/partial?    partial?})))
       (sort-by (comp - #(or % 0) :total/dollars))))

(def gap-kinds
  "The kinds of gap between two talk calls, in order, each `{:kind :below :words}`.
  `:below` is the milliseconds a gap of the kind lasts less than, `nil` for no limit, and
  `:words` names the kind. The cache keeps a call's tokens 5 minutes, or an hour, so these
  decide which pays."
  [{:kind :gaps/under-5-minutes :below (* 5 60 1000)  :words "under 5 minutes"}
   {:kind :gaps/under-an-hour   :below (* 60 60 1000) :words "5 minutes to an hour"}
   {:kind :gaps/over-an-hour    :below nil            :words "over an hour"}])

(defn- gap-kind
  "The kind of the gap of `ms` milliseconds, see [[gap-kinds]]."
  [ms]
  (some (fn [{:keys [kind below]}] (when (or (nil? below) (< ms below)) kind)) gap-kinds))

(defn gaps
  "How long the developer paused between talk calls in `spends`, counted for each assistant.
  Each is `{:gaps/assistant}` with a count for each of the [[gap-kinds]]. The calls of one
  assistant are taken in time order, as if one talk, so the counts are approximate."
  [spends]
  (for [[assistant talks] (sort-by key (group-by :spend/assistant (filter #(= :talk (:spend/role %)) spends)))
        :let [times (sort (map (comp inst-ms :spend/at) talks))]]
    (merge (zipmap (map :kind gap-kinds) (repeat 0))
           {:gaps/assistant assistant}
           (frequencies (map (comp gap-kind -) (rest times) times)))))
