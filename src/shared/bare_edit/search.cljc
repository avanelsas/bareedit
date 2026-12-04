(ns bare-edit.search
  "Finding text, as pure functions that the editor, the server and the demo share.
  A query is `{:text :case :regexp :word}`. Each line is searched on its own."
  (:require [clojure.string :as str]))

(def max-matches
  "How many matching lines a search of the project gives at most."
  500)

(def max-line-length
  "How many characters of a matching line a search of the project gives back."
  200)

(def ^:private special
  #"[\\^$.|?*+()\[\]{}/]")

(defn- escape
  "The text `s` as a regular expression that matches exactly `s`."
  [s]
  (str/replace s special #(str "\\" %)))

(def blank-query
  "The query with no text and every option off."
  {:text "" :case false :regexp false :word false})

(defn query?
  "Whether `q` is a query: a map with the keys of [[blank-query]], text and three booleans."
  [q]
  (and (map? q) (string? (:text q)) (every? #(boolean? (get q %)) [:case :regexp :word])))

(defn pattern
  "The compiled pattern of the query `q`, as `{:pattern re}`, or `nil` when its text is empty.
  A regular expression that does not compile gives `{:problem sentence}`. It follows the
  rules of the platform it runs on."
  [{:keys [text case regexp word]}]
  (when (seq text)
    (let [source (cond->> (if regexp text (escape text))
                   word (#(str "\\b(?:" % ")\\b")))]
      (try {:pattern #?(:clj  (java.util.regex.Pattern/compile
                               source (if case 0 (bit-or java.util.regex.Pattern/CASE_INSENSITIVE
                                                         java.util.regex.Pattern/UNICODE_CASE)))
                        :cljs (js/RegExp. source (if case "g" "gi")))}
           (catch #?(:clj Exception :cljs :default) _
             {:problem "The regular expression is not valid."})))))

(defn line-ranges
  "The places in `line` where `re`, a pattern of [[pattern]], matches, as `[from to]` pairs.
  A match of no characters is left out. Two searches must not share `re` at once."
  [re line]
  #?(:clj  (let [m (re-matcher re line)]
             (loop [found []]
               (if (.find m)
                 (recur (cond-> found (< (.start m) (.end m)) (conj [(.start m) (.end m)])))
                 found)))
     :cljs (do (set! (.-lastIndex re) 0)
             (loop [found []]
               (if-let [m (.exec re line)]
                 (let [from (.-index m)
                       to   (+ from (count (aget m 0)))]
                   ;; a match of no characters would be found again at the same place
                   (when (= from to) (set! (.-lastIndex re) (inc to)))
                   (recur (cond-> found (< from to) (conj [from to]))))
                 ;; a search that finds nothing more leaves lastIndex at 0
                 found)))))

(defn found
  "The lines of `files`, `[path text]` pairs, where `re` matches, at most `limit` of them.
  Returns `{:matches :more}`: `{:path :line :text}` for each matching line, and whether lines
  past `limit` were left out. A lazy `files` is read only as far as needed."
  [re files limit]
  (let [hits (for [[path text] files
                   [i line]    (map-indexed vector (str/split-lines text))
                   :when (seq (line-ranges re line))]
               {:path path :line (inc i) :text line})
        [kept more] (split-at limit hits)]
    {:matches (vec kept) :more (boolean (seq more))}))

(defn excerpt
  "The line `text` of a match without its indentation, cut to [[max-line-length]] characters."
  [text]
  (let [shown (str/triml text)]
    (subs shown 0 (min max-line-length (count shown)))))

(defn search
  "The reply to the query `q` over `files`, `[path text]` pairs in the order to search them.
  It gives at most [[max-matches]] lines, each an [[excerpt]], or `{:problem sentence}`."
  [q files]
  (let [{re :pattern problem :problem} (pattern q)]
    (cond problem   {:problem problem}
          (nil? re) {:matches [] :more false}
          :else     (update (found re files max-matches) :matches
                            (partial mapv #(update % :text excerpt))))))
