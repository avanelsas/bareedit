(ns bare-edit.spar.lenses
  "The lenses a review of code looks through, as data.
  A lens's entries are its one definition: the prompt asks them, a point names one, and
  the pane shows them, so the developer reads what the model is asked."
  (:require [bare-edit.spar.principles :as principles]
            [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(def lenses
  "The lenses, in the order the pane lists them. Each is a map of:

  - `:lens`, its key, and `:word`, what is typed after `review` to choose it
  - `:title`, its heading, and `:against`, its name in a sentence
  - `:prompt`, the file in `spar/resources/spar/` that opens its prompt
  - `:asks`, its entries, `{:name :asks}`, with `:principle` true for a design principle"
  [{:lens :principles :word "principles" :title "Clojure principles" :against "the Clojure principles"
    :prompt "coding-review-principles.txt"
    :asks (into (vec (for [{:keys [name means]} principles/principles]
                       {:name name :asks means :principle true}))
                [{:name "Idioms"
                  :asks "Clojure written as Clojure is written: seq over (not (empty? x)), some->, destructuring, threading where it reads better, ! on a name with side effects, ? on a predicate"}
                 {:name "Names"
                  :asks "names that say what a thing is, not names that mislead, say too little, or name a place"}])}
   {:lens :bugs :word "bugs" :title "bugs" :against "common bugs"
    :prompt "coding-review-bugs.txt"
    :asks [{:name "Inputs not handled"
            :asks "nil, an empty collection, a missing key, a value at the edge of a range"}
           {:name "Off by one"
            :asks "a range or an index one too far or too short, a wrong comparison"}
           {:name "Laziness"
            :asks "a lazy sequence that escapes with-open or a binding, side effects in map or for that may never run"}
           {:name "Side effects in swap!"
            :asks "an effect inside swap!, which may run it more than once"}
           {:name "Equality"
            :asks "= on doubles, contains? on a vector, get on a list"}
           {:name "Exceptions"
            :asks "exceptions caught and dropped, or thrown where the caller cannot expect them"}
           {:name "Resources"
            :asks "resources opened and not closed"}
           {:name "Shared state"
            :asks "state shared between threads without a reason to be safe"}]}])

(def default-lens
  "The lens a review looks through when no word names one."
  :principles)

(defn by-word
  "The lens the word `word` chooses, or `nil` when no lens has that word."
  [word]
  (first (filter #(= word (:word %)) lenses)))

(defn lens
  "The lens with the key `k`."
  [k]
  (first (filter #(= k (:lens %)) lenses)))

(defn words
  "The words that choose a lens, in order."
  []
  (keep :word lenses))

(defn names
  "The names of the entries of the lens `l`, which a point of its review may give as its `why`."
  [l]
  (mapv :name (:asks l)))

(defn asks-text
  "The entries of the lens `l` other than design principles, as a Markdown list."
  [l]
  (str/join "\n" (for [{:keys [name asks principle]} (:asks l) :when (not principle)]
                   (str "- " name ": " asks "."))))

(defn names-text
  "The names of the entries of the lens `l`, as a phrase, such as `simplicity, ... and names`."
  [l]
  (words/series (map str/lower-case (names l)) "and"))

(defn practices
  "The names of the practices of the stage `stage`, its checks that are not design principles."
  [stage]
  (if (= :coding stage)
    (mapv :name (remove :principle (:asks (lens :principles))))
    (mapv :name (get principles/practices stage))))

