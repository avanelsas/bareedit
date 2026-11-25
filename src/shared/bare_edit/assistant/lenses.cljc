(ns bare-edit.assistant.lenses
  "The lenses a review of code looks through, as data.
  A review looks through one lens at a time, chosen by the word typed after `review`. A
  lens is a row here: its word, its title, the file that opens its prompt, and what it
  asks, a list of entries each with a name and what it asks of the code. The entries are
  the one definition of the lens: the prompt lists them, a point of a review must name
  one of them, and the pane shows them, so what the developer reads is what the model is
  asked. A new lens is a new row, and a prompt file next to the others."
  (:require [clojure.string :as str]))

(def lenses
  "The lenses, in the order the pane lists them. Each is a map of:

  - `:lens`, its key, and `:word`, what is typed after `review` to choose it
  - `:title`, how the pane names it, as a heading
  - `:against`, how a sentence names it, as in \"Reviewing save! against common bugs\"
  - `:prompt`, the file that opens its prompt, in `resources/assistant/`, where
    `{{ASKS}}` stands for its entries, see [[asks-text]]
  - `:asks`, its entries, each `{:name :asks}`: the name a point gives as its `why`, and
    what it asks of the code"
  [{:lens :principles :word "principles" :title "Clojure principles" :against "the Clojure principles"
    :prompt "coding-review-principles.txt"
    :asks [{:name "Simplicity"
            :asks "one role for each thing, with nothing braided in for convenience"}
           {:name "Decomplecting"
            :asks "things that change for different reasons pulled apart: policy and mechanism, what and when, I/O and transformation, validation and use"}
           {:name "Values not places"
            :asks "values passed along, not atoms, mutation or state hidden in closures"}
           {:name "Composition over inheritance"
            :asks "small functions and plain maps composed, not hierarchies, records or protocols where a function would do"}
           {:name "Transparency"
            :asks "what the code does visible from what it says: its names, its docstrings, and data it can be read from"}
           {:name "Epochal time"
            :asks "identity, state and time kept apart: a value at a time, and change as a new value, not a place updated"}
           {:name "Data over functions over macros"
            :asks "data where data will do, a function where it will not, and a macro only when nothing else can"}
           {:name "Idioms"
            :asks "Clojure written as Clojure is written: seq over (not (empty? x)), some->, destructuring, threading where it reads better, ! on a name with side effects, ? on a predicate"}
           {:name "Names"
            :asks "names that say what a thing is, not names that mislead, say too little, or name a place"}]}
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
  "The entries of the lens `l`, described for a prompt, one line each.
  Each line is a list item: the entry's name, then what it asks of the code."
  [l]
  (str/join "\n" (for [{:keys [name asks]} (:asks l)] (str "- " name ": " asks "."))))

(defn names-text
  "The names of the entries of the lens `l`, as a phrase, such as `simplicity, ... and names`."
  [l]
  (let [ns (map str/lower-case (names l))]
    (if (< (count ns) 2)
      (apply str ns)
      (str (str/join ", " (butlast ns)) " and " (last ns)))))
