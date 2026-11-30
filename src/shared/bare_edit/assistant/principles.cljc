(ns bare-edit.assistant.principles
  "The design principles of Clojure, and the practices of each stage, as data.
  The principles are the identity of the language, so every assistant measures its work
  against them. They are defined here once: each has a name, what it means, and the sign
  that it is broken at each stage of the work, an exploration, a spec, a plan or code.
  Every system prompt opens with the part for its stage, see [[block]]. A practice is a
  check of one stage that is not a principle, such as Hammock or Risk first. A point of a
  review names one principle or practice of its stage, see [[labels]]."
  (:require [clojure.string :as str]))

(def stages
  "The stages of the work, in order.
  Each assistant names its stage, see [[bare-edit.assistants/stage]]."
  [:exploration :spec :plan :coding])

(def principles
  "The design principles of Clojure, in the order every prompt lists them. Each is a map of:

  - `:name`, how a point of a review names it
  - `:means`, what it is, in one sentence, without its full stop
  - `:signs`, by stage, the sign that it is broken there. A stage with no sign uses
    `:means` alone."
  [{:name  "Simplicity"
    :means "Choose what is simple, one concept doing one thing, over what is easy, near at hand or familiar"
    :signs {:exploration "an option chosen because it is near at hand, such as a library or a habit"
            :spec        "a choice made because it is familiar"
            :coding      "a familiar or clever construct where a plainer one would do"}}
   {:name  "Decomplecting"
    :means "Things that change for different reasons are kept apart"
    :signs {:exploration "two problems in one problem statement, or two goals written as one"
            :spec        "policy and mechanism, or what and when, in one part or one data shape"
            :plan        "two changes in one step, or one change split across steps that cannot be checked apart"
            :coding      "policy and mechanism, what and when, I/O and transformation, or validation and use in one function"}}
   {:name  "Values not places"
    :means "Information is an immutable value, not a location that is updated"
    :signs {:exploration "things that get updated, where facts that are recorded would do"
            :spec        "data as objects that change in place, or state hidden in a component"
            :coding      "an atom, mutation or state in a closure, where a value passed along would do"}}
   {:name  "Composition over inheritance"
    :means "Small parts that each do one thing are combined, not hierarchies that share behaviour"
    :signs {:exploration "one big thing where small independent parts would combine"
            :spec        "a type hierarchy or a framework where plain data and small functions would compose"
            :coding      "a hierarchy, record or protocol where a function and a map would do"}}
   {:name  "Transparency"
    :means "What a thing does can be seen from what it says and the data it holds"
    :signs {:exploration "an assumption left unsaid"
            :spec        "a hidden default or an implicit rule"
            :coding      "behaviour that the code does not show, such as a hidden default, a dynamic var or a side effect its name does not reveal"}}
   {:name  "Epochal time"
    :means "An identity is a succession of values over time, and each reader sees one value"
    :signs {:exploration "change, without saying what changes, when, and who sees which version"
            :spec        "behaviour that depends on change, without saying what changes, when, and who sees which version"
            :coding      "a reader that can see a change half made, or state read at two moments as if it were one"}}
   {:name  "Data over functions over macros"
    :means "Data where data will do, a function where it will not, a macro only when nothing else can"
    :signs {:exploration "mechanisms described before the information they work on"
            :spec        "behaviour described before the data, or rules written as steps that could be data"
            :plan        "data shapes settled after the code that uses them"
            :coding      "a macro where a function would do, or a function where data would do"}}])

(def practices
  "The practices of the stages with a document, by stage, in the order a review prompt lists them.
  Each is `{:name :sign}`: how a point of a review names it, and the sign that it is not
  followed. A practice is a check of that stage that is not a principle. The practices of
  code are entries of a lens, see [[bare-edit.assistant.lenses/lenses]]."
  {:exploration [{:name "Problem before solution" :sign "the document describes a feature, not a problem, or all alternatives answer the same feature"}
                 {:name "Trade-offs" :sign "an alternative lists what it gives, not what it gives up"}
                 {:name "Hammock" :sign "parts that look decided but were never thought through: no failure cases, no \"do nothing\", an unknown treated as known"}
                 {:name "Loose ends" :sign "assumptions with no status, unknowns with no way to resolve them"}
                 {:name "Vague words" :sign "\"fast\", \"simple\" or \"better\" without a measure"}
                 {:name "Missing pieces" :sign "no \"do nothing\", or nobody named who has the problem"}
                 {:name "Contradictions" :sign "two sections that disagree"}]
   :spec        [{:name "Problem before solution" :sign "the Purpose describes a feature, not a problem"}
                 {:name "Trade-offs" :sign "a decision lists what it gives, not what it gives up or the options rejected"}
                 {:name "Hammock" :sign "parts that look decided but were never thought through: no failure modes, an open question treated as settled"}
                 {:name "Glossary" :sign "a word used with two meanings, or missing from the Glossary"}
                 {:name "Vague words" :sign "\"fast\", \"simple\" or \"handles errors\" without a measure"}
                 {:name "Untested behaviour" :sign "behaviour with no Acceptance statement"}
                 {:name "Contradictions" :sign "two sections that disagree"}]
   :plan        [{:name "Risk first" :sign "the first step is not the riskiest or least known part, so a wrong assumption would show late"}
                 {:name "Walking skeleton" :sign "nothing runs end to end until late, so the parts are not tried together"}
                 {:name "Size" :sign "a step too large to finish and check in a session or two"}
                 {:name "Coverage" :sign "an Acceptance statement of the spec that no step covers, or a step that covers none"}
                 {:name "Checks" :sign "a step that does not say how to check it is done"}
                 {:name "Unknowns" :sign "an unknown that belongs to no step and is not in Risks"}
                 {:name "Order" :sign "an order with no reason in Decisions, or a step that depends on a later one"}]})

(def ^:private stage-words
  "How a sentence names each stage, as in \"In a spec, watch for\"."
  {:exploration "an exploration" :spec "a spec" :plan "a plan" :coding "code"})

(def ^:private question-decisions
  "How a spec and a plan use the principles."
  (str "Use them to question each decision: when a choice bends one, ask what it gives and what it costs. "
       "A principle says what to question, not what to decide: when the answer is a design choice, "
       "ask it, and leave the choice to the developer."))

(def ^:private uses
  "How the assistant of each stage uses the principles, one sentence or two."
  {:exploration "Use them to widen the thinking and to ask, never to judge or to steer to an answer. Name a principle when a question comes from it."
   :spec        question-decisions
   :plan        (str question-decisions " The plan builds the spec's design, so its steps carry the spec's choices.")
   :coding      "Use them to help the developer think about their code. Name the principle when a question comes from it."})

(defn names
  "The names of the principles, in order."
  []
  (mapv :name principles))

(defn line
  "The line of a prompt for the principle `p` at the stage `stage`.
  It holds the name, what the principle means, and its sign at that stage when it has one."
  [p stage]
  (str "- " (:name p) ": " (:means p) "."
       (when-let [sign (get-in p [:signs stage])]
         (str " In " (get stage-words stage) ", watch for " sign "."))))

(defn block
  "The opening of every system prompt at the stage `stage`, one of [[stages]].
  It names the principles with what each means and its sign at that stage, says how the
  stage uses them, and that a principle bent on purpose is the developer's decision."
  [stage]
  (str "# The design principles of Clojure\n\n"
       "Everything here is measured against the design principles of Clojure. They are the "
       "identity of the language, and of what the developer builds with it.\n\n"
       (str/join "\n" (map #(line % stage) principles))
       "\n\n" (get uses stage) "\n\n"
       "A choice that bends a principle on purpose, with its reason in the document's Decisions "
       "or in a code comment, is the developer's decision. Do not raise it again."))

(defn practices-text
  "The practices of the stage `stage` for a prompt, one line each.
  Each line is a list item: the practice's name, then the sign that it is not followed."
  [stage]
  (str/join "\n" (for [{:keys [name sign]} (get practices stage)]
                   (str "- " name ": " sign "."))))

(defn labels
  "The names a point of a review at the stage `stage` may give as its `why`.
  They are the principles, then the stage's practices."
  [stage]
  (into (names) (map :name) (get practices stage)))

(defn scorecard
  "How a document stands against every principle, from the model's `answers`.
  It is every principle, in order, as `{:principle :state :note}`. `:state` is `:holds`,
  `:bent` when the document does not follow it and its Decisions give the reason, or
  `:concern` when it does not and no reason is given. `answers` are the
  `{:principle :state :note}` a review returned, the state a string. A principle the model
  left out is a concern, so the verdict cannot skip it."
  [answers]
  (let [by-name (into {} (map (juxt :principle identity)) answers)]
    (mapv (fn [n]
            (if-let [{:keys [state note]} (by-name n)]
              {:principle n :state (keyword state) :note (str note)}
              {:principle n :state :concern :note ""}))
          (names))))

(defn open?
  "Whether the item `item` of a [[scorecard]] keeps a document from done: a concern."
  [item]
  (= :concern (:state item)))

