(ns bare-edit.spar.documents
  "The kinds of document the assistant helps write, as data, and what is made from them.
  A document is Markdown with a fixed set of level-two sections. Its file, its headings
  and the prompts' description of its sections are all made from the kind's template."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.plan :as plan]
            [clojure.string :as str]))

(def exploration-template
  "The sections of an exploration document, in order, each `{:heading :holds :asks}`."
  [{:heading "The idea as first stated"
    :holds   "The developer's own words, as first written."
    :asks    []}
   {:heading "The problem"
    :holds   "The current restatement of the problem. It changes as the exploration goes on."
    :asks    ["What problem does this solve, without naming the solution?"
              "What happens today, without it?"]}
   {:heading "Who has it, and when"
    :holds   "Who has the problem, in which situation, and how often."
    :asks    ["Who has this problem, and when does it hurt?"
              "Why now?"]}
   {:heading "Assumptions"
    :holds   "Each with a status: open, defended or dropped, and the reason when dropped."
    :asks    ["What must be true for this to work?"
              "Which of these have you checked, and how?"
              "What would make it fail?"]}
   {:heading "Alternatives"
    :holds   "Including doing nothing. Each with what it gives and what it gives up."
    :asks    ["What would doing nothing cost?"
              "What is the smallest version?"
              "What exists already?"]}
   {:heading "Unknowns"
    :holds   "Each with the cheapest way to resolve it, and the answer once there is one."
    :asks    ["What do we not know yet that could change the decision?"]}
   {:heading "Tensions"
    :holds   "Goals that pull against each other."
    :asks    ["Which goals pull against each other, and when?"]}
   {:heading "Decisions"
    :holds   "Each choice with its reason and the alternatives rejected."
    :asks    ["What has been decided, and why?"]}
   {:heading "Parked"
    :holds   "Side ideas, kept for later."
    :asks    []}
   {:heading "Open questions"
    :holds   "Questions the developer still has to answer."
    :asks    []}])

(def acceptance-heading
  "The heading of the spec's section that says how to check the work is done."
  "Acceptance")

(def spec-template
  "The sections of a spec, in order, each `{:heading :holds :asks}`."
  [{:heading "Purpose"
    :holds   "The problem, and who has it."
    :asks    ["What problem does this solve, and for whom?"
              "Why now?"]}
   {:heading "Scope and non-goals"
    :holds   "What it does, and what it will not do."
    :asks    ["What is in, and what is explicitly out?"
              "Which parked ideas stay out?"]}
   {:heading "Glossary"
    :holds   "The domain words, each with one meaning."
    :asks    ["Which words could be read two ways?"
              "Is each word used with one meaning throughout?"]}
   {:heading "Data"
    :holds   "Three example values of the core data, in EDN, before any function."
    :asks    ["What are three example values of the core data?"
              "Which keys are required, and which optional?"
              "What does an invalid value look like?"]}
   {:heading "Behaviour"
    :holds   "What it does, in prose, part by part."
    :asks    ["What happens, step by step, in each part?"
              "What does each vague word mean here, such as fast, simple or handles errors?"]}
   {:heading "Failure modes"
    :holds   "What can go wrong, and what happens then."
    :asks    ["What can go wrong?"
              "What does the user see then, and what is kept?"]}
   {:heading "Decisions"
    :holds   "Each choice, its reason, and the options rejected."
    :asks    ["What was chosen, and why not the alternatives?"]}
   {:heading acceptance-heading
    :holds   "What \"done\" means, as statements that can be checked."
    :asks    ["How would you check that each part works?"]}
   {:heading "Open questions"
    :holds   "What is still unclear, or accepted as a risk."
    :asks    ["What is still unclear?"
              "Which open question is accepted as a risk?"]}])

(def exploration-checks
  "The readiness checks of an exploration, in order: when each holds, it is done."
  ["The problem statement is stable"
   "Each assumption is defended or dropped"
   "Each unknown is resolved or accepted as a risk"
   "The alternatives include doing nothing, and the developer can say why not"])

(def spec-checks
  "The readiness checks of a spec, in order: when each holds, it is done."
  ["No section is still empty"
   "No vague words are left in Behaviour"
   "Each Glossary word has one meaning, and is used that way"
   "Data has example values for the core data"
   "Each part of Behaviour has at least one Acceptance statement"
   "Each Failure mode says what happens then"
   "Each Decision has its reason and the options rejected"
   "Open questions is empty, or each one left is marked as an accepted risk"])

(def ingredient-groups
  "The subheadings of a plan's Ingredients, in order, each `{:heading :holds}`."
  [{:heading "Libraries"     :holds "the dependencies the steps need, new or already there"}
   {:heading "Code to reuse" :holds "the namespaces and functions the steps build on"}
   {:heading "New"           :holds "the namespaces, files, data shapes and operations the steps add"}])

(def plan-template
  "The sections of a plan, in order, each `{:heading :holds :asks}`.
  A section whose body starts with level-three headings has them as `:subheadings`.
  Steps is one section, each step a list item, see [[bare-edit.spar.plan/steps]]."
  [{:heading "Goal"
    :holds   "What the developer has when the plan is done, in a sentence or two."
    :asks    ["What do you have when it is done?"]}
   {:heading     "Ingredients"
    :holds       (str "What the steps draw on, as lists of names under three subheadings: "
                      (str/join "; " (map #(str (:heading %) ", " (:holds %)) ingredient-groups))
                      ".")
    :asks        ["What does this step need?"]
    :subheadings (mapv :heading ingredient-groups)}
   {:heading plan/steps-heading
    :holds   (str "The steps in the order they are built, each a list item: its number and name in bold, "
                  "the name saying what to do, its status in brackets, " (plan/statuses-text)
                  ", then a line under it that says how to check it is done.")
    :asks    ["Which do you build first?"
              "How will you see that this step is done?"]}])

(def plan-checks
  "The readiness checks of a plan, in order: when each holds, it is ready to build from."
  ["Every Acceptance statement of the spec is covered by a step"
   "The first step runs end to end"
   "Each step says how to check it is done"
   "Each step can be built and checked in a session"
   "Every ingredient is used by a step"])

(def blind-spots-heading
  "The heading of the section that lists the blind spots the developer dismissed."
  "Blind spots")

(def ^:private blind-spots-section
  "The section every kind of document ends with, which only Find blind spots adds to.
  It is `:optional?`: a document without it is still of its kind."
  {:heading   blind-spots-heading
   :holds     (str "The blind spots the developer dismissed, one line each, such as "
                   "\"- Concurrency: dismissed\". Only Find blind spots adds to it, so leave it as it is.")
   :asks      []
   :optional? true})

(def kinds
  "The kinds of document, by kind. Each is a map of:
  
  - `:title`, the level-one heading of a new document
  - `:a-noun`, how a sentence names a document of the kind, with its article
  - `:default-path`, the path the question for a new document starts with
  - `:template`, its sections in order, each `{:heading :holds :asks}`, the last one the
    optional Blind spots
  - `:checks`, its readiness checks in order, each a sentence
  - `:starts-from`, for a kind whose new document may start from another kind's, that kind
  - `:first-words`, for such a kind, the developer's words that open the talk on a new
    document started from the other, in place of a call that proposes what fills it"
  {:exploration {:title        "Exploration"
                 :a-noun       "an exploration"
                 :default-path "docs/exploration.md"
                 :template     (conj exploration-template blind-spots-section)
                 :checks       exploration-checks}
   :spec        {:title        "Spec"
                 :a-noun       "a spec"
                 :default-path "docs/spec.md"
                 :template     (conj spec-template blind-spots-section)
                 :checks       spec-checks
                 :starts-from  :exploration}
   :plan        {:title        "Plan"
                 :a-noun       "a plan"
                 :default-path "docs/plan.md"
                 :template     (conj plan-template blind-spots-section)
                 :checks       plan-checks
                 :starts-from  :spec
                 :first-words  "What are the building blocks?"}})

(defn passed-over-text
  "The sentences that say why Start did not continue the Markdown file `path` at once.
  It lacks sections of the kind `kind`, so it may be continued as one, or a new one started."
  [kind path]
  (let [a-noun (get-in kinds [kind :a-noun])]
    (str path " does not have the sections of " a-noun ". Continue it as " a-noun ", or start a new one.")))

(defn closed-text
  "The sentence that says the Markdown file `path` was not continued, as it is no longer open."
  [path]
  (str path " is no longer open, so it was not continued."))

(defn template
  "The sections of a document of the kind `kind`, in order."
  [kind]
  (get-in kinds [kind :template]))

(defn headings
  "The section headings of a document of the kind `kind`, in order."
  [kind]
  (mapv :heading (template kind)))

(defn required-headings
  "The headings of the sections every document of the kind `kind` has, in order.
  An `:optional?` section is left out. They are what a model's edit may name, since only
  BareSpar writes an optional section."
  [kind]
  (mapv :heading (remove :optional? (template kind))))

(defn of-kind?
  "Whether the Markdown text `text` has every section of the kind `kind`, judged by its headings.
  An `:optional?` section may be missing."
  [kind text]
  (every? #(anchors/section-range (str text) %) (required-headings kind)))

(defn markdown
  "The text of a new document of the kind `kind`.
  It holds the kind's title, then each section as an empty level-two heading, in order,
  with its empty `:subheadings` under it."
  [kind]
  (str "# " (get-in kinds [kind :title]) "\n\n"
       (str/join "\n" (for [{:keys [heading subheadings]} (template kind)]
                        (str "## " heading "\n"
                             (apply str (map #(str "\n### " % "\n") subheadings)))))))

(defn sections-text
  "The sections of a document of the kind `kind`, described for a prompt, one line each."
  [kind]
  (str/join "\n"
            (for [{:keys [heading holds asks]} (template kind)]
              (str "- " heading ": " holds
                   (when (seq asks)
                     (str " Questions: " (str/join " " asks)))))))

(defn first-words
  "The developer's words that open the talk on a new document of the kind `kind`, or `nil`.
  They are sent when it starts from another kind's document. With `nil`, a call proposes
  what fills it instead."
  [kind]
  (get-in kinds [kind :first-words]))

(defn checks
  "The readiness checks of a document of the kind `kind`, in order."
  [kind]
  (get-in kinds [kind :checks]))

(defn checks-text
  "The readiness checks of a document of the kind `kind`, for a prompt, one line each."
  [kind]
  (str/join "\n" (map #(str "- " %) (checks kind))))

(defn readiness
  "The readiness of a document of the kind `kind`, from the model's `answers`.
  It is every check of the kind, in order, as `{:check :holds}`, and a check holds only
  when one of the `answers` says so."
  [kind answers]
  (let [held (set (map :check (filter :holds answers)))]
    (mapv (fn [c] {:check c :holds (contains? held c)}) (checks kind))))

(def not-needed
  "The text of a section the developer has marked as not needed in this document."
  "Not needed.")

(defn- section-state
  "The state of the section body `body`: `:empty`, `:not-needed` or `:filled`.
  Its subheadings are not counted, so a body of only subheadings is empty."
  [body]
  (let [body (str/trim (str/replace body #"(?m)^###.*$" ""))]
    (cond
      (str/blank? body) :empty
      (= (str/lower-case not-needed) (str/lower-case body)) :not-needed
      :else :filled)))

(defn progress
  "The state of each section of the kind `kind` in the Markdown text `text`, in order.
  Each is `{:section/heading :section/state}`, the state `:empty`, `:not-needed` or
  `:filled`. A section `text` does not have is left out, and so is an `:optional?` one."
  [kind text]
  (let [text (str text)]
    (vec (for [heading (required-headings kind)
               :let [at (anchors/section-range text heading)]
               :when at]
           {:section/heading heading :section/state (section-state (apply subs text at))}))))
