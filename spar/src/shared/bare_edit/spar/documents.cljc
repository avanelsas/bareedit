(ns bare-edit.spar.documents
  "The kinds of document the assistant helps write, as data, and what is made from them.
  A document is Markdown with a fixed set of level-two sections. The headings are fixed
  words, because the assistant's suggestions name a section to say where they go. A kind
  is data, see [[kinds]]. The Markdown file of a new document, the list of headings the
  model may name, and the description of the sections in its prompts are all made from
  the kind's template, so they cannot drift apart."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.plan :as plan]
            [clojure.string :as str]))

(def exploration-template
  "The sections of an exploration document, in order.
  Each is `{:heading :holds :asks}`: its heading, what it holds, and the questions that
  guide what to explore in it. The assistant uses the questions to tell which areas are
  untouched or thin."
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
  "The heading of the spec's section that says how to check the work is done.
  What next sends this section, so its name is here once, and [[spec-template]] uses it."
  "Acceptance")

(def spec-template
  "The sections of a spec, in order.
  Each is `{:heading :holds :asks}`, as in [[exploration-template]]. The questions carry
  what is particular to a spec: example values before behaviour, what a vague word means,
  and why an option was rejected."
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
   "The alternatives include \"do nothing\" and the developer can say why not"])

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

(def plan-template
  "The sections of a plan, in order.
  Each is `{:heading :holds :asks}`, as in [[exploration-template]]. Steps is one section,
  each step a list item, so a plan can have as many steps as the work needs, see
  [[bare-edit.spar.plan/steps]]."
  [{:heading "Goal"
    :holds   "What the plan delivers, in a sentence or two, from the spec's Purpose."
    :asks    ["What does done look like for the whole plan?"]}
   {:heading plan/steps-heading
    :holds   (str "The steps in order, each a list item: its number and name in bold, its status in brackets, "
                  (plan/statuses-text) ", then on lines under it what it delivers, the Acceptance "
                  "statements it covers, how to check it is done, and its unknowns.")
    :asks    ["What is the riskiest or least known part?"
              "What is the smallest thing that runs end to end?"
              "How would you check that this step is done?"]}
   {:heading "Risks"
    :holds   "Unknowns that span steps, and how each will be found out."
    :asks    ["What could make a later step fail or change?"]}
   {:heading "Decisions"
    :holds   "Why the steps are in this order, and the orders rejected."
    :asks    ["Why this step first?"]}
   {:heading "Parked"
    :holds   "Ideas that came up while working, kept for later."
    :asks    ["Is this in the spec, or a detour?"]}
   {:heading "Open questions"
    :holds   "What is still unclear about the plan itself."
    :asks    ["What is unclear?"]}])

(def plan-checks
  "The readiness checks of a plan, in order: when each holds, it is ready to build from."
  ["Every Acceptance statement of the spec is covered by a step"
   "The first step is the riskiest or least known, or a walking skeleton"
   "Each step says how to check it is done"
   "Each unknown belongs to a step or to Risks"
   "The order of the steps has its reasons in Decisions"])

(def kinds
  "The kinds of document, by kind. Each is a map of:

  - `:title`, the level-one heading of a new document
  - `:a-noun`, how a sentence names a document of the kind, with its article
  - `:default-path`, the path the question for a new document starts with
  - `:template`, its sections in order, each `{:heading :holds :asks}`
  - `:checks`, its readiness checks in order, each a sentence
  - `:starts-from`, for a kind whose new document may start from another kind's, that kind

  These are all that differ by kind of document. What differs by assistant, its name and
  its opening note, is in [[bare-edit.spar.assistants/assistants]]."
  {:exploration {:title        "Exploration"
                 :a-noun       "an exploration"
                 :default-path "docs/exploration.md"
                 :template     exploration-template
                 :checks       exploration-checks}
   :spec        {:title        "Spec"
                 :a-noun       "a spec"
                 :default-path "docs/spec.md"
                 :template     spec-template
                 :checks       spec-checks
                 :starts-from  :exploration}
   :plan        {:title        "Plan"
                 :a-noun       "a plan"
                 :default-path "docs/plan.md"
                 :template     plan-template
                 :checks       plan-checks
                 :starts-from  :spec}})

(defn passed-over-text
  "The sentence that says why Start did not continue the Markdown file `path`.
  It is not a document of the kind `kind`, so a new one starts."
  [kind path]
  (str path " is not " (get-in kinds [kind :a-noun]) ". Its sections differ, so a new one starts."))

(defn of-kind?
  "Whether the Markdown text `text` has every section of the kind `kind`.
  A section is there when a suggestion could be placed in it, see
  [[bare-edit.spar.anchors/section-range]]. It is a guess from the headings. Start
  uses it only to decide whether to continue the document in the open tab, or to begin a
  new one from it, and says what it decided."
  [kind text]
  (every? #(anchors/section-range (str text) %) (map :heading (get-in kinds [kind :template]))))

(defn template
  "The sections of a document of the kind `kind`, in order."
  [kind]
  (get-in kinds [kind :template]))

(defn headings
  "The section headings of a document of the kind `kind`, in order."
  [kind]
  (mapv :heading (template kind)))

(defn markdown
  "The text of a new document of the kind `kind`.
  It holds the kind's title, then each section as an empty level-two heading, in order."
  [kind]
  (str "# " (get-in kinds [kind :title]) "\n\n"
       (str/join "\n" (map #(str "## " (:heading %) "\n") (template kind)))))

(defn sections-text
  "The sections of a document of the kind `kind`, described for a prompt.
  There is one line per section, with its heading, what it holds and its guiding
  questions."
  [kind]
  (str/join "\n"
            (for [{:keys [heading holds asks]} (template kind)]
              (str "- " heading ": " holds
                   (when (seq asks)
                     (str " Questions: " (str/join " " asks)))))))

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
  It is every check of the kind, in order, as `{:check :holds}`. `answers` are the
  `{:check :holds}` a review returned. A check holds only when an answer for it says so,
  so a check the model left out is open, and the verdict cannot skip it."
  [kind answers]
  (let [held (set (map :check (filter :holds answers)))]
    (mapv (fn [c] {:check c :holds (contains? held c)}) (checks kind))))
