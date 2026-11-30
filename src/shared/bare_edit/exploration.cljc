(ns bare-edit.exploration
  "The exploration document's template, as data, and what is made from it.
  An exploration document is Markdown with a fixed set of level-two sections. The headings
  are fixed words, because the assistant's suggestions name a section to say where they go.
  The Markdown file, the list of headings the model may name, and the description of the
  sections in its prompts are all made from [[template]], so they cannot drift apart."
  (:require [clojure.string :as str]))

(def template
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

(def headings
  "The section headings of [[template]], in order."
  (mapv :heading template))

(def title
  "The level-one heading at the top of a new exploration document."
  "Exploration")

(defn markdown
  "The text of a new exploration document.
  It holds [[title]], then each section as an empty level-two heading, in the order of
  [[template]]."
  []
  (str "# " title "\n\n"
       (str/join "\n" (map #(str "## " (:heading %) "\n") template))))

(defn sections-text
  "The sections described for a prompt.
  There is one line per section, with its heading, what it holds and its guiding
  questions."
  []
  (str/join "\n"
            (for [{:keys [heading holds asks]} template]
              (str "- " heading ": " holds
                   (when (seq asks)
                     (str " Questions: " (str/join " " asks)))))))
