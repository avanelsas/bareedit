(ns bare-edit.spar.assistants
  "The assistants a session can be, as data, and the words made from them.
  BareSpar is BareEdit's sparring partner: it measures the work against the design
  principles of Clojure and only proposes, while the developer decides. It has one
  assistant for each stage from an idea to code, and a session's `:kind` is its assistant."
  (:require [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(def assistants
  "The assistants, by key. Each is a map of:

  - `:title`, its name, and `:stage`, the stage of the work it helps with
  - `:document`, the kind of document a document assistant is bound to
  - `:opening`, the kind of the note a new session opens with
  - `:levels?`, when its chat climbs [[bare-edit.spar.threads/levels]]
  - `:deps`, the project files that name the dependencies, sent with every call
  - `:documents`, the kinds of document its calls read, see [[document-paths]]"
  {:exploration {:title "Exploration assistant" :stage :exploration :document :exploration :opening :opening}
   :spec        {:title "Spec assistant"        :stage :spec        :document :spec        :opening :spec-opening}
   :plan        {:title "Plan assistant"        :stage :plan        :document :plan        :opening :plan-opening}
   :coding      {:title "Coding assistant"      :stage :coding                             :opening :coding-opening
                 :levels? true
                 :documents [:spec :plan]
                 :deps ["deps.edn" "bb.edn" "shadow-cljs.edn" "package.json"]}})

(defn stage
  "The stage of the work the assistant `assistant` helps with."
  [assistant]
  (get-in assistants [assistant :stage]))

(defn document
  "The kind of document the assistant `assistant` is bound to, or `nil`."
  [assistant]
  (get-in assistants [assistant :document]))

(defn document-paths
  "The documents the calls of the assistant `assistant` read, by kind, at their paths in `kinds`."
  [assistant kinds]
  (into {} (for [k (get-in assistants [assistant :documents])]
             [k (get-in kinds [k :default-path])])))

(defn levels?
  "Whether the chat of the assistant `assistant` climbs levels, as the coding assistant's does."
  [assistant]
  (boolean (get-in assistants [assistant :levels?])))

(defn document-only-text
  "The sentence that says the command labelled `label` works in a document assistant only."
  [label]
  (let [names (for [[_ {:keys [title document]}] assistants :when document]
                (str "the " (str/lower-case title)))]
    (str label " works in " (words/series names "and") ".")))

(defn start-title
  "The label of the command that starts the assistant `assistant`."
  [assistant]
  (str "Start " (str/lower-case (get-in assistants [assistant :title]))))

(defn exit-title
  "The label of the command that ends the assistant `assistant`."
  [assistant]
  (str "Exit " (str/lower-case (get-in assistants [assistant :title]))))

(defn open-text
  "The sentence that says a session of the assistant `assistant` is open, and how to end it."
  [assistant]
  (str "The " (str/lower-case (get-in assistants [assistant :title])) " is open. Run "
       (exit-title assistant) " first."))

(defn nothing-open-text
  "The sentence that says no session is open, naming the commands that start one."
  []
  (let [titles (map start-title (keys assistants))]
    (str "Nothing is open. Run " (words/series titles "or") " first.")))
