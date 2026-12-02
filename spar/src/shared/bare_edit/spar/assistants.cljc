(ns bare-edit.spar.assistants
  "The assistants a session can be, as data, and the words made from them.
  BareSpar is BareEdit's sparring partner. It measures the work against the design
  principles of Clojure, pushes back, and only proposes: the developer decides and makes
  every change. Its code is under `bare-edit.spar`, and these are its four assistants, one
  for each stage from an idea to code. An assistant is what a session is. A document
  assistant is bound to a document of its kind, see [[bare-edit.spar.documents/kinds]],
  and the session's `:kind` is the assistant.
  The commands that start and end each assistant, and the sentences that name them, are
  made from [[assistants]], so a new assistant needs only its row."
  (:require [bare-edit.spar.words :as words]
            [clojure.string :as str]))

(def assistants
  "The assistants, by assistant. Each is a map of:

  - `:title`, the assistant's name: the bar's title, and the name in its commands, see
    [[start-title]] and [[exit-title]]
  - `:stage`, the stage of the work it helps with, which decides how the design principles
    are put to it, see [[bare-edit.spar.principles/stages]]
  - `:document`, the kind of document it is bound to, for a document assistant
  - `:opening`, the kind of the note a new session opens with
  - `:levels?`, for an assistant whose chat climbs the levels of
    [[bare-edit.spar.threads/levels]], and whose questions are about code
  - `:deps`, for the coding assistant, the project files that name its dependencies,
    sent with every call when they exist
  - `:documents`, for the coding assistant, the kinds of document its calls read at
    their default paths, see [[document-paths]]"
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
  "The kinds of document the calls of the assistant `assistant` read, by kind, as paths.
  Each is its default path in `kinds`, see [[bare-edit.spar.documents/kinds]]. An open tab of one
  is sent over the disk, so the browser and the server both read this."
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
  "The label of the command that starts the assistant `assistant`.
  It is also the title of the question for a new document."
  [assistant]
  (str "Start " (str/lower-case (get-in assistants [assistant :title]))))

(defn exit-title
  "The label of the command that ends the assistant `assistant`."
  [assistant]
  (str "Exit " (str/lower-case (get-in assistants [assistant :title]))))

(defn open-text
  "The sentence that says a session of the assistant `assistant` is open already.
  It names the command that ends it, so the developer knows what to do."
  [assistant]
  (str "The " (str/lower-case (get-in assistants [assistant :title])) " is open. Run "
       (exit-title assistant) " first."))

(defn nothing-open-text
  "The sentence that says no session is open, naming the commands that start one."
  []
  (let [titles (map start-title (keys assistants))]
    (str "Nothing is open. Run " (words/series titles "or") " first.")))
