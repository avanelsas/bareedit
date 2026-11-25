(ns bare-edit.assistants
  "The assistants a session can be, as data, and the words made from them.
  An assistant is what a session is. A document assistant is bound to a document of its
  kind, see [[bare-edit.documents/kinds]], and the session's `:kind` is the assistant.
  The commands that start and end each assistant, and the sentences that name them, are
  made from [[assistants]], so a new assistant needs only its row."
  (:require [clojure.string :as str]))

(def assistants
  "The assistants, by assistant. Each is a map of:

  - `:title`, the assistant's name: the bar's title, and the name in its commands, see
    [[start-title]] and [[exit-title]]
  - `:document`, the kind of document it is bound to
  - `:opening`, the kind of the note a new session opens with"
  {:exploration {:title "Exploration assistant" :document :exploration :opening :opening}
   :spec        {:title "Spec assistant"        :document :spec        :opening :spec-opening}})

(defn document
  "The kind of document the assistant `assistant` is bound to, or `nil`."
  [assistant]
  (get-in assistants [assistant :document]))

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
  (str "Nothing is open. Run "
       (str/join " or " (map start-title (keys assistants)))
       " first."))
