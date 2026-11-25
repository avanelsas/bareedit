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
  - `:document`, the kind of document it is bound to, for a document assistant
  - `:opening`, the kind of the note a new session opens with
  - `:levels?`, for an assistant whose chat climbs the levels of
    [[bare-edit.assistant.threads/levels]], and whose questions are about code
  - `:deps`, for the coding assistant, the project files that name its dependencies,
    sent with every call when they exist"
  {:exploration {:title "Exploration assistant" :document :exploration :opening :opening}
   :spec        {:title "Spec assistant"        :document :spec        :opening :spec-opening}
   :coding      {:title "Coding assistant"                             :opening :coding-opening
                 :levels? true
                 :deps ["deps.edn" "bb.edn" "shadow-cljs.edn" "package.json"]}})

(defn document
  "The kind of document the assistant `assistant` is bound to, or `nil`."
  [assistant]
  (get-in assistants [assistant :document]))

(defn levels?
  "Whether the chat of the assistant `assistant` climbs levels, as the coding assistant's does."
  [assistant]
  (boolean (get-in assistants [assistant :levels?])))

(defn document-only-text
  "The sentence that says the command labelled `label` works in a document assistant only."
  [label]
  (str label " works in the "
       (str/join " and the " (for [[_ {:keys [title document]}] assistants :when document]
                               (str/lower-case title)))
       "."))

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
    (str "Nothing is open. Run "
         (str/join ", " (butlast titles)) " or " (last titles)
         " first.")))
