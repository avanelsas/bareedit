(ns bare-edit.spar.blind-spots
  "Blind spots: the areas a document never touches, as data, and what is made from them.
  A blind spot is not a fault. The developer dismisses it, and its line in the document's
  Blind spots section keeps it from being named again, or talks about it. A run names at
  most [[limit]] of them, counting the ones still open from earlier runs."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.documents :as documents]
            [clojure.set :as set]
            [clojure.string :as str]))

(def limit
  "How many blind spots are open at most: a run names only what is left up to it."
  3)

(def areas
  "The areas each stage is searched through, in order, each `{:name :asks}`.
  The prompt asks them, and a blind spot names one."
  {:exploration [{:name "Who else" :asks "people besides the one named who meet the problem or the change: other users, maintainers, operators"}
                 {:name "Doing nothing" :asks "what happens when nothing is built, and who lives with it"}
                 {:name "Time" :asks "how the problem and the idea change over months, at a larger scale, or as the project grows"}
                 {:name "Cost" :asks "what it costs to build, to run and to keep, and who pays"}
                 {:name "Ways today" :asks "how people deal with the problem now, and what they would give up"}
                 {:name "Failure" :asks "how the idea could fail, and what that would look like"}
                 {:name "Evidence" :asks "what the problem rests on: a case that was seen, or a guess"}]
   :spec        [{:name "Concurrency" :asks "two things at once: two edits, two calls, two users"}
                 {:name "Failure" :asks "partial failure, or a dependency that is down, slow or wrong"}
                 {:name "Edges" :asks "empty, missing, very large, malformed or unexpected input"}
                 {:name "Existing data" :asks "data and files that exist before this, and how they move to the new shape"}
                 {:name "Undo" :asks "taking back an action, and what happens to what it changed"}
                 {:name "Privacy and security" :asks "what is sent, stored or shown, and to whom"}
                 {:name "Accessibility" :asks "use with the keyboard only, with a screen reader, or with other needs"}
                 {:name "Observability" :asks "how someone sees that it works, or why it does not"}
                 {:name "Performance" :asks "how it behaves with a lot of data, or when it must be fast"}]
   :plan        [{:name "Integration" :asks "where the parts meet, and when they are first tried together"}
                 {:name "Test data" :asks "what data the checks need, and where it comes from"}
                 {:name "Rollout" :asks "how the change reaches users, and how it is turned off or taken back"}
                 {:name "Docs" :asks "what users and developers must read to use it"}
                 {:name "Elsewhere" :asks "what has to change outside the plan: other code, settings, CI, the release"}
                 {:name "Dependencies" :asks "a library or a service a step relies on that is not there yet"}
                 {:name "Clean-up" :asks "what is left behind: old code, temporary switches, migrations"}]})

(defn names
  "The names of the areas of the stage `stage`, in order."
  [stage]
  (mapv :name (get areas stage)))

(defn areas-text
  "The areas of the stage `stage` for a prompt, one line each."
  [stage]
  (str/join "\n" (for [{:keys [name asks]} (get areas stage)]
                   (str "- " name ": " asks "."))))

(defn dismissed-line
  "The line of the Blind spots section that dismisses the area `area`."
  [area]
  (str "- " area ": dismissed"))

(defn dismissed
  "The areas the Markdown text `text` lists as dismissed in its Blind spots section, as a set."
  [text]
  (let [text (str text)]
    (if-let [[from to] (anchors/section-range text documents/blind-spots-heading)]
      (set (map second (re-seq #"(?m)^- (.+): dismissed\s*$" (subs text from to))))
      #{})))

(defn section-edit
  "The edit `[from to inserted]` that adds an empty Blind spots section to `text`, or `nil`.
  It is `nil` when the Markdown text `text` has one, and else goes at its end."
  [text]
  (let [text (str text)]
    (when-not (anchors/section-range text documents/blind-spots-heading)
      (let [end (count text)
            gap (cond (str/blank? text) "" (str/ends-with? text "\n\n") "" (str/ends-with? text "\n") "\n" :else "\n\n")]
        [end end (str gap "## " documents/blind-spots-heading "\n")]))))

(def ^:private reply-keys
  "The keys of a blind spot as the model answers it, each with its key here."
  {:area :blind-spot/area :missing :blind-spot/missing :question :blind-spot/question})

(defn from-reply
  "The blind spot `b` as the model answers it, with its keys qualified.
  `b` is `{:area :missing :question}`, and the result
  `{:blind-spot/area :blind-spot/missing :blind-spot/question}`."
  [b]
  (set/rename-keys (select-keys b (keys reply-keys)) reply-keys))

(defn fresh
  "The blind spots of `found` worth showing, at most `n`, in their order.
  Each is as [[from-reply]] gives it. One whose area is in the set `known`, or named
  before it in `found`, is left out."
  [found known n]
  (->> found
       (reduce (fn [[kept seen] {:blind-spot/keys [area] :as b}]
                 (if (contains? seen area) [kept seen] [(conj kept b) (conj seen area)]))
               [[] (set known)])
       first
       (take (max 0 n))
       vec))

(defn point
  "The blind spot `b`, as [[from-reply]] gives it, as a point of a document.
  Its edit adds the line that dismisses its area, see [[dismissed-line]]."
  [{:blind-spot/keys [area missing question]}]
  {:why   area
   :point (str missing "\n\n" question)
   :edit  {:section documents/blind-spots-heading :op "add" :find ""
           :text (dismissed-line area)}})
