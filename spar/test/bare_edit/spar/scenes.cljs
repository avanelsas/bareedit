(ns bare-edit.spar.scenes
  "The sessions that value tests of BareSpar start from, made by running its step.
  It holds only what two or more test files use. A start that one file uses stays in
  that file. Each is a context of [[bare-edit.spar.drive]]."
  (:require [bare-edit.spar.drive :as d]))

(defn command
  "The event of BareSpar's command `id`, with `more`, such as `{:start :spec}`."
  ([id] (command id {}))
  ([id more] [:spar/command (assoc more :id id)]))

(def start-exploration
  "The event of Start exploration assistant."
  (command :spar/start-exploration {:start :exploration}))

(def nothing-open
  "A project with a note and no tab open, the server connected and its settings in."
  (d/context (d/view {:open {} :paths ["notes/idea.md"]})))

(defn asked
  "The question of the first `[:ask …]` among the effects of `ctx`."
  [ctx]
  (second (first (d/effects-of ctx :ask))))

(def document-path
  "The default path of an exploration's document, where [[started]] starts one."
  "docs/exploration.md")

(defn started
  "An exploration started on its default path, [[document-path]], with nothing open before."
  []
  (let [c (d/run nothing-open start-exploration)]
    (d/run c [:spar/answered (asked c) :start])))

(def ^:private idea
  "A suggestion that adds the developer's idea to its section, as the model writes it."
  {:section "The idea as first stated" :op "add" :find "" :text "\"Flashcards from my notes.\""})

(defn suggested
  "An exploration whose first reply suggests [[idea]], as suggestion 1."
  []
  (d/talked (started) "Hi" {:move "restate" :text "So you want cards." :suggestion idea}))

(defn accepted
  "An exploration whose document holds the idea, accepted from the first reply."
  []
  (d/talked (suggested) "yes" {:move "ask" :text "Who?"}))

(def code
  "A Clojure file with two functions."
  "(ns app.settings)\n\n(defn merge-settings\n  [defaults user]\n  (merge defaults user))\n\n(defn load-settings\n  [path]\n  (slurp path))\n")

(def settings-path
  "The path of the file that holds [[code]], unless a test names another."
  "src/app/settings.clj")

(defn coding
  "A coding session on [[code]] in the file `path`, with the cursor in merge-settings.
  The file is [[settings-path]] when not given."
  ([] (coding settings-path))
  ([path]
   (d/run (d/context (d/view {:open {path (d/file path code)} :active [path 60]}))
          (command :spar/start-coding {:start :coding}))))

(defn at-code
  "A coding session on [[code]] whose thread climbed to Code, where answers may edit."
  []
  (d/run (coding) [:spar/send "more"] [:spar/send "more"] [:spar/send "more"]))

(def merge-one-level-down
  "An edit of merge-settings, as the model writes it at Code."
  {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"})

(defn written
  "A coding session at Code whose reply suggests [[merge-one-level-down]], as suggestion 1."
  []
  (d/talked (at-code) "Write it." {:text "Merge one level down." :suggestion merge-one-level-down}))

(defn with-points
  "The context `ctx` after the call of `req` streams `points` and ends with them."
  [ctx req points]
  (apply d/run ctx (concat (for [p points] (d/event (:call req) :spar/point {:point p}))
                           [(d/ended req {:points points :checks [] :text "Points."})])))

(def two-points
  "Two points about merge-settings, as a review of code returns them."
  [{:why "Decomplecting" :point "Two things in one." :find "(merge defaults user)"}
   {:why "Names" :point "Says little." :find "[defaults user]"}])

(defn reviewed
  "A coding session whose review of merge-settings found [[two-points]], as points 1 and 2."
  []
  (let [c (d/run (coding) [:spar/send "review"])]
    (with-points c (d/request-of c :spar/call) two-points)))
