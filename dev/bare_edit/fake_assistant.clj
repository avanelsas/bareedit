(ns bare-edit.fake-assistant
  "Runs BareEdit against a fake model API on this machine, to try BareSpar's pane.
  Each assistant gets its own replies, see [[replies]]: talk calls get the talk
  replies in turn, and the last one again after that, and each other role gets one reply.
  Each is streamed line by line with a short wait, so the pane shows it arriving. No key is needed and nothing is
  sent away. Run it with `bb fake-assistant` and an optional folder, the project. Without
  one, it makes a temporary project with a note in it. The fake API speaks only
  Anthropic's stream, so BareSpar uses its default provider, whatever the developer's
  settings name, see [[settings-text]]."
  (:require [bare-edit.config :as config]
            [bare-edit.server :as server]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.request :as request]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [org.httpkit.server :as hk]))

(def line-wait-ms
  "How long the fake API waits before each line of the stream, in milliseconds."
  20)

(def think-ms
  "How long the fake API waits before a reply starts, as the model does while it thinks."
  1500)

(defn- data-line
  "The server-sent event line that carries the API event `ev`."
  [ev]
  (str "data: " (json/generate-string ev) "\n"))

(defn reply-stream
  "The stream of a talk reply whose value is `value`, as the API sends it.
  The reply's JSON comes in pieces of a few characters, as text deltas do."
  [value]
  (let [text (json/generate-string value)]
    (str (data-line {:type "message_start"
                     :message {:usage {:input_tokens 4 :cache_read_input_tokens 0
                                       :cache_creation_input_tokens 0 :output_tokens 1}}})
         (data-line {:type "content_block_start" :index 0 :content_block {:type "text" :text ""}})
         (apply str (for [piece (map #(apply str %) (partition-all 12 text))]
                      (data-line {:type "content_block_delta" :index 0
                                  :delta {:type "text_delta" :text piece}})))
         (data-line {:type "content_block_stop" :index 0})
         (data-line {:type "message_delta" :delta {:stop_reason "end_turn"} :usage {:output_tokens 120}})
         (data-line {:type "message_stop"}))))

(def exploration-talk
  "The talk replies to an exploration, in turn.
  The first is recorded from the real API and adds the idea to its section. The second
  replaces part of the idea, and the third deletes part of it. Those two expect the first
  to be accepted."
  [(slurp "spar/test/fixtures/spar/talk.sse")
   (reply-stream {:move "challenge"
                  :text "\"My Markdown notes\" is wide. Is it all of them, or **only the parts you mark**?"
                  :suggestion {:section "The idea as first stated" :op "replace"
                               :find "my Markdown notes" :text "the parts of my notes I mark"
                               :principle "Simplicity"}})
   (reply-stream {:move "reflect"
                  :text "The words \"a tool that\" add nothing to the idea. Shall I drop them?"
                  :suggestion {:section "The idea as first stated" :op "delete"
                               :find "a tool that " :text "" :principle nil}})])

(def ^:private scores
  "How every review of a whole document scores the principles.
  One is a concern, one is bent on purpose, and the rest hold."
  (for [n (principles/names)]
    (case n
      "Values not places" {:principle n :state "concern" :note "The cards are kept and changed in place."}
      "Epochal time"      {:principle n :state "bent" :note "Decisions: one reader, so no versions."}
      {:principle n :state "holds" :note ""})))

(def exploration-review
  "The reply to every review of an exploration, with the readiness checks of the whole document.
  Its two points add to the same place, so the second conflicts with the first."
  (reply-stream {:points [{:why "Simplicity" :point "The assumption the idea rests on is not written down."
                           :edit {:section "Assumptions" :op "add" :find ""
                                  :text "- I would mark the parts worth learning while I write."}}
                          {:why "Decomplecting" :point "Two assumptions are braided in one."
                           :edit {:section "Assumptions" :op "add" :find ""
                                  :text "- Marking is cheap, and cards from marks are good."}}]
                 :checks [{:check "The problem statement is stable" :holds false}
                          {:check "Each assumption is defended or dropped" :holds true}]
                 :principles scores}))

(def exploration-exit-check
  "The reply to every exit check of an exploration: one thing from the chat it lacks."
  (reply-stream {:points [{:why "From the chat" :point "The talk settled on marked parts."
                           :edit {:section "Decisions" :op "add" :find ""
                                  :text "- Cards come from the parts I mark, not from whole notes."}}]
                 :text "One thing from the talk is not in the document."}))

(def spec-talk
  "The talk replies to a spec, in turn: one that adds to Purpose, then one that asks for data."
  [(reply-stream {:move "restate"
                  :text "So the spec is for a tool that turns the parts of your notes you mark into cards."
                  :suggestion {:section "Purpose" :op "add" :find ""
                               :text "Turn the parts of my Markdown notes that I mark into flashcards."
                               :principle nil}})
   (reply-stream {:move "ask"
                  :text "Before the behaviour: what does one marked part look like, as an EDN value?"
                  :suggestion nil})])

(def spec-review
  "The reply to every review of a spec, with a point and its readiness checks."
  (reply-stream {:points [{:why "Data over functions over macros" :point "The behaviour is described before any data."
                           :edit {:section "Open questions" :op "add" :find ""
                                  :text "- What are three example values of a marked part?"}}]
                 :checks [{:check "No section is still empty" :holds false}
                          {:check "Data has example values for the core data" :holds false}
                          {:check "Each Decision has its reason and the options rejected" :holds true}]
                 :principles scores}))

(def spec-exit-check
  "The reply to every exit check of a spec: one thing from the chat it lacks."
  (reply-stream {:points [{:why "From the chat" :point "The chat decided on EDN for the data."
                           :edit {:section "Decisions" :op "add" :find ""
                                  :text "- The data is written as EDN, because the tool is in Clojure."}}]
                 :text "One thing from the chat is not in the spec."}))

(def spec-skeleton
  "The reply to a spec's skeleton: what fills two sections from the exploration."
  (reply-stream {:points [{:why "From the exploration" :point "The purpose, from the idea and the problem."
                           :edit {:section "Purpose" :op "add" :find ""
                                  :text "Turn the parts of my Markdown notes that I mark into flashcards."}}
                          {:why "From the exploration" :point "The decision the exploration made."
                           :edit {:section "Decisions" :op "add" :find ""
                                  :text "- Cards come from marked parts, not from whole notes."}}]
                 :text "Two sections filled from the exploration."}))

(def coding-talk
  "The talk replies of the coding assistant, in turn: a question, an experiment, and an edit.
  The last, at the Code level, replaces the body of merge-settings."
  [(reply-stream {:text "What should `merge-settings` do when both maps hold the same key: keep the user's value, or the default's?"
                  :experiment nil})
   (reply-stream {:text "Two example values, in EDN:\n\n- in: `{:ruler 80}` and `{:ruler 100}`\n- out: `{:ruler 100}`\n\nWhat does it do with a key the defaults do not know? This shows it."
                  :experiment {:code (str ";; Does merge-settings keep a key the defaults do not know,\n"
                                         ";; and does the user's value win over the default?\n"
                                         "(let [user   {:ruler 100 :colour :red}\n"
                                         "      result (merge-settings user)]\n"
                                         "  {:unknown-kept? (contains? result :colour)\n"
                                         "   :user-wins?    (= 100 (:ruler result))\n"
                                         "   :result        result})")
                               :why "Shows whether an unknown key is kept or dropped."}})
   (reply-stream {:text "Merge nested maps one level down, so a user's partial map keeps the other defaults."
                  :suggestion {:op "replace" :find "(merge defaults user)" :text "(merge-with merge defaults user)"
                               :principle "Data over functions over macros"}})])

(def coding-review
  "The reply to every review of code: two points about merge-settings, with no edits."
  (reply-stream {:points [{:why "Decomplecting" :point "The defaults are read and the user's keys are filtered in one expression. Which of these changes for its own reason?"
                           :find "(d/defaults)"}
                          {:why "Names" :point "`known?` says what is known, but not by whom. Would `default-key?` say more?"
                           :find "d/known?"}]
                 :text "Two points about the shape of merge-settings."}))

(def coding-review-changes
  "The reply to every review of changes: one point in src/app/settings.clj, with no edit."
  (reply-stream {:points [{:why "Transparency" :point "The docstring no longer says unknown keys are dropped. Should it?"
                           :path "src/app/settings.clj" :find "(filter d/known? (keys user))"}]
                 :text "One point about the changes."}))

(def coding-what-next
  "The reply to every What next: step 1 is done, and step 2 comes next."
  (reply-stream {:done {:step 1 :reason "Acceptance 1 is covered by find-marks and its test find-marks-test."}
                 :next {:step 2 :why "Cards are made from the marks, so they come next."}
                 :text "Step 1 looks done."}))

(def plan-talk
  "The talk replies to a plan, in turn: one that adds to Goal, then one about the first step."
  [(reply-stream {:move "restate"
                  :text "So the plan delivers flashcards from the parts of your notes you mark."
                  :suggestion {:section "Goal" :op "add" :find ""
                               :text "Flashcards from the marked parts of my Markdown notes, reviewed in the editor."
                               :principle nil}})
   (reply-stream {:move "ask"
                  :text "What is the riskiest part: finding the marks, or turning them into cards?"
                  :suggestion nil})])

(def plan-skeleton
  "The reply to a plan's skeleton: a goal and a first step from the spec."
  (reply-stream {:points [{:why "From the spec" :point "The goal, from the spec's purpose."
                           :edit {:section "Goal" :op "add" :find ""
                                  :text "Turn the marked parts of my notes into flashcards."}}
                          {:why "From the spec" :point "A first step, the riskiest part."
                           :edit {:section "Steps" :op "add" :find ""
                                  :text "- **1. Find the marks** (open)\n  Delivers: the marked parts of a note, as values.\n  Covers: Acceptance 1."}}]
                 :text "A goal and a first step from the spec."}))

(def plan-review
  "The reply to every review of a plan, with a point and its readiness checks."
  (reply-stream {:points [{:why "Checks" :point "Step 1 does not say how to check it is done."
                           :edit {:section "Open questions" :op "add" :find ""
                                  :text "- How do I check that step 1 is done?"}}]
                 :checks [{:check "The first step is the riskiest or least known, or a walking skeleton" :holds true}
                          {:check "Each step says how to check it is done" :holds false}]
                 :principles scores}))

(def plan-exit-check
  "The reply to every exit check of a plan: nothing the chat found is missing."
  (reply-stream {:points [] :text "The plan holds what the chat found."}))

(def replies
  "The replies by assistant, then by role.
  Each assistant has a list of talk replies, and one reply for each other role of its recipes."
  {:exploration {:talk exploration-talk :review exploration-review :exit-check exploration-exit-check}
   :spec        {:talk spec-talk :review spec-review :exit-check spec-exit-check
                 :skeleton spec-skeleton}
   :plan        {:talk plan-talk :review plan-review :exit-check plan-exit-check
                 :skeleton plan-skeleton}
   :coding      {:talk coding-talk :review coding-review :review-changes coding-review-changes
                 :what-next coding-what-next}})

(defn- call-of
  "Which call the request body `body` is, as `[assistant role]`, by the recipes of `data`.
  After the design principles, which open every prompt, a recipe's prompt starts with its
  assistant's own file, whose first line is in the request's system prompt. A review of
  code starts with a lens's file instead, so its recipe is told by the rest of its files,
  whole in the system prompt."
  [data body]
  (let [system (str/join "\n" (map :text (:system (json/parse-string body true))))
        first-line #(first (str/split-lines (get-in data [:prompts %])))
        lens? #(some (fn [l] (str/includes? system (first-line (:prompt l)))) lenses/lenses)
        whole? #(str/includes? system (str/trim (get-in data [:prompts %])))]
    (first (for [[assistant by-role] (:recipes data)
                 [role {full :prompt}] by-role
                 :let [prompt (remove #{:ref/principles} full)]
                 :when (if (keyword? (first prompt))
                         (and (lens?) (every? whole? (rest prompt)))
                         (str/includes? system (first-line (first prompt))))]
             [assistant role]))))

(defn- reply-of
  "The reply stream from `by-assistant` for a call of the `assistant` and `role`, or `nil`.
  It is `nil` when `by-assistant` has no reply for them. A talk call gets the next talk
  reply of its assistant, counted in the atom `calls`, and the last one again after the
  last."
  [by-assistant calls [assistant role]]
  (if (= :talk role)
    (when-let [talk (seq (get-in by-assistant [assistant :talk]))]
      (nth talk (min (get (swap! calls update assistant (fnil inc -1)) assistant) (dec (count talk)))))
    (get-in by-assistant [assistant role])))

(defn- fake-api
  "Starts the fake API, which answers each call with a reply of `by-assistant`.
  The reply is the one for the call's assistant and role. `by-assistant` is shaped like
  [[replies]], see [[reply-of]]. A call with no reply gets an error at once that names it,
  which the pane shows. Returns `[url stop]`: the address of its messages API and the
  function that stops it."
  [by-assistant]
  (let [calls (atom {})
        data (request/load-data)
        server (hk/run-server
                (fn [req]
                  (let [call (call-of data (slurp (:body req)))
                        stream (reply-of by-assistant calls call)]
                    (if-not stream
                      {:status 500 :headers {"content-type" "application/json"}
                       :body (json/generate-string
                              {:type "error"
                               :error {:type "api_error"
                                       :message (str "The fake API has no reply for "
                                                     (if call (pr-str call) "a call of no known recipe") ".")}})}
                      (hk/as-channel req
                                     {:on-open (fn [ch]
                                                 (future
                                                   (hk/send! ch {:status 200 :headers {"content-type" "text/event-stream"}} false)
                                                   (Thread/sleep think-ms)
                                                   (doseq [line (str/split-lines stream)]
                                                     (Thread/sleep line-wait-ms)
                                                     (hk/send! ch (str line "\n") false))
                                                   (hk/close ch)))}))))
                {:ip "127.0.0.1" :port 0 :legacy-return-value? false})]
    [(str "http://127.0.0.1:" (hk/server-port server) "/v1/messages")
     #(hk/server-stop! server)]))

(defn- project
  "The project folder `folder`, or a new temporary one holding `notes/idea.md`."
  [folder]
  (or folder
      (let [root (str (fs/create-temp-dir {:prefix "bareedit-explore-"}))]
        (fs/create-dirs (fs/path root "notes"))
        (spit (str (fs/path root "notes" "idea.md")) "# Idea\n\nFlashcards from my Markdown notes.\n")
        root)))

(defn settings-text
  "The settings the fake editor starts with: the settings file's text `text` without BareSpar's.
  The look and the file list stay the developer's. BareSpar's settings, under `:spar` or
  the old `:assistant`, are left out, so it uses its default provider, Anthropic's, the
  only one the fake API speaks. Text that is not a map of settings gives none, and the
  editor uses its defaults."
  [text]
  (let [data (try (edn/read-string (or text "")) (catch Exception _ nil))]
    (if (map? data) (pr-str (dissoc data :spar :assistant)) "")))

(defn -main
  "Starts the fake API and BareEdit on the project `folder`, prints the URL, and waits.
  BareEdit reads a temporary settings file, see [[settings-text]], so Open settings edits
  that file, not the developer's. It stops once the last browser tab on it has closed."
  [& [folder]]
  (let [[url stop-api] (fake-api replies)
        settings-file (str (fs/path (fs/create-temp-dir {:prefix "bareedit-fake-settings-"}) "config.edn"))
        _ (spit settings-file (settings-text (config/read-file config/default-file)))
        {:keys [url stopping stop]} (server/start! {:root (project folder)
                                                    :config-file settings-file
                                                    :assistant-url url
                                                    :getenv {"ANTHROPIC_API_KEY" "fake"}})]
    (println "BareEdit with a fake model API:")
    (println url)
    @stopping
    (stop)
    (stop-api)))
