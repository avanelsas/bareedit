(ns bare-edit.fake-assistant
  "Runs BareEdit against a fake model API on this machine, to try the exploration pane.
  Talk calls get the replies of [[replies]] in turn, and the last one again after that.
  A review gets [[review]], and an exit check [[exit-check]]. Each is streamed line by
  line with a short wait, so the pane shows it arriving. No key is needed and nothing is
  sent away.
  Run it with `bb -cp src/server:src/shared:resources:dev -m bare-edit.fake-assistant`
  and an optional folder, the project. Without one, it makes a temporary project with a
  note in it."
  (:require [bare-edit.server :as server]
            [babashka.fs :as fs]
            [cheshire.core :as json]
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

(def replies
  "The replies the fake API gives, in turn.
  The first is recorded from the real API and adds the idea to its section. The second
  replaces part of the idea, and the third deletes part of it. Those two expect the first
  to be accepted."
  [(slurp "test/fixtures/assistant/talk.sse")
   (reply-stream {:move "challenge"
                  :text "\"My Markdown notes\" is wide. Is it all of them, or **only the parts you mark**?"
                  :suggestion {:section "The idea as first stated" :op "replace"
                               :find "my Markdown notes" :text "the parts of my notes I mark"}})
   (reply-stream {:move "reflect"
                  :text "The words \"a tool that\" add nothing to the idea. Shall I drop them?"
                  :suggestion {:section "The idea as first stated" :op "delete"
                               :find "a tool that " :text ""}})])

(def review
  "The reply to every review, with the readiness of a review of the whole document.
  Its two points add to the same place, so the second conflicts with the first."
  (reply-stream {:points [{:why "Simplicity" :point "The assumption the idea rests on is not written down."
                           :edit {:section "Assumptions" :op "add" :find ""
                                  :text "- I would mark the parts worth learning while I write."}}
                          {:why "Complecting" :point "Two assumptions are braided in one."
                           :edit {:section "Assumptions" :op "add" :find ""
                                  :text "- Marking is cheap, and cards from marks are good."}}]
                 :readiness "○ The problem is not stated yet.\n✓ The idea is written down."}))

(def exit-check
  "The reply to every exit check: one thing from the talk the document lacks."
  (reply-stream {:points [{:why "From the chat" :point "The talk settled on marked parts."
                           :edit {:section "Decisions" :op "add" :find ""
                                  :text "- Cards come from the parts I mark, not from whole notes."}}]
                 :text "One thing from the talk is not in the document."}))

(defn- recipe-of
  "Which kind of call the request body `body` is, from the reply schema it asks for."
  [body]
  (let [props (get-in (json/parse-string body true) [:output_config :format :schema :properties])]
    (cond (:move props)      :talk
          (:readiness props) :review
          :else              :exit-check)))

(defn- fake-api
  "Starts the fake API, which answers a talk call with the next stream of `talk-streams`.
  After the last one, it answers with the last one again. A review gets [[review]] and an
  exit check [[exit-check]]. Returns `[url stop]`: the address of its messages API and the
  function that stops it."
  [talk-streams]
  (let [calls (atom -1)
        server (hk/run-server
                (fn [req]
                  (let [recipe (recipe-of (slurp (:body req)))]
                    (hk/as-channel req
                                 {:on-open (fn [ch]
                                             (future
                                               (let [stream (case recipe
                                                              :talk (nth talk-streams (min (swap! calls inc)
                                                                                           (dec (count talk-streams))))
                                                              :review review
                                                              :exit-check exit-check)
                                                     lines (str/split-lines stream)]
                                                 (hk/send! ch {:status 200 :headers {"content-type" "text/event-stream"}} false)
                                                 (Thread/sleep think-ms)
                                                 (doseq [line lines]
                                                   (Thread/sleep line-wait-ms)
                                                   (hk/send! ch (str line "\n") false))
                                                 (hk/close ch))))})))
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

(defn -main
  "Starts the fake API and BareEdit on the project `folder`, prints the URL, and waits.
  It stops once the last browser tab on it has closed."
  [& [folder]]
  (let [[url stop-api] (fake-api replies)
        {:keys [url stopping stop]} (server/start! {:root (project folder)
                                                    :assistant-url url
                                                    :getenv {"ANTHROPIC_API_KEY" "fake"}})]
    (println "BareEdit with a fake model API:")
    (println url)
    @stopping
    (stop)
    (stop-api)))
