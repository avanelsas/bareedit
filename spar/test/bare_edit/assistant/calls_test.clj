(ns bare-edit.assistant.calls-test
  "Tests the server's calls to the model, from request to events to reply.
  They run against a fake API on this machine."
  (:require [bare-edit.assistant.index :as index]
            [bare-edit.config :as config]
            [bare-edit.assistant.request :as request]
            [bare-edit.protocol :as p]
            [bare-edit.server :as server]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [org.httpkit.server :as hk]))

(def ^:private talk-stream
  "A talk reply recorded from the real API."
  (slurp "spar/test/fixtures/assistant/talk.sse"))

(defn- context
  "A server context for the connection `:c`, with the API at `url` and the key `key`.
  Its messages go into the atom `sent`."
  [sent url key]
  (let [root (str (fs/create-temp-dir))]
    (spit (str (fs/path root "idea.md")) "Cards.")
    {:root            root
     :config-file     (str (fs/path (fs/create-temp-dir) "config.edn"))
     :channel         :c
     :reply!          #(swap! sent conj %)
     :assistant-calls (atom {})
     :assistant-data  (delay (request/load-data))
     :index-cache     (index/new-cache)
     :assistant-url   url
     :getenv          {"ANTHROPIC_API_KEY" key}}))

(def ^:private entry
  "The default provider entry, as the browser copies it from the server's settings."
  (get-in (config/check nil) [:assistant :providers "anthropic"]))

(def ^:private talk-request
  "A talk call, as the browser sends it."
  (p/request :assistant/call 7 {:assistant :exploration :recipe :talk :provider entry
                                :parts {:talk [] :result nil :text "Hi" :read {:files ["idea.md"]}
                                        :document "# Exploration\n" :pending []}}))

(defn- wait-for-reply
  "The reply with the id `id` among the messages in `sent`, once it is there."
  [sent id]
  (loop [n 0]
    (or (first (filter #(= id (:id %)) @sent))
        (when (< n 100) (Thread/sleep 50) (recur (inc n))))))

(deftest a-call-streams-events-then-replies
  (let [seen (atom nil)
        api (hk/run-server (fn [req] (reset! seen (slurp (:body req)))
                             {:status 200 :headers {"content-type" "text/event-stream"} :body talk-stream})
                           {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        ctx (context sent (str "http://127.0.0.1:" (hk/server-port api) "/v1/messages") "k")]
    (try
      (testing "the request answers later"
        (is (nil? (server/respond ctx (p/encode talk-request)))))
      (let [reply (wait-for-reply sent 7)
            events (filter :event @sent)]
        (testing "the events carry the call's id, and the reply is a well-formed :ok"
          (is (seq events))
          (is (every? #(= 7 (:call %)) events))
          (is (every? p/events (map :event events)))
          (is (= :ok (:status reply)))
          (is (nil? (p/reply-problems :assistant/call reply))))
        (testing "the reply holds the newest turn as sent, and the file the call named"
          (is (= :user (get-in reply [:asked :role])))
          (is (some #(str/includes? % "<file path=\"idea.md\">\nCards.") (get-in reply [:asked :texts])))
          (is (str/includes? @seen "Cards.")))
        (testing "a call that ended is no longer running"
          (is (empty? @(:assistant-calls ctx)))))
      (finally (hk/server-stop! api)))))

(deftest a-call-that-fails-at-once-is-not-left-running
  (let [api (hk/run-server (fn [_] {:status 401 :body "no"}) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        ctx (context sent (str "http://127.0.0.1:" (hk/server-port api) "/v1/messages") "k")]
    (try
      (server/respond ctx (p/encode talk-request))
      (is (= {:id 7 :status :error :message "The API key was not accepted."} (wait-for-reply sent 7)))
      (Thread/sleep 100)
      (is (empty? @(:assistant-calls ctx)))
      (finally (hk/server-stop! api)))))

(deftest an-unknown-recipe
  (is (= {:id 7 :status :error :message "Unknown recipe: :exploration :dance"}
         (server/respond (context (atom []) "http://127.0.0.1:1" "k")
                         (p/encode (assoc talk-request :recipe :dance)))))
  (testing "an assistant with no recipes is unknown too"
    (is (= {:id 7 :status :error :message "Unknown recipe: :poem :talk"}
           (server/respond (context (atom []) "http://127.0.0.1:1" "k")
                           (p/encode (assoc talk-request :assistant :poem)))))))

(deftest the-config-says-whether-there-is-a-key
  (are [key has-key] (= has-key (get-in (server/respond (context (atom []) "http://127.0.0.1:1" key)
                                                        (p/encode (p/request :config 1 {})))
                                        [:assistant :has-key]))
    "k" true
    nil false
    ""  false))

(deftest every-recipe-streams-known-events
  (doseq [[kind by-role] (:recipes (request/load-data))
          [role {:keys [stream]}] by-role
          ev (keep identity (mapcat (juxt :event :started) stream))]
    (is (contains? p/events ev) (str kind " " role " " ev))))

(deftest no-key
  (let [sent (atom [])
        reply (server/respond (context sent "http://127.0.0.1:1" nil) (p/encode talk-request))]
    (is (= :unavailable (:status reply)))
    (is (str/includes? (:message reply) "ANTHROPIC_API_KEY"))))

(deftest a-file-outside-the-project
  (let [reply (server/respond (context (atom []) "http://127.0.0.1:1" "k")
                              (p/encode (assoc-in talk-request [:parts :read :files] ["../secret"])))]
    (is (= :error (:status reply)))))

(deftest a-missing-part
  (let [reply (server/respond (context (atom []) "http://127.0.0.1:1" "k")
                              (p/encode (update talk-request :parts dissoc :document)))]
    (is (= {:id 7 :status :error :message "The call lacks the parts :document."} reply))))

(deftest stopping-a-call-that-is-not-running
  (is (= {:id 8 :status :ok}
         (server/respond (context (atom []) "http://127.0.0.1:1" "k")
                         (p/encode (p/request :assistant/stop 8 {:call 7}))))))

(deftest an-entry-the-settings-no-longer-give
  (let [sent (atom [])
        ctx (context sent "http://127.0.0.1:1" "k")]
    (testing "a call whose entry differs from the settings file's is refused, and says to try again"
      (is (= {:id 7 :status :conflict :message server/settings-changed}
             (server/respond ctx (p/encode (assoc-in talk-request [:provider :model] "other"))))))
    (testing "an entry whose prices came back from the browser as whole numbers is the same entry"
      (is (config/same-entry? (assoc-in entry [:prices "claude-opus-5-5" :input] 4) entry))
      (is (not (config/same-entry? (assoc-in entry [:prices "claude-opus-5-5" :input] 5) entry))))
    (testing "so is a call to an entry the settings file does not have"
      (is (= :conflict (:status (server/respond ctx (p/encode (assoc-in talk-request [:provider :name] "gone"))))))))
  (testing "an entry with no key variable sends no key, and needs none"
    (let [sent (atom [])
          ctx (context sent "http://127.0.0.1:1" nil)
          local {:adapter :anthropic :model "m" :url "http://127.0.0.1:1/v1/messages"}]
      (spit (:config-file ctx) (pr-str {:assistant {:provider "local" :providers {"local" local}}}))
      (server/respond ctx (p/encode (assoc talk-request :provider (assoc (merge {:max-output 64000 :talk-limit 100000} local)
                                                                         :name "local"))))
      (is (= "Could not reach the API." (:message (wait-for-reply sent 7)))))))
