(ns bare-edit.spar.calls-test
  "Tests BareSpar's requests to its server, through [[bare-edit.spar.server/handle]].
  The calls to the model run against a fake API on this machine."
  (:require [bare-edit.spar.config :as spar-config]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.seam :as seam]
            [bare-edit.spar.server :as spar]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [org.httpkit.server :as hk]))

(def ^:private talk-stream
  "A talk reply recorded from the real API."
  (slurp "spar/test/fixtures/spar/talk.sse"))

(def ^:private settings
  "BareSpar's settings as the server checks them when there is no settings file."
  spar-config/defaults)

(defn- context
  "BareSpar's state and a context for the page `:c`, as `[spar ctx]`.
  It has the key `key` and the settings `settings-now`, and sends into the atom `sent`."
  [sent key settings-now]
  (let [root (str (fs/canonicalize (fs/create-temp-dir)))]
    (spit (str (fs/path root "idea.md")) "Cards.")
    [(spar/start)
     {:page     :c
      :settings settings-now
      :reply!   (fn [id status extra] (swap! sent conj (assoc extra :id id :status status)))
      :event!   (fn [kind m] (swap! sent conj (assoc m :event kind)))
      :resolve  (seam/resolver root)
      :paths    (constantly ["idea.md"])
      :getenv   {"ANTHROPIC_API_KEY" key}
      :record!  (fn [_spend] nil)}]))

(defn- answer
  "The first message `handle` sends for the request `req`, with the state `spar` and `ctx`."
  [[spar ctx] req]
  (let [sent (atom [])]
    (spar/handle spar (assoc ctx :reply! (fn [id status extra] (swap! sent conj (assoc extra :id id :status status)))) req)
    (first @sent)))

(def ^:private entry
  "The default provider entry, as the browser copies it from the server's settings."
  (get-in settings [:providers "anthropic"]))

(defn- talk-request-to
  "A talk call, as the browser sends it, to the provider entry `provider`."
  [provider]
  {:op :spar/call :id 7 :call 70 :assistant :exploration :recipe :talk :provider provider
   :parts {:talk [] :result nil :pace nil :text "Hi" :read {:files ["idea.md"]}
           :document "# Exploration\n" :pending []}})

(def ^:private talk-request
  "A talk call to the default entry."
  (talk-request-to entry))

(defn- api-at
  "The settings and the talk call for a fake API on this machine at `port`.
  The default entry `\"anthropic\"` gets its address, in both."
  [port]
  (let [s (assoc-in settings [:providers "anthropic" :url] (str "http://127.0.0.1:" port "/v1/messages"))]
    [s (talk-request-to (get-in s [:providers "anthropic"]))]))

(defn- wait-for
  "The first value of `f` that is neither `nil` nor `false`, asked every 50 ms for 5 s.
  It is `nil` when there is none by then."
  [f]
  (loop [n 0]
    (or (f)
        (when (< n 100) (Thread/sleep 50) (recur (inc n))))))

(defn- wait-for-reply
  "The reply with the id `id` among the messages in `sent`, once it is there."
  [sent id]
  (wait-for #(first (filter (fn [m] (= id (:id m))) @sent))))

(deftest a-call-streams-events-then-replies
  (let [seen (atom nil)
        api (hk/run-server (fn [req] (reset! seen (slurp (:body req)))
                             {:status 200 :headers {"content-type" "text/event-stream"} :body talk-stream})
                           {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        [s req] (api-at (hk/server-port api))
        [spar ctx] (context sent "k" s)]
    (try
      (spar/handle spar ctx req)
      (let [reply (wait-for-reply sent 7)
            events (filter :event @sent)]
        (testing "the events carry the call's key, not the request's id, and the reply is an :ok with every reply key"
          (is (seq events))
          (is (every? #(= 70 (:call %)) events))
          (is (every? sp/events (map :event events)))
          (is (= :ok (:status reply)))
          (is (every? #(contains? reply %) (get-in sp/ops [:spar/call :reply]))))
        (testing "the reply holds the newest turn as sent, and the file the call named"
          (is (= :user (get-in reply [:asked :role])))
          (is (some #(str/includes? % "<file path=\"idea.md\">\nCards.") (get-in reply [:asked :texts])))
          (is (str/includes? @seen "Cards.")))
        (testing "a call that ended is no longer running"
          (is (empty? @(:calls spar)))))
      (finally (hk/server-stop! api)))))

(deftest a-call-goes-with-the-options-of-its-role
  (let [seen (atom nil)
        api (hk/run-server (fn [req] (reset! seen (slurp (:body req)))
                             {:status 200 :headers {"content-type" "text/event-stream"} :body talk-stream})
                           {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        [s] (api-at (hk/server-port api))
        s (assoc-in s [:providers "anthropic" :by-role] {:talk {:options {:effort "low"}}})
        [spar ctx] (context sent "k" s)]
    (try
      (spar/handle spar ctx (talk-request-to (get-in s [:providers "anthropic"])))
      (is (= :ok (:status (wait-for-reply sent 7))))
      (testing "a talk call sends the effort its role sets, and the entry's other options"
        (is (str/includes? @seen "\"effort\":\"low\""))
        (is (str/includes? @seen "\"ttl\":\"1h\"")))
      (finally (hk/server-stop! api)))))

(deftest a-finished-call-records-its-spend
  (let [api (hk/run-server (fn [_] {:status 200 :headers {"content-type" "text/event-stream"} :body talk-stream})
                           {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        recorded (atom [])
        [s req] (api-at (hk/server-port api))
        [spar ctx] (context sent "k" s)]
    (try
      (spar/handle spar (assoc ctx :record! #(swap! recorded conj %)) req)
      (let [reply (wait-for-reply sent 7)
            [spent :as all] (wait-for #(seq @recorded))]
        (testing "the call's answer comes first, then its one spend"
          (is (= :ok (:status reply)))
          (is (= 1 (count all))))
        (testing "the spend is the call's, with the entry as the talk role used it"
          (is (inst? (:spend/at spent)))
          (is (= [:exploration :talk "anthropic"] ((juxt :spend/assistant :spend/role :spend/provider) spent)))
          (is (= (get-in s [:providers "anthropic" :model]) (:spend/asked spent)))
          (is (= (:usage reply) (:spend/usage spent)))
          (is (= (:model reply) (:spend/model spent)))
          (is (= {:effort "medium" :cache-ttl "1h"} (:spend/options spent)))))
      (finally (hk/server-stop! api)))))

(deftest a-call-that-fails-records-nothing
  (let [api (hk/run-server (fn [_] {:status 401 :body "no"}) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        recorded (atom [])
        [s req] (api-at (hk/server-port api))
        [spar ctx] (context sent "k" s)]
    (try
      (spar/handle spar (assoc ctx :record! #(swap! recorded conj %)) req)
      (is (= :error (:status (wait-for-reply sent 7))))
      (Thread/sleep 100)
      (is (empty? @recorded))
      (finally (hk/server-stop! api)))))

(deftest a-call-that-fails-at-once-is-not-left-running
  (let [api (hk/run-server (fn [_] {:status 401 :body "no"}) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        sent (atom [])
        [s req] (api-at (hk/server-port api))
        [spar ctx] (context sent "k" s)]
    (try
      (spar/handle spar ctx req)
      (is (= {:id 7 :status :error :message "The API key was not accepted."} (wait-for-reply sent 7)))
      (Thread/sleep 100)
      (is (empty? @(:calls spar)))
      (finally (hk/server-stop! api)))))

(deftest an-unknown-recipe
  (is (= {:id 7 :status :error :message "Unknown recipe: :exploration :dance"}
         (answer (context (atom []) "k" settings) (assoc talk-request :recipe :dance))))
  (testing "an assistant with no recipes is unknown too"
    (is (= {:id 7 :status :error :message "Unknown recipe: :poem :talk"}
           (answer (context (atom []) "k" settings) (assoc talk-request :assistant :poem))))))

(deftest whether-a-key-is-ready
  (are [env ready] (= ready (spar/key-ready? env entry))
    {"ANTHROPIC_API_KEY" "k"} true
    {}                        false
    {"ANTHROPIC_API_KEY" ""}  false)
  (testing "an entry with no key variable needs none"
    (is (spar/key-ready? {} (dissoc entry :key-env)))))

(deftest why-a-call-is-refused
  (let [data (request/load-data)
        resolve (seam/resolver (str (fs/create-temp-dir)))
        env {"ANTHROPIC_API_KEY" "k"}
        refusal (fn [settings-now getenv req] (spar/refusal data settings-now resolve getenv req))]
    (testing "a call that may be made has no refusal"
      (is (nil? (refusal settings env (assoc-in talk-request [:parts :read :files] [])))))
    (testing "each reason, as a status and a sentence, the first that holds"
      (is (= [:error "Unknown recipe: :exploration :dance"] (refusal settings env (assoc talk-request :recipe :dance))))
      (is (= [:conflict spar/settings-changed] (refusal settings env (assoc-in talk-request [:provider :model] "other"))))
      (is (= [:error "Not a file in this project: ../secret"]
             (refusal settings env (assoc-in talk-request [:parts :read :files] ["../secret"]))))
      (is (= [:error ".env is never sent: it matches .env."]
             (refusal settings env (assoc-in talk-request [:parts :read :files] [".env"]))))
      (is (= :unavailable (first (refusal settings {} (assoc-in talk-request [:parts :read :files] []))))))))

(deftest every-recipe-streams-known-events
  (doseq [[kind by-role] (:recipes (request/load-data))
          [role {:keys [stream]}] by-role
          ev (keep identity (mapcat (juxt :event :started) stream))]
    (is (contains? sp/events ev) (str kind " " role " " ev))))

(deftest no-key
  (let [reply (answer (context (atom []) nil settings) talk-request)]
    (is (= :unavailable (:status reply)))
    (is (str/includes? (:message reply) "ANTHROPIC_API_KEY"))))

(deftest a-file-outside-the-project
  (let [reply (answer (context (atom []) "k" settings)
                      (assoc-in talk-request [:parts :read :files] ["../secret"]))]
    (is (= {:id 7 :status :error :message "Not a file in this project: ../secret"} reply))))

(deftest a-missing-part
  (let [reply (answer (context (atom []) "k" settings)
                      (update talk-request :parts dissoc :document))]
    (is (= {:id 7 :status :error :message "The call lacks the parts :document."} reply))))

(deftest stopping-a-call-that-is-not-running
  (is (= {:id 8 :status :ok}
         (answer (context (atom []) "k" settings) {:op :spar/stop :id 8 :call 7}))))

(deftest an-entry-the-settings-no-longer-give
  (let [sp+ctx (context (atom []) "k" settings)]
    (testing "a call whose entry differs from the settings file's is refused, and says to try again"
      (is (= {:id 7 :status :conflict :message spar/settings-changed}
             (answer sp+ctx (assoc-in talk-request [:provider :model] "other")))))
    (testing "an entry whose prices came back from the browser as whole numbers is the same entry"
      (is (spar-config/same-entry? (assoc-in entry [:prices "claude-opus-5-5" :input] 4) entry))
      (is (not (spar-config/same-entry? (assoc-in entry [:prices "claude-opus-5-5" :input] 5) entry))))
    (testing "so is a call to an entry the settings file does not have"
      (is (= :conflict (:status (answer sp+ctx (assoc-in talk-request [:provider :name] "gone")))))))
  (testing "an entry with no key variable sends no key, and needs none"
    (let [sent (atom [])
          local {:adapter :anthropic :model "m" :url "http://127.0.0.1:1/v1/messages"}
          resolved (assoc (merge {:max-output 64000 :talk-limit 100000 :talk-drop 0.5 :diff-limit 0.5} local) :name "local")
          [spar ctx] (context sent nil (assoc settings :provider "local" :providers {"local" resolved}))]
      (spar/handle spar ctx (assoc talk-request :provider resolved))
      (is (= "Could not reach the API." (:message (wait-for-reply sent 7)))))))

(deftest each-clojure-run-gets-a-namespace-of-its-own
  (let [scratch (fn [repl]
                  (let [sent (atom [])]
                    (spar/handle (spar/start) {:reply! (fn [id status extra] (swap! sent conj (assoc extra :id id :status status)))}
                                 {:op :spar/scratch-ns :id 9 :path "src/app/a.clj" :text "(ns app.a)" :experiment 3 :repl repl})
                    (:ns (first @sent))))
        [a b] [(scratch :clj) (scratch :clj)]]
    (testing "two runs of the same experiment in Clojure get two names, each with its number"
      (is (re-matches #"bareedit\.scratch\.app\.a\.experiment-3-[a-z2-9]{5}" a))
      (is (not= a b)))
    (testing "a run in ClojureScript gets the file's one scratch namespace"
      (is (= "bareedit.scratch.app.a" (scratch :cljs))))))
