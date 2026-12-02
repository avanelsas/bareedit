(ns bare-edit.assistant.transport-test
  "Tests sending a request and reading its streamed reply, against a fake API on this machine."
  (:require [bare-edit.assistant.anthropic :as anthropic]
            [bare-edit.assistant.request :as request]
            [bare-edit.assistant.transport :as transport]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [org.httpkit.server :as hk]))

(def ^:private talk-stream
  "A talk reply recorded from the real API."
  (slurp "spar/test/fixtures/assistant/talk.sse"))

(def ^:private data
  "The recipes and schemas from the resources."
  (request/load-data))

(def ^:private body
  "A request body."
  {:model "m"})

(def ^:private schema
  "The schema of a talk reply."
  (request/schema (:schemas data) (get-in data [:recipes :exploration :talk :schema]) {:kind :exploration :stage :exploration}))

(def ^:private busy
  "The statuses that mean the Anthropic API is busy."
  (:busy anthropic/adapter))

(defn- with-api
  "Calls `f` with the address of a fake API, and stops the API after.
  The API answers with `handler`, a Ring handler."
  [handler f]
  (let [server (hk/run-server handler {:ip "127.0.0.1" :port 0 :legacy-return-value? false})]
    (try (f (str "http://127.0.0.1:" (hk/server-port server) "/v1/messages"))
         (finally (hk/server-stop! server)))))

(defn- call
  "Starts a call to `url` and returns `{:events :done :stop!}`.
  That is an atom of the browser events, a promise of the result, and the function that
  stops the call."
  [url]
  (let [events (atom []) done (promise)
        stop! (transport/start! {:adapter anthropic/adapter :url url :key "test-key" :body body :schema schema
                                 :stream (get-in data [:recipes :exploration :talk :stream])
                                 :on-event #(swap! events conj %) :on-done #(deliver done %)
                                 :waits [10 10]})]
    {:events events :done done :stop! stop!}))

(def ^:private sse
  "The headers of a server-sent event stream."
  {"content-type" "text/event-stream"})

(deftest a-whole-reply
  (let [seen (atom nil)]
    (with-api (fn [req] (reset! seen req) {:status 200 :headers sse :body talk-stream})
      (fn [url]
        (let [{:keys [events done]} (call url)
              result (deref done 5000 ::timeout)]
          (testing "the events arrive, and the result holds the reply"
            (is (= :assistant/move (:event (first @events))))
            (is (= :end (:stop-reason result)))
            (is (string? (get-in result [:value :text]))))
          (testing "the request carries the key, the API version and the body as JSON"
            (is (= "test-key" (get-in @seen [:headers "x-api-key"])))
            (is (= (:header/anthropic-version anthropic/adapter) (get-in @seen [:headers "anthropic-version"])))
            (is (= "m" (:model (json/parse-string (slurp (:body @seen)) true))))))))))

(deftest what-to-do-with-an-answer
  (are [status waits stopped? want] (= want (transport/next-step busy status waits stopped?))
    200 [10] false :read
    529 [10] false [:retry 10]
    503 [10] false [:retry 10]
    429 [10] false [:retry 10]
    529 []   false :fail
    529 [10] true  :stopped
    200 [10] true  :stopped
    401 [10] false :fail
    404 [10] false :fail
    nil [10] false :fail))

(deftest the-words-of-a-failure
  (are [status detail want] (= want (transport/problem-text busy status detail))
    nil nil   "Could not reach the API."
    401 "Bad" "The API key was not accepted."
    529 nil   "The service is busy. Try again in a moment."
    429 "No credit." "The service is busy. Try again in a moment. The API said: No credit."
    404 nil   "The API answered with status 404."
    400 "Bad." "The API answered with status 400: Bad."))

(deftest a-busy-service-is-tried-again
  (let [tries (atom 0)]
    (with-api (fn [_] (if (< (swap! tries inc) 3)
                        {:status 529 :body "overloaded"}
                        {:status 200 :headers sse :body talk-stream}))
      (fn [url]
        (let [result (deref (:done (call url)) 5000 ::timeout)]
          (is (= 3 @tries))
          (is (= :end (:stop-reason result))))))))

(deftest what-the-api-said
  (are [text want] (= want (transport/api-message [:error :message] text))
    "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\" Bad. \"}}" "Bad."
    "{\"error\":{\"message\":\"\"}}" nil
    "plain text" nil
    nil nil))

(deftest failures-say-why
  (with-api (fn [_] {:status 401 :body "no"})
    (fn [url]
      (is (= {:error "The API key was not accepted."} (deref (:done (call url)) 5000 ::timeout)))))
  (with-api (fn [_] {:status 529 :body "overloaded"})
    (fn [url]
      (is (= {:error "The service is busy. Try again in a moment."} (deref (:done (call url)) 5000 ::timeout)))))
  (testing "a busy service that says why keeps its words, since a wait may not help"
    (with-api (fn [_] {:status 429
                       :body (json/generate-string {:error {:message "You exceeded your current quota."
                                                            :code    "insufficient_quota"}})})
      (fn [url]
        (is (= {:error "The service is busy. Try again in a moment. The API said: You exceeded your current quota."}
               (deref (:done (call url)) 5000 ::timeout))))))
  (testing "a refused request says what the API said was wrong"
    (with-api (fn [_] {:status 400
                       :body (json/generate-string {:type "error"
                                                    :error {:type "invalid_request_error"
                                                            :message "prompt is too long: 212000 tokens > 200000 maximum"}})})
      (fn [url]
        (is (= {:error "The API answered with status 400: prompt is too long: 212000 tokens > 200000 maximum"}
               (deref (:done (call url)) 5000 ::timeout)))))
    (with-api (fn [_] {:status 400 :body "bad"})
      (fn [url]
        (is (= {:error "The API answered with status 400."} (deref (:done (call url)) 5000 ::timeout))))))
  (testing "no answer at all says why, in :cause"
    (let [r (deref (:done (call "http://127.0.0.1:1/v1/messages")) 5000 ::timeout)]
      (is (= "Could not reach the API." (:error r)))
      (is (string? (:cause r))))))

(deftest a-stop
  (let [first-part (str/join "\n" (take 30 (str/split-lines talk-stream)))]
    (with-api (fn [req]
                (hk/as-channel req {:on-open (fn [ch]
                                               (hk/send! ch {:status 200 :headers sse :body (str first-part "\n")} false))}))
      (fn [url]
        (let [{:keys [events done stop!]} (call url)]
          (Thread/sleep 500)
          (stop!)
          (let [result (deref done 5000 ::timeout)]
            (testing "a stopped reply keeps what arrived, and says it was stopped"
              (is (:stopped result))
              (is (nil? (:value result)))
              (is (seq @events)))))))))

(deftest an-unreadable-reply
  (with-api (fn [_] {:status 200 :headers sse :body "data: {not json\n\n"})
    (fn [url]
      (let [r (deref (:done (call url)) 5000 ::timeout)]
        (is (= "The reply could not be read." (:error r)))
        (is (string? (:cause r)))))))

(deftest stopped-while-waiting-to-retry
  (let [tries (atom 0)]
    (with-api (fn [_] (swap! tries inc) {:status 529 :body "overloaded"})
      (fn [url]
        (let [events (atom []) done (promise)
              stop! (transport/start! {:adapter anthropic/adapter :url url :key "k" :body body :schema schema
                                       :stream (get-in data [:recipes :exploration :talk :stream])
                                       :on-event #(swap! events conj %) :on-done #(deliver done %)
                                       :waits [300 300]})]
          (Thread/sleep 100)
          (stop!)
          (let [r (deref done 5000 ::timeout)]
            (is (:stopped r))
            (is (nil? (:error r)))
            (testing "the call is not sent again"
              (is (= 1 @tries)))))))))

(deftest the-headers-come-from-the-adapter
  (testing "the key goes under the adapter's header, after its prefix, with each header the adapter names"
    (is (= {"content-type" "application/json" "x-api-key" "k"
            "anthropic-version" (:header/anthropic-version anthropic/adapter)
            "anthropic-beta" (:header/anthropic-beta anthropic/adapter)}
           (transport/headers anthropic/adapter "k")))
    (is (= "Bearer k" (get (transport/headers {:key-header "authorization" :key-prefix "Bearer "} "k") "authorization"))))
  (testing "without a key no key header goes"
    (is (= {"content-type" "application/json"} (transport/headers {:key-header "authorization" :key-prefix "Bearer "} nil)))))

(deftest a-done-line-ends-the-stream
  (let [done-adapter (assoc anthropic/adapter :done "[DONE]")
        stream-text (str/replace talk-stream #"data: \{\"type\":\"message_stop\"[^\n]*" "data: [DONE]\ndata: {not json")]
    (with-api (fn [_] {:status 200 :headers sse :body stream-text})
      (fn [url]
        (let [done (promise)]
          (transport/start! {:adapter done-adapter :url url :key "k" :body body :schema schema
                             :stream (get-in data [:recipes :exploration :talk :stream])
                             :on-event identity :on-done #(deliver done %)})
          (is (= :end (:stop-reason (deref done 5000 ::timeout)))))))))
