(ns bare-edit.spar.talk-test
  "Tests what follows from the facts of a session.
  That is the moment, the cut, the messages sent, the cost and the exit."
  (:require [bare-edit.spar.anchors :as anchors]
            [bare-edit.spar.talk :as talk]
            [clojure.test :refer [are deftest is testing]]))

(def ^:private doc
  "The document of the session, as every call sent it."
  "# Exploration\n\n## Assumptions\n\n- My notes hold good questions.\n")

(defn- call
  "A talk call with the id `id` and the cut `from`, the id of the first talk call it sent."
  [id from]
  {:t id :call/id id :call/recipe :talk :call/version 0 :call/document doc :call/files [] :call/from from
   :call/provider {:name "anthropic" :model "m" :prices {"m" {:input 1.0 :output 2.0}}}})

(defn- reply
  "The reply to the call `id`, with `input` tokens read from the cache."
  [id input]
  {:t id :reply/call id :reply/model "m" :reply/stop-reason :end :reply/stopped false
   :reply/asked {:role :user :texts [(str "message " id)]}
   :reply/usage {:input 4 :cache-read input :cache-write 100 :cache-write-1h 0 :output 300}
   :reply/answered {:role :assistant :text (str "reply " id)
              :provider-data {:content [{:type "thinking" :thinking "" :signature (str "sig" id)}
                                        {:type "text" :text (str "reply " id)}]}}})

(def ^:private session
  "A session of three talk calls, the last with a suggestion that is still pending."
  {:changes []
   :reads [{:t 1 :read/op :read :read/path "a.md"} {:t 2 :read/op :read :read/path "b.md"}
           {:t 3 :read/op :forget :read/path "a.md"}]
   :talk [{:t 10 :turn/role :developer :turn/call 1 :turn/text "Hi"}
          {:t 11 :turn/role :assistant :turn/call 1 :turn/move :restate :turn/text "So ..."}
          {:t 20 :turn/role :developer :turn/call 2 :turn/text "Yes"}
          {:t 21 :turn/role :assistant :turn/call 2 :turn/move :ask :turn/text "Why?"}
          {:t 30 :turn/role :developer :turn/call 3 :turn/text "Because"}
          {:t 31 :turn/role :assistant :turn/call 3 :turn/move :challenge :turn/text "Then ..."}]
   :notes []
   :calls [(call 1 1) (call 2 1) (call 3 1)]
   :replies [(reply 1 1000) (reply 2 2000) (reply 3 3000)]
   :suggestions [{:t 22 :suggestion/id 1 :suggestion/call 2 :suggestion/source :move
                  :suggestion/section "Assumptions" :suggestion/op :add :suggestion/find ""
                  :suggestion/text "- x" :suggestion/version 0 :suggestion/at [60 60]}
                 {:t 32 :suggestion/id 2 :suggestion/call 3 :suggestion/source :move
                  :suggestion/section "Assumptions" :suggestion/op :replace
                  :suggestion/find "good questions" :suggestion/text "marked parts"
                  :suggestion/version 0 :suggestion/at [45 59]}]
   :decisions [{:t 25 :decision/suggestion 1 :decision/answer :accepted :decision/version 0}]
   :reviews []})

(deftest computed
  (testing "an empty session has every key, no facts, and version 0"
    (is (= 0 (talk/next-t talk/empty-session)))
    (is (= 0 (talk/version talk/empty-session)))
    (is (every? #(contains? talk/empty-session %) (keys session))))
  (testing "the next time mark counts every fact, decisions included"
    (is (= 18 (talk/next-t session))))
  (testing "the version is that of the latest change"
    (is (= 7 (talk/version (assoc session :changes [{:change/version 6} {:change/version 7}])))))
  (testing "the next change makes the version after it, and the first change makes 1"
    (is (= 8 (talk/next-version (assoc session :changes [{:change/version 6} {:change/version 7}]))))
    (is (= 1 (talk/next-version (assoc session :changes [])))))
  (testing "no call runs while every call has a reply"
    (is (nil? (talk/running session)))
    (is (= 4 (:call/id (talk/running (update session :calls conj (call 4 1)))))))
  (testing "a failed call ends, and is left out of the talk"
    (let [failed (-> session (update :calls conj (call 4 1)) (update :replies conj {:t 40 :reply/call 4 :reply/error "busy"}))]
      (is (nil? (talk/running failed)))
      (is (= [1 2 3] (map :call/id (talk/talk-calls failed))))))
  (testing "a call is found by its id, and a failed reply names its call and the message"
    (is (= (call 2 1) (talk/call-of session 2)))
    (is (nil? (talk/call-of session 9)))
    (is (= {:reply/call 4 :reply/error "busy"} (talk/failed-reply (call 4 1) "busy"))))
  (testing "a reply is usable when it is there, did not fail and has no problem"
    (is (talk/usable? (reply 1 1000)))
    (are [r] (not (talk/usable? r))
      nil
      {:reply/call 4 :reply/error "busy"}
      (assoc (reply 4 4000) :reply/problem "The reply does not have the expected shape: {")))
  (testing "a reply with a problem ends its call, and is left out of the talk"
    (let [unfit (-> session
                    (update :calls conj (call 4 1))
                    (update :replies conj (assoc (reply 4 4000) :reply/problem "The reply does not have the expected shape: {")))]
      (is (nil? (talk/running unfit)))
      (is (= [1 2 3] (map :call/id (talk/talk-calls unfit))))
      (is (= 16 (:input (talk/usage unfit))))))
  (testing "the files read now follow read and forget, in the order of their latest read"
    (is (= ["b.md"] (talk/files-now (:reads session))))
    (is (= ["b.md" "a.md"] (talk/files-now (conj (:reads session) {:t 4 :read/op :read :read/path "a.md"}))))))

(deftest the-moment
  (testing "a bare yes answers the suggestion of the latest reply while it is pending"
    (is (= {:latest 2 :exit-question? false} (talk/input-context session))))
  (testing "once it is answered, or when the latest reply made none, there is none"
    (is (nil? (talk/latest-pending (update session :decisions conj
                                                {:t 40 :decision/suggestion 2 :decision/answer :rejected}))))
    (is (nil? (talk/latest-pending (assoc-in session [:suggestions 1 :suggestion/source] :review)))))
  (testing "the exit question is the moment only while it is the latest thing in the pane"
    (let [asked (update session :notes conj {:t 40 :text "3 pending" :kind :exit-question})]
      (is (:exit-question? (talk/input-context asked)))
      (is (not (:exit-question? (talk/input-context
                                 (update asked :talk conj {:t 41 :turn/role :developer :turn/call 5 :turn/text "wait"})))))))
  (testing "what became of the latest reply's suggestion, as data"
    (is (= {:id 2 :status :pending} (talk/last-result session)))
    (is (nil? (talk/last-result (assoc-in session [:suggestions 1 :suggestion/source] :review))))))

(deftest decisions
  (testing "the latest decision on a suggestion counts, and earlier ones stay as facts"
    (let [twice (update session :decisions conj (assoc (talk/decision 1 :rejected 0) :t 40))]
      (is (= :rejected (:decision/answer (talk/decision-of twice 1))))
      (is (= 2 (count (:decisions twice)))))))

(deftest an-evaluation
  (let [long (apply str (repeat (inc talk/result-limit) "x"))
        e {:repl :clj :path "a.clj" :text-hash 7 :form "(f)" :status :ok :value long :out "" :extra 1}
        fact (talk/evaluation e 2 :sent)]
    (testing "the editor's evaluation becomes a fact of the thread, from its source"
      (is (= {:evaluation/repl :clj :evaluation/path "a.clj" :evaluation/text-hash 7
              :evaluation/form "(f)" :evaluation/status :ok :evaluation/out ""
              :evaluation/thread 2 :evaluation/source :sent}
             (dissoc fact :evaluation/value))))
    (testing "its value is cut, and keys it does not keep are left out"
      (is (= (talk/cut long) (:evaluation/value fact)))
      (is (not (contains? fact :evaluation/err))))))

(deftest suggestions-of-a-move
  (testing "the suggestions of a call's move, and the id of the next suggestion"
    (is (= [2] (talk/move-suggestions session 3)))
    (is (= [] (talk/move-suggestions session 9)))
    (is (= 3 (talk/next-suggestion-id session)))))

(deftest conflicts
  (testing "a point that overlaps an earlier point of the same call conflicts, before its review ends"
    (let [point (fn [t id call at]
                  {:t t :suggestion/id id :suggestion/call call :suggestion/source :review
                   :suggestion/op :replace :suggestion/find "c" :suggestion/text "d"
                   :suggestion/version 0 :suggestion/at at})
          p1 (point 60 7 9 [10 20])
          p2 (point 61 8 9 [15 25])
          p3 (point 62 9 10 [15 25])
          s (update session :suggestions into [p1 p2 p3])]
      (is (= {:status :conflicting :with 7} (talk/suggestion-status s p2)))
      (is (= {:with 7} (talk/why-not-pending (talk/suggestion-status s p2))))
      (is (= {} (talk/why-not-pending (talk/suggestion-status s p1))))
      (is (= :pending (:status (talk/suggestion-status s p1))))
      (is (= :pending (:status (talk/suggestion-status s p3)))))))

(deftest the-cut
  (let [entry (fn [limit drop] {:talk-limit limit :talk-drop drop})
        many (assoc session
                    :calls (mapv #(call % 1) (range 1 13))
                    :replies (mapv #(reply % 99999) (range 1 13)))]
    (testing "it is the id of a call, and stays while the last call's input is under the limit"
      (is (= 1 (talk/next-from session (entry 10000 0.5) 4))))
    (testing "past the limit it moves on by the entry's share of the calls after it, at least one"
      (is (= 2 (talk/next-from session (entry 3000 0.25) 4)))
      (is (= 2 (talk/next-from session (entry 3000 0.5) 4))))
    (testing "it always keeps the last call"
      (let [one (-> session (update :calls subvec 2) (update :replies subvec 2))]
        (is (= 3 (talk/next-from one (entry 10 0.5) 4)))))
    (testing "with many calls it moves by the share: a quarter of twelve is three, a half six"
      (is (= 4 (talk/next-from many (entry 1000 0.25) 13)))
      (is (= 7 (talk/next-from many (entry 1000 0.5) 13))))
    (testing "with no earlier call the cut is the new call itself"
      (is (= 1 (talk/next-from talk/empty-session (entry 10 0.5) 1))))))

(deftest the-same-past
  (are [made request ok] (= ok (talk/same-past? made request))
    {:prompt "talk" :from 1} {:prompt "talk" :from 1} true
    {:prompt "talk" :from 1} {:prompt "talk" :from 2} false
    {:prompt "talk" :from 1} {:prompt "exit" :from 1} false))

(deftest earlier-turns
  (let [prompt-of {:talk "talk" :exit-check "exit"}
        kept (fn [session request] (map #(contains? % :provider-data)
                                        (talk/earlier-turns session request prompt-of)))
        answers (fn [request] (take-nth 2 (rest (kept session request))))]
    (testing "every earlier call sends its asked turn and its answer, provider data included"
      (is (= 6 (count (talk/earlier-turns session {:prompt "talk" :from 1 :provider "anthropic" :model "m"} prompt-of))))
      (is (= [(:reply/asked (reply 1 0)) (:reply/answered (reply 1 0))]
             (take 2 (talk/earlier-turns session {:prompt "talk" :from 1 :provider "anthropic" :model "m"} prompt-of))))
      (is (= [true true true] (answers {:prompt "talk" :from 1 :provider "anthropic" :model "m"}))))
    (testing "after the cut moved, the calls before it are left out and the rest lose their provider data"
      (is (= [false false] (answers {:prompt "talk" :from 2 :provider "anthropic" :model "m"}))))
    (testing "under another system prompt, no reply keeps its provider data"
      (is (= [false false false] (answers {:prompt "exit" :from 1 :provider "anthropic" :model "m"}))))
    (testing "the turns of the developer never hold provider data"
      (is (every? false? (take-nth 2 (kept session {:prompt "talk" :from 1 :provider "anthropic" :model "m"})))))
    (testing "a reply that did not finish goes without its provider data, but keeps its text"
      (let [stopped (-> session
                        (assoc-in [:replies 1 :reply/stopped] true)
                        (assoc-in [:replies 2 :reply/stop-reason] :limit))
            turns (talk/earlier-turns stopped {:prompt "talk" :from 1 :provider "anthropic" :model "m"} prompt-of)]
        (is (= [true false false] (map #(contains? % :provider-data) (take-nth 2 (rest turns)))))
        (is (= ["reply 1" "reply 2" "reply 3"] (map :text (take-nth 2 (rest turns)))))))
    (testing "a reply stopped before it wrote sends only its asked turn"
      (let [silent (fn [text] (-> session
                                  (assoc-in [:replies 1 :reply/stopped] true)
                                  (assoc-in [:replies 1 :reply/answered] (cond-> {:role :assistant} text (assoc :text text)))))]
        (doseq [text ["" "  \n" nil]]
          (let [turns (talk/earlier-turns (silent text) {:prompt "talk" :from 1 :provider "anthropic" :model "m"} prompt-of)]
            (is (= 5 (count turns)))
            (is (= [:user :assistant :user :user :assistant] (map :role turns)))
            (is (= (:reply/asked (reply 2 0)) (nth turns 2)))))))
    (testing "for another provider, or a model other than the one that answered, no reply keeps its provider data"
      (is (= [false false false] (answers {:prompt "talk" :from 1 :provider "local" :model "m"})))
      (is (= [false false false] (answers {:prompt "talk" :from 1 :provider "anthropic" :model "m2"})))
      (is (= [false true true] (map #(contains? % :provider-data)
                                    (take-nth 2 (rest (talk/earlier-turns (update-in session [:replies 0] dissoc :reply/model)
                                                                          {:prompt "talk" :from 1 :provider "anthropic" :model "m"}
                                                                          prompt-of)))))))
    (testing "when the cut is the new call itself there are no earlier turns"
      (is (empty? (talk/earlier-turns session {:prompt "talk" :from 4 :provider "anthropic" :model "m"} prompt-of))))))

(deftest usage-and-cost
  (let [u (talk/usage session)]
    (is (= {:input 12 :cache-read 6000 :cache-write 300 :cache-write-1h 0 :output 900} u))
    (let [prices {:input 4.0 :cache-read 0.2 :cache-write 5.0 :cache-write-1h 8.0 :output 20.0}
          want (+ (* 12 4.0) (* 6000 0.2) (* 300 5.0) (* 900 20.0))]
      (is (< (Math/abs (- want (* 1e6 (talk/cost u prices)))) 1e-6)))
    (is (nil? (talk/cost u nil))))
  (testing "usage is an open map: every kind but output is input, and a kind without a price costs nothing"
    (let [u {:input 10 :cache-read 5 :reasoning 7 :output 3}]
      (is (= 22 (talk/input-tokens u)))
      (is (= 0 (talk/input-tokens nil)))
      (is (< (Math/abs (- (+ (* 10 1.0) (* 3 2.0)) (* 1e6 (talk/cost u {:input 1.0 :output 2.0})))) 1e-6))))
  (testing "what a session cost adds up each reply at the prices its call carried, for the model that answered"
    (let [want (/ (* 3 (+ (* 1.0 4) (* 2.0 300))) 1e6)
          near? (fn [{:keys [dollars]}] (< (Math/abs (- want dollars)) 1e-12))
          priced (update session :replies (fn [rs] (mapv #(assoc % :reply/usage {:input 4 :output 300}) rs)))]
      (testing "with tokens of kinds the prices lack, it is partial"
        (is (near? (talk/spent session)))
        (is (true? (:partial? (talk/spent session)))))
      (is (near? (talk/spent priced)))
      (is (false? (:partial? (talk/spent priced))))
      (is (true? (:partial? (talk/spent (assoc-in priced [:replies 0 :reply/model] "other")))))
      (testing "a dated snapshot of the model asked for has its prices, another model has none"
        (let [asked (get-in priced [:calls 0 :call/provider :model])
              as (fn [m] (talk/spent (update priced :replies (fn [rs] (mapv #(assoc % :reply/model m) rs)))))]
          (is (= (talk/spent priced) (as (str asked "-2025-08-07"))))
          (is (nil? (as (str asked "x-2025-08-07"))))
          (is (nil? (as (str "x-" asked)))))))
    (is (nil? (talk/spent (update session :calls (fn [cs] (mapv #(update % :call/provider dissoc :prices) cs)))))))
  (testing "the usage of a session sums the kinds its replies report"
    (is (= {:input 3 :output 4 :reasoning 2}
           (talk/usage {:replies [{:reply/usage {:input 1 :output 2}} {:reply/usage {:input 2 :output 2 :reasoning 2}}
                                  {:reply/call 9 :reply/error "busy"}]})))))

(deftest a-role-of-its-own-model-is-priced-as-that-model
  (let [own (-> session
                (update :calls (fn [cs] (mapv (fn [c] (-> c
                                                          (assoc-in [:call/provider :by-role (:call/recipe c) :model] "small")
                                                          (assoc-in [:call/provider :prices "small"] {:input 1.0 :output 1.0})))
                                              cs)))
                (update :replies (fn [rs] (mapv #(assoc % :reply/model "small-2026-12-01" :reply/usage {:input 4 :output 300}) rs))))]
    (testing "each reply is priced as its role's model, a dated snapshot of it too"
      (is (< (Math/abs (- (/ (* 3 304) 1e6) (:dollars (talk/spent own)))) 1e-12))
      (is (false? (:partial? (talk/spent own)))))))

(deftest an-assistant-of-its-own-model-is-priced-as-that-model
  (let [own (fn [kind]
              (-> session
                  (assoc :kind kind)
                  (update :calls (fn [cs] (mapv #(-> %
                                                     (assoc-in [:call/provider :by-assistant :coding (:call/recipe %) :model] "small")
                                                     (assoc-in [:call/provider :prices "small"] {:input 1.0 :output 1.0}))
                                                cs)))
                  (update :replies (fn [rs] (mapv #(assoc % :reply/model "small-2026-12-01" :reply/usage {:input 4 :output 300}) rs)))))]
    (testing "a coding session's replies are priced as the coding assistant's model, a dated snapshot of it too"
      (is (< (Math/abs (- (/ (* 3 304) 1e6) (:dollars (talk/spent (own :coding))))) 1e-12)))
    (testing "the same calls in another assistant's session went to the entry's model, so the snapshot has no price"
      (is (nil? (talk/spent (own :exploration)))))))

(deftest exit
  (testing "with a suggestion pending, the exit asks, and counts the new ones"
    (let [checked (-> session
                      (update :calls conj (assoc (call 4 1) :call/recipe :exit-check))
                      (update :suggestions conj {:t 50 :suggestion/id 3 :suggestion/call 4
                                                 :suggestion/source :exit-check
                                                 :suggestion/section "Assumptions" :suggestion/op :add
                                                 :suggestion/find "" :suggestion/text "- y"
                                                 :suggestion/version 0 :suggestion/at [60 60]}))]
      (is (= {:pending 1 :new 0} (talk/exit-outcome session)))
      (is (= {:pending 2 :new 1} (talk/exit-outcome checked)))))
  (testing "with nothing pending, the session can close"
    (is (= :close (talk/exit-outcome (update session :decisions conj
                                                               {:t 40 :decision/suggestion 2
                                                                :decision/answer :rejected})))))
  (testing "with a message waiting, the session waits, also when something is pending"
    (is (= :wait (talk/exit-outcome (assoc session :queued [{:message/text "Hi"}]))))))

(deftest what-no-gives
  (is (= :dismissed (talk/declined {:suggestion/op :point})))
  (is (= :rejected (talk/declined {:suggestion/op :replace})))
  (is (= :rejected (talk/declined {:suggestion/op :add}))))

(deftest following-only-the-new-changes
  (let [s {:suggestion/id 1 :suggestion/at [10 20] :suggestion/version 0}
        edit (fn [v e] {:change/version v :change/by :developer :change/edits [e]})
        steps [(edit 1 [0 0 "ab"]) (edit 2 [30 31 ""]) (edit 3 [15 15 "x"]) (edit 4 [0 0 "c"])]
        sessions (reductions (fn [sess c] (update sess :changes conj c))
                             {:changes [] :suggestions [s]}
                             steps)]
    (testing "after each change, the kept answer is the one computed from the start"
      (doseq [sess sessions]
        (is (= (anchors/anchor-now s (:changes sess)) (talk/anchor-of sess s)))))
    (testing "a touched anchor stays touched"
      (is (:touched (talk/anchor-of (last sessions) s))))
    (testing "changes that do not go on from those seen are followed from the start"
      (let [other {:changes [(edit 1 [0 0 "zzz"])] :suggestions [s]}]
        (is (= {:range [13 23]} (talk/anchor-of other s)))))))

(deftest stepping-back
  (let [replied (fn [moves]
                  {:talk (vec (mapcat (fn [m] [{:turn/role :developer} {:turn/role :assistant :turn/move m}])
                                      moves))})]
    (testing "until as many replies as allowed went without stepping back, there is no pace"
      (is (nil? (talk/pace (replied (repeat (dec talk/step-back-after) :ask))))))
    (testing "then it is the replies since the latest reflect or next-step move"
      (is (= talk/step-back-after (talk/pace (replied (repeat talk/step-back-after :ask)))))
      (is (= talk/step-back-after (talk/pace (replied (concat [:ask :reflect] (repeat talk/step-back-after :restate)))))))
    (testing "a reply that steps back starts the count over"
      (is (nil? (talk/pace (replied (concat (repeat talk/step-back-after :ask) [:next-step]))))))))

(deftest the-latest-review-of-the-whole-document
  (testing "a review is of the whole document unless it is of the changes"
    (is (talk/whole? {:call/scope :whole}))
    (is (not (talk/whole? {:call/scope :changes}))))
  (let [reviewed (-> session
                     (update :calls into [{:t 40 :call/id 4 :call/recipe :review :call/scope :whole}
                                          {:t 50 :call/id 5 :call/recipe :review :call/scope :changes}])
                     (assoc :reviews [{:t 41 :review/call 4 :review/checks []}
                                      {:t 51 :review/call 5 :review/checks []}]))]
    (testing "a review of the changes is passed over"
      (is (= 4 (:review/call (talk/latest-whole-review reviewed)))))
    (testing "before any review there is none"
      (is (nil? (talk/latest-whole-review session))))))
