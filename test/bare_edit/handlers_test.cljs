(ns bare-edit.handlers-test
  "Tests of how a listener written as data turns a DOM event into the event to dispatch."
  (:require [bare-edit.handlers :as handlers]
            [clojure.test :refer [deftest is testing]]))

(def ^:private keys-data
  "The keys of an input box while a reply runs."
  {:keys [{:key "Enter" :shift? false :event [:spar/submit] :value? true}
          {:key "Escape" :event [:spar/stop]}
          {:key "ArrowUp" :empty? true :event [:spar/recall]}]})

(deftest an-event-vector
  (is (= {:event [:spar/goto 1] :prevent? false}
         (handlers/handled [:spar/goto 1] {:key nil :shift? false :value nil}))))

(deftest an-event-with-the-value
  (testing "the element's value goes last when the data asks for it"
    (is (= {:event [:spar/draft "Hi"] :prevent? false}
           (handlers/handled {:event [:spar/draft] :value? true} {:value "Hi"}))))
  (testing "and not otherwise"
    (is (= {:event [:spar/draft] :prevent? false}
           (handlers/handled {:event [:spar/draft]} {:value "Hi"})))))

(deftest key-bindings
  (testing "Enter sends the box's text and stops the browser's own handling"
    (is (= {:event [:spar/submit "one\ntwo"] :prevent? true}
           (handlers/handled keys-data {:key "Enter" :shift? false :value "one\ntwo"}))))
  (testing "Shift-Enter is left to the box"
    (is (nil? (handlers/handled keys-data {:key "Enter" :shift? true :value "one"}))))
  (testing "a binding with no Shift condition takes the key either way"
    (is (= [:spar/stop] (:event (handlers/handled keys-data {:key "Escape" :shift? true :value ""})))))
  (testing "up recalls only in an empty box"
    (is (= [:spar/recall] (:event (handlers/handled keys-data {:key "ArrowUp" :shift? false :value ""}))))
    (is (nil? (handlers/handled keys-data {:key "ArrowUp" :shift? false :value "a"}))))
  (testing "a key no binding names is left alone"
    (is (nil? (handlers/handled keys-data {:key "a" :shift? false :value ""})))))
