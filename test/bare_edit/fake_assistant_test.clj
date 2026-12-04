(ns bare-edit.fake-assistant-test
  "Tests the settings the fake editor starts with."
  (:require [bare-edit.config :as config]
            [bare-edit.fake-assistant :as fake]
            [clojure.test :refer [deftest is testing]]))

(def ^:private fake-url
  "Where a fake API listens."
  "http://127.0.0.1:4321/v1/messages")

(deftest the-fake-editor-keeps-the-look-but-calls-the-fake-api
  (let [text "{:theme {:preset \"ocean\"} :files {:show [\"drafts\"]} :spar {:provider \"openai\"} :assistant {:model \"x\"}}"
        checked (config/check (fake/settings-text text fake-url))]
    (testing "the look and the file list stay the developer's"
      (is (= "ocean" (get-in checked [:config :preset])))
      (is (= ["drafts"] (get-in checked [:files :show]))))
    (testing "BareSpar uses the default provider, at the fake API's address, with no problem"
      (is (= "anthropic" (get-in checked [:spar :provider])))
      (is (= fake-url (get-in checked [:spar :providers "anthropic" :url])))
      (is (= [] (:problems checked))))))

(deftest settings-that-are-not-a-map-still-call-the-fake-api
  (doseq [text [nil "{:theme" "[1 2]"]]
    (let [checked (config/check (fake/settings-text text fake-url))]
      (is (= fake-url (get-in checked [:spar :providers "anthropic" :url])) (pr-str text))
      (is (= [] (:problems checked)) (pr-str text)))))
