(ns bare-edit.fake-assistant-test
  "Tests the settings the fake editor starts with."
  (:require [bare-edit.config :as config]
            [bare-edit.fake-assistant :as fake]
            [clojure.test :refer [deftest is testing]]))

(deftest the-fake-editor-keeps-the-look-but-not-the-provider
  (let [text "{:theme {:preset \"ocean\"} :files {:show [\"drafts\"]} :spar {:provider \"openai\"} :assistant {:model \"x\"}}"
        checked (config/check (fake/settings-text text))]
    (testing "the look and the file list stay the developer's"
      (is (= "ocean" (get-in checked [:config :preset])))
      (is (= ["drafts"] (get-in checked [:files :show]))))
    (testing "BareSpar's settings are left out, so it uses the default provider, with no problem"
      (is (= "anthropic" (get-in checked [:spar :provider])))
      (is (= [] (:problems checked))))))

(deftest settings-that-are-not-a-map-give-none
  (is (= "" (fake/settings-text nil)))
  (is (= "" (fake/settings-text "{:theme")))
  (is (= "" (fake/settings-text "[1 2]"))))
