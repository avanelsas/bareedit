(ns bare-edit.assistant.privacy-test
  "Tests which files are never sent to the model."
  (:require [bare-edit.assistant.privacy :as privacy]
            [bare-edit.protocol :as p]
            [clojure.test :refer [deftest is testing]]))

(def ^:private patterns
  "The default patterns."
  (:never-send p/default-assistant))

(deftest never-sent
  (testing "a file whose name matches a pattern is named with that pattern"
    (is (= ".env" (privacy/never-send patterns ".env")))
    (is (= ".env.*" (privacy/never-send patterns "config/.env.local")))
    (is (= "*.pem" (privacy/never-send patterns "certs/server.pem")))
    (is (= "*credentials*" (privacy/never-send patterns "aws-credentials.json"))))
  (testing "the whole name must match, and folders do not count"
    (is (nil? (privacy/never-send patterns "src/tokenizer.clj")))
    (is (nil? (privacy/never-send patterns "secret/notes.md")))
    (is (nil? (privacy/never-send patterns "a.env.md"))))
  (testing "a pattern's dots are dots"
    (is (nil? (privacy/never-send ["a.b"] "axb")))))
