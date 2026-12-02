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
  (testing "case is ignored, since a file system may find .ENV as .env"
    (is (= ".env" (privacy/never-send patterns ".ENV")))
    (is (= "*.pem" (privacy/never-send patterns "certs/Server.PEM"))))
  (testing "keys, keystores and token files are never sent by default"
    (doseq [f ["home/.ssh/id_rsa" "id_ed25519.pub" "release.jks" "cert.p12" "app.keystore"
               ".netrc" ".npmrc" ".pgpass" "vault.kdbx"]]
      (is (some? (privacy/never-send patterns f)) f)))
  (testing "a pattern's dots are dots"
    (is (nil? (privacy/never-send ["a.b"] "axb")))))

(deftest names-in-code
  (testing "a string in code that names a file never sent is found, with its pattern"
    (is (= [".env" ".env"] (privacy/named-in "(slurp \".env\")" patterns)))
    (is (= ["id_rsa" "id_rsa*"] (privacy/named-in "(slurp \"/home/me/.ssh/id_rsa\")" patterns)))
    (is (= [".ENV" ".env"] (privacy/named-in "(count (slurp \".ENV\"))" patterns))))
  (testing "code that names no such file has none"
    (is (nil? (privacy/named-in "(merge-settings {:ruler 100} {})" patterns)))
    (is (nil? (privacy/named-in "(str \"a \\\" b\")" patterns)))))
