(ns bare-edit.settings-test
  "Tests the text of a new settings file against BareDOM's own preset values."
  (:require [bare-edit.protocol :as p]
            [bare-edit.settings :as settings]
            [bare-edit.spar.protocol :as sp]
            [cljs.reader :as reader]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- uncommented
  "The text `text` with the comment mark taken off every line that holds a setting.
  Such a line starts with a keyword, or, inside a map that shows a key on each line, with
  spaces and then a string key whose value is a map."
  [text]
  (str/replace text #"(?m)^(\s*);; (\s*:|\s+\"[^\"]*\"\s+\{)" "$1$2"))

(deftest the-default-text
  (let [text (settings/default-text)]
    (testing "as it is, it sets the preset only"
      (is (= {:theme {:preset "default"}} (reader/read-string text))))
    (testing "with the comment marks taken off, it holds every setting with the preset's value"
      (let [theme (:theme (reader/read-string (uncommented text)))]
        (is (= (assoc (settings/preset-values "default") :preset "default" :ui-font-size 16
                      :results-font-size 16 :ruler 80) theme))
        (is (= "#ff7b72" (get-in theme [:syntax :dark :keyword])))
        (is (= 16 (:editor-font-size theme)))))
    (testing "with the comment marks taken off, it holds BareSpar's default settings, under :spar"
      (is (= sp/default-settings (:spar (reader/read-string (uncommented text))))))
    (testing "with the comment marks taken off, it shows no folder git ignores"
      (is (= p/default-files (:files (reader/read-string (uncommented text))))))
    (testing "it names every preset"
      (doseq [nm ["aurora" "default" "forest" "mono-ai" "neo-brutalist" "ocean" "sunset" "warm-mineral"]]
        (is (str/includes? text (pr-str nm)) nm)))))

(def ^:private copy-path
  "The copy of a new settings file's text in the repository, for users who have a file already."
  "docs/default-config.edn")

(deftest the-copy-in-docs
  (let [fs (js/require "fs")
        text (settings/default-text)]
    (when (= "1" (.. js/process -env -WRITE_DEFAULT_CONFIG))
      (.writeFileSync fs copy-path text))
    (testing "the repository's copy is the text of a new settings file; bb default-config writes it"
      (is (= text (.readFileSync fs copy-path "utf8"))))))

(deftest every-colour-in-each-mode
  (is (= (set (map first settings/colour-tokens)) p/syntax-tokens))
  (doseq [mode [:light :dark]]
    (is (every? string? (vals (get-in (settings/preset-values "ocean") [:syntax mode]))) mode)))
