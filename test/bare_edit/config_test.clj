(ns bare-edit.config-test
  "Tests checking the settings file, as text in and a value out."
  (:require [bare-edit.config :as config]
            [bare-edit.protocol :as p]
            [clojure.test :refer [are deftest is testing]]))

(defn- theme-check
  "The look and feel part of checking `text`: its `:config` and `:problems`."
  [text]
  (select-keys (config/check text) [:config :problems]))

(deftest defaults
  (testing "no file, an empty file and no :theme all give the defaults, with no problem"
    (doseq [text [nil "" "{}"]]
      (is (= {:config {:preset "default"} :problems []} (theme-check text))))))

(deftest valid-values
  (is (= {:config {:preset "ocean" :font-family "JetBrains Mono, monospace" :font-size 14} :problems []}
         (theme-check "{:theme {:preset \"ocean\" :font-family \"JetBrains Mono, monospace\" :font-size 14}}")))
  (is (= {:preset "default" :ui-font-size 18} (:config (theme-check "{:theme {:ui-font-size 18}}")))))

(deftest the-guide-line-has-a-range
  (is (= {:preset "default" :ruler false} (:config (theme-check "{:theme {:ruler false}}"))))
  (is (= {:preset "default" :ruler 100} (:config (theme-check "{:theme {:ruler 100}}"))))
  (doseq [column [39 201 80.5 "80" true]]
    (is (= [:invalid] (map :problem (:problems (theme-check (str "{:theme {:ruler " (pr-str column) "}}")))))
        (pr-str column))))

(deftest the-interface-size-has-a-range
  (doseq [size [11 25 "16"]]
    (is (= [{:problem :invalid :path [:theme :ui-font-size] :value size
             :must "a number of pixels from 12 to 24, such as 16"}]
           (:problems (theme-check (str "{:theme {:ui-font-size " (pr-str size) "}}"))))
        (pr-str size))))

(deftest wrong-values-fall-back-one-by-one
  (is (= {:config   {:preset "default"}
          :problems [{:problem :unknown-key :path [:theem]}
                     {:problem :invalid :path [:theme :font-family] :value "a; b"
                      :must "a list of fonts, such as \"Menlo, monospace\""}
                     {:problem :invalid :path [:theme :font-size] :value "14" :must "a number of pixels, such as 14"}
                     {:problem :unknown-key :path [:theme :fontsize]}
                     {:problem :invalid :path [:theme :preset] :value "oceen"
                      :must (str "one of \"aurora\", \"default\", \"forest\", \"mono-ai\", \"neo-brutalist\", "
                                 "\"ocean\", \"sunset\", \"warm-mineral\"")}]}
         (theme-check "{:theme {:preset \"oceen\" :font-family \"a; b\" :font-size \"14\" :fontsize 3} :theem 1}")))
  (testing "a good value stays when another is wrong"
    (is (= {:preset "forest"} (:config (theme-check "{:theme {:preset \"forest\" :font-size -1}}"))))))

(deftest syntax-colours
  (testing "colours for each mode are kept"
    (is (= {:config   {:preset "default" :syntax {:light {:keyword "#a626a4"} :dark {:keyword "#c678dd" :string "#98c379"}}}
            :problems []}
           (theme-check "{:theme {:syntax {:light {:keyword \"#a626a4\"} :dark {:keyword \"#c678dd\" :string \"#98c379\"}}}}"))))
  (testing "an unknown mode or token, a bad colour and a mode that is not a map are ignored one by one"
    (let [{:keys [config problems]}
          (theme-check "{:theme {:syntax {:dark {:keyword \"red; x\" :strng \"red\" :string \"green\"} :dim {} :light 3}}}")]
      (is (= {:preset "default" :syntax {:dark {:string "green"}}} config))
      (is (= [[:invalid [:theme :syntax :dark :keyword]]
              [:unknown-key [:theme :syntax :dark :strng]]
              [:unknown-key [:theme :syntax :dim]]
              [:invalid [:theme :syntax :light]]]
             (map (juxt :problem :path) problems))))))

(deftest files-that-cannot-be-used
  (are [text problems] (= {:config {:preset "default"} :problems problems} (theme-check text))
    "{:theme"           [{:problem :not-edn}]
    "[1 2]"             [{:problem :not-a-map}]
    "{:theme \"ocean\"}" [{:problem :invalid :path [:theme] :value "ocean" :must "a map"}]))

(deftest the-words-for-each-problem
  (are [problem text] (= text (config/problem-text problem))
    {:problem :not-edn}
    "config.edn is not valid EDN, so the defaults are used."
    {:problem :not-a-map}
    "config.edn must be a map, such as {:theme {:preset \"ocean\"}}, so the defaults are used."
    {:problem :unknown-key :path [:theem]}
    "Ignored the unknown key :theem in config.edn."
    {:problem :unknown-key :path [:theme :syntax :dark :strng]}
    "Ignored the unknown key :strng under :theme :syntax :dark in config.edn."
    {:problem :invalid :path [:theme :font-size] :value "14" :must "a number of pixels, such as 14"}
    "Ignored :theme :font-size \"14\" in config.edn: it must be a number of pixels, such as 14."))


(deftest assistant-defaults
  (testing "with nothing set, the assistant has the defaults"
    (doseq [text [nil "" "{}" "{:theme"]]
      (is (= p/default-assistant (:assistant (config/check text)))))))

(deftest assistant-values
  (let [{:keys [assistant problems]}
        (config/check (str "{:assistant {:model \"claude-sonnet-5-5\" :effort \"medium\" :talk-limit 50000"
                           " :cache-ttl \"5m\" :key-env \"MY_KEY\""
                           " :prices {\"claude-sonnet-5-5\" {:input 2.0 :output 10.0}}}}"))]
    (is (= [] problems))
    (is (= {:model "claude-sonnet-5-5" :effort "medium" :talk-limit 50000 :cache-ttl "5m" :key-env "MY_KEY"}
           (select-keys assistant [:model :effort :talk-limit :cache-ttl :key-env])))
    (testing "prices for a model are added to the default ones"
      (is (= #{"claude-opus-5-5" "claude-sonnet-5-5"} (set (keys (:prices assistant))))))))

(deftest assistant-wrong-values-fall-back
  (let [{:keys [assistant problems]}
        (config/check (str "{:assistant {:effort \"huge\" :talk-limit 10 :cache-ttl \"2h\""
                           " :key-env \"sk-ant-x y\" :prices {\"m\" {:input -1}} :modle 1}}"))]
    (is (= p/default-assistant assistant))
    (is (= [[:invalid [:assistant :cache-ttl]] [:invalid [:assistant :effort]] [:invalid [:assistant :key-env]]
            [:unknown-key [:assistant :modle]] [:invalid [:assistant :prices]] [:invalid [:assistant :talk-limit]]]
           (map (juxt :problem :path) problems)))))

(deftest skipped-folders
  (testing "with nothing set, the file skips no folder"
    (doseq [text [nil "" "{}" "{:theme"]]
      (is (= p/default-files (:files (config/check text))))))
  (testing "the folders the file names are kept as it names them"
    (let [{:keys [files problems]} (config/check "{:files {:skip [\"out\" \"./resources/public/js\"]}}")]
      (is (= [] problems))
      (is (= ["out" "./resources/public/js"] (:skip files)))))
  (testing "a wrong folder is left out and named, and the others are kept"
    (let [{:keys [files problems]} (config/check "{:files {:skip [\"out\" \"/etc\" \"./js\"]}}")]
      (is (= ["out" "./js"] (:skip files)))
      (is (= ["Ignored :files :skip \"/etc\" in config.edn: it must be a folder in the project, such as \"out\" or \"./resources/public/js\"."]
             (map config/problem-text problems)))))
  (testing "a folder outside the project, one that names no folder or a value that is no vector is a problem"
    (are [v] (= [[:invalid [:files :skip]]]
                (map (juxt :problem :path) (:problems (config/check (str "{:files {:skip " v "}}")))))
      "[\"/etc\"]" "[\"../other\"]" "[\"a/../../b\"]" "[\" \"]" "[\"./\"]" "\"out\"" "[:out]")))
