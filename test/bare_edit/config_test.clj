(ns bare-edit.config-test
  "Tests checking the settings file, as text in and a value out."
  (:require [bare-edit.config :as config]
            [bare-edit.protocol :as p]
            [bare-edit.spar.protocol :as sp]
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
  (is (= {:config {:preset "ocean" :font-family "JetBrains Mono, monospace" :editor-font-size 14} :problems []}
         (theme-check "{:theme {:preset \"ocean\" :font-family \"JetBrains Mono, monospace\" :editor-font-size 14}}")))
  (is (= {:preset "default" :results-font-size 13} (:config (theme-check "{:theme {:results-font-size 13}}"))))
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
                     {:problem :invalid :path [:theme :editor-font-size] :value "14" :must "a number of pixels, such as 14"}
                     {:problem :invalid :path [:theme :font-family] :value "a; b"
                      :must "a list of fonts, such as \"Menlo, monospace\""}
                     {:problem :unknown-key :path [:theme :fontsize]}
                     {:problem :invalid :path [:theme :preset] :value "oceen"
                      :must (str "one of \"aurora\", \"default\", \"forest\", \"mono-ai\", \"neo-brutalist\", "
                                 "\"ocean\", \"sunset\", \"warm-mineral\"")}]}
         (theme-check "{:theme {:preset \"oceen\" :font-family \"a; b\" :editor-font-size \"14\" :fontsize 3} :theem 1}")))
  (testing "a good value stays when another is wrong"
    (is (= {:preset "forest"} (:config (theme-check "{:theme {:preset \"forest\" :editor-font-size -1}}"))))))

(deftest a-renamed-key-still-works
  (testing "its value counts as the new key's, and a problem asks to rename it"
    (is (= {:config   {:preset "ocean" :editor-font-size 14}
            :problems [{:problem :renamed :path [:theme :font-size] :to :editor-font-size}]}
           (theme-check "{:theme {:preset \"ocean\" :font-size 14}}"))))
  (testing "the new key wins when both are there"
    (is (= {:config   {:preset "default" :editor-font-size 16}
            :problems [{:problem :superseded :path [:theme :font-size] :by :editor-font-size}]}
           (theme-check "{:theme {:font-size 14 :editor-font-size 16}}"))))
  (testing "its value is checked by the new key's rule"
    (is (= {:config   {:preset "default"}
            :problems [{:problem :renamed :path [:theme :font-size] :to :editor-font-size}
                       {:problem :invalid :path [:theme :editor-font-size] :value -1
                        :must "a number of pixels, such as 14"}]}
           (theme-check "{:theme {:font-size -1}}")))))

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
    {:problem :renamed :path [:theme :font-size] :to :editor-font-size}
    ":theme :font-size in config.edn is called :editor-font-size now. It still works, but rename the key."
    {:problem :superseded :path [:theme :font-size] :by :editor-font-size}
    "Ignored :theme :font-size in config.edn, since its new name :editor-font-size is there too."
    {:problem :invalid :path [:theme :editor-font-size] :value "14" :must "a number of pixels, such as 14"}
    "Ignored :theme :editor-font-size \"14\" in config.edn: it must be a number of pixels, such as 14."))


(def ^:private anthropic
  "The default provider entry, as a call carries it."
  {:name "anthropic" :adapter :anthropic :url "https://api.anthropic.com/v1/messages"
   :max-output 64000 :talk-limit 100000 :talk-drop 0.5 :diff-limit 0.5 :model "claude-opus-5-5" :key-env "ANTHROPIC_API_KEY"
   :options {:effort "high" :cache-ttl "1h"}
   :by-role {:talk {:options {:effort "medium"}}
             :skeleton {:model "claude-sonnet-5-5" :options {:effort "medium"}}
             :what-next {:model "claude-sonnet-5-5" :options {:effort "medium"}}
             :exit-check {:model "claude-sonnet-5-5" :options {:effort "low"}}
             :blind-spots {:model "claude-sonnet-5-5"}}
   :by-assistant {:coding {:talk {:model "claude-sonnet-5-5"}}}
   :prices {"claude-opus-5-5"   {:input 4.00 :output 20.00 :cache-read 0.20 :cache-write 5.00 :cache-write-1h 8.00}
            "claude-sonnet-5-5" {:input 2.00 :output 10.00 :cache-read 0.10 :cache-write 2.50 :cache-write-1h 4.00}
            "claude-haiku-5-5"  {:input 0.10 :output 0.50 :cache-read 0.01 :cache-write 0.125 :cache-write-1h 0.20}}})

(deftest spar-defaults
  (testing "with nothing set, calls go to the default entry, filled in from its adapter"
    (doseq [text [nil "" "{}" "{:theme"]]
      (let [spar (:spar (config/check text))]
        (is (= "anthropic" (:provider spar)))
        (is (= {"anthropic" anthropic} (:providers spar)))
        (is (= (:never-send sp/default-settings) (:never-send spar)))))))

(deftest provider-entries
  (let [{:keys [spar problems]}
        (config/check (str "{:spar {:provider \"local\""
                           " :providers {\"local\" {:adapter :anthropic :model \"m\" :url \"http://localhost:8080/v1/messages\""
                           "                          :talk-limit 30000}"
                           "             \"anthropic\" {:options {:effort \"medium\"}"
                           "                              :prices {\"claude-opus-5\" {:input 5.0 :output 25.0}}}}}}"))]
    (is (= [] problems))
    (testing "the provider names the entry in use, and an entry sets its own address and talk limit"
      (is (= "local" (:provider spar)))
      (is (= {:name "local" :adapter :anthropic :model "m" :url "http://localhost:8080/v1/messages"
              :max-output 64000 :talk-limit 30000 :talk-drop 0.5 :diff-limit 0.5}
             (get-in spar [:providers "local"]))))
    (testing "an entry of a default's name is laid over it: options and prices by model are added"
      (is (= {:effort "medium" :cache-ttl "1h"} (get-in spar [:providers "anthropic" :options])))
      (is (= #{"claude-opus-5-5" "claude-sonnet-5-5" "claude-haiku-5-5" "claude-opus-5"} (set (keys (get-in spar [:providers "anthropic" :prices]))))))
    (testing "an entry that names no adapter is checked by the adapter of the default entry of its name"
      (let [{:keys [problems]} (config/check "{:spar {:providers {\"anthropic\" {:options {:effort \"huge\"}}}}}")]
        (is (= [[:invalid [:spar :providers "anthropic" :options :effort]]] (map (juxt :problem :path) problems)))))))

(deftest options-by-role
  (let [{:keys [spar problems]}
        (config/check (str "{:spar {:providers {\"anthropic\" {:by-role {:talk       {:options {:effort \"xhigh\"}}"
                           "                                              :exit-check {:options {:cache-ttl \"5m\"}}}}}}}"))]
    (testing "an entry may set options for a role of call, over the default's for that role"
      (is (= [] problems))
      (is (= {:talk {:options {:effort "xhigh"}} :exit-check {:model "claude-sonnet-5-5" :options {:effort "low" :cache-ttl "5m"}}}
             (select-keys (get-in spar [:providers "anthropic" :by-role]) [:talk :exit-check]))))
    (testing "a call of that role uses them over the entry's, and a call of another role the entry's"
      (let [entry (get-in spar [:providers "anthropic"])]
        (is (= {:effort "xhigh" :cache-ttl "1h"} (:options (sp/for-role entry :exploration :talk))))
        (is (= {:effort "high" :cache-ttl "1h"} (:options (sp/for-role entry :exploration :review))))
        (is (not (contains? (sp/for-role entry :exploration :talk) :by-role))))))
  (testing "an unknown role, a key other than :options, and an option the adapter has not are ignored"
    (let [{:keys [problems]}
          (config/check (str "{:spar {:providers {\"anthropic\" {:by-role {:chat {:options {:effort \"low\"}}"
                             "                                              :talk {:talk-limit 5000 :options {:effort \"huge\"}}}}}}}"))]
      (is (= #{[:unknown-key [:spar :providers "anthropic" :by-role :chat]]
               [:unknown-key [:spar :providers "anthropic" :by-role :talk :talk-limit]]
               [:invalid [:spar :providers "anthropic" :by-role :talk :options :effort]]}
             (set (map (juxt :problem :path) problems)))))))

(deftest a-model-by-assistant
  (let [entry (get-in (:spar (config/check "{}")) [:providers "anthropic"])]
    (testing "the coding chat goes to Sonnet by default, every other chat to the entry's model"
      (is (= "claude-sonnet-5-5" (:model (sp/for-role entry :coding :talk))))
      (is (= {:effort "medium" :cache-ttl "1h"} (:options (sp/for-role entry :coding :talk))))
      (is (= "claude-opus-5-5" (:model (sp/for-role entry :exploration :talk))))
      (is (= "claude-opus-5-5" (:model (sp/for-role entry :coding :review))))
      (is (not-any? #(contains? (sp/for-role entry :coding :talk) %) [:by-role :by-assistant]))))
  (testing "an overlay for one assistant's role lies over the role's, so the most specific wins"
    (let [{:keys [spar problems]}
          (config/check (str "{:spar {:providers {\"anthropic\" {:by-role {:talk {:options {:effort \"low\"}}}"
                             " :by-assistant {:coding {:talk {:model \"claude-opus-5-5\" :options {:effort \"high\"}}}"
                             " :spec {:review {:model \"claude-sonnet-5-5\"}}}}}}}"))
          entry (get-in spar [:providers "anthropic"])]
      (is (= [] problems))
      (is (= ["claude-opus-5-5" "high"] ((juxt :model (comp :effort :options)) (sp/for-role entry :coding :talk))))
      (is (= ["claude-opus-5-5" "low"] ((juxt :model (comp :effort :options)) (sp/for-role entry :plan :talk))))
      (is (= "claude-sonnet-5-5" (:model (sp/for-role entry :spec :review))))
      (is (= "claude-opus-5-5" (:model (sp/for-role entry :plan :review))))))
  (testing "an unknown assistant, a role the assistant has not, and a wrong value are ignored"
    (let [{:keys [problems]}
          (config/check (str "{:spar {:providers {\"anthropic\" {:by-assistant {:codng {:talk {:model \"m\"}}"
                             " :coding {:skeleton {:model \"m\"} :talk {:model \"\"}}}}}}}"))]
      (is (= #{[:unknown-key [:spar :providers "anthropic" :by-assistant :codng]]
               [:unknown-key [:spar :providers "anthropic" :by-assistant :coding :skeleton]]
               [:invalid [:spar :providers "anthropic" :by-assistant :coding :talk :model]]}
             (set (map (juxt :problem :path) problems)))))))

(deftest openai-efforts
  (testing "an OpenAI entry takes the efforts from none to xhigh, and refuses max"
    (let [problems #(:problems (config/check (pr-str {:spar {:providers {"openai" {:adapter :openai :model "m"
                                                                                  :options {:reasoning_effort %}}}}})))]
      (is (= [] (problems "none")))
      (is (= [] (problems "xhigh")))
      (is (= [[:invalid [:spar :providers "openai" :options :reasoning_effort]]]
             (map (juxt :problem :path) (problems "max")))))))

(deftest deepseek-efforts
  (testing "a DeepSeek entry takes none, low, high and max, and refuses medium"
    (let [problems #(:problems (config/check (pr-str {:spar {:providers {"deepseek" {:adapter :deepseek :model "m"
                                                                                    :options {:reasoning_effort %}}}}})))]
      (is (= [] (problems "none")))
      (is (= [] (problems "max")))
      (is (= [[:invalid [:spar :providers "deepseek" :options :reasoning_effort]]]
             (map (juxt :problem :path) (problems "medium")))))))

(deftest the-example-entries
  (testing "each example entry, copied into the settings, holds and is checked without a problem"
    (doseq [{:example/keys [entry] entry-name :example/name} sp/example-entries]
      (let [{:keys [spar problems]} (config/check (pr-str {:spar {:provider entry-name :providers {entry-name entry}}}))]
        (is (= [] problems) entry-name)
        (is (= entry-name (:provider spar)) entry-name)))))

(deftest a-model-by-role
  (let [{:keys [spar problems]}
        (config/check (str "{:spar {:providers {\"anthropic\" {:by-role {:exit-check {:model \"claude-haiku-5-5\""
                           " :options {:fallbacks false}}}}}}}"))
        entry (get-in spar [:providers "anthropic"])]
    (testing "a role may name its own model, and turn off the fallback on refusal"
      (is (= [] problems))
      (is (= "claude-haiku-5-5" (:model (sp/for-role entry :exploration :exit-check))))
      (is (= {:effort "low" :cache-ttl "1h" :fallbacks false} (:options (sp/for-role entry :exploration :exit-check))))
      (is (= "claude-opus-5-5" (:model (sp/for-role entry :exploration :talk))))))
  (testing "a role's model must be a name, and fallbacks \"default\" or false"
    (let [{:keys [problems]}
          (config/check "{:spar {:providers {\"anthropic\" {:by-role {:talk {:model \"\" :options {:fallbacks true}}}}}}}")]
      (is (= #{[:invalid [:spar :providers "anthropic" :by-role :talk :model]]
               [:invalid [:spar :providers "anthropic" :by-role :talk :options :fallbacks]]}
             (set (map (juxt :problem :path) problems)))))))

(deftest an-entry-is-laid-over-its-default-all-the-way-down
  (let [{:keys [spar]} (config/check (str "{:spar {:providers {\"anthropic\" {:by-role {:talk {:options {:cache-ttl \"5m\"}}}"
                                          " :prices {\"claude-opus-5-5\" {:input 5.0}}}}}}"))
        entry (get-in spar [:providers "anthropic"])]
    (testing "an option set for a role keeps the default's other options for that role"
      (is (= {:options {:effort "medium" :cache-ttl "5m"}} (get-in entry [:by-role :talk]))))
    (testing "a price set for a model keeps the default's other prices for that model"
      (is (= {:input 5.0 :output 20.0 :cache-read 0.20 :cache-write 5.00 :cache-write-1h 8.00}
             (get-in entry [:prices "claude-opus-5-5"]))))))

(deftest the-old-name
  (testing ":assistant is not read, and a problem asks to rename it"
    (let [{:keys [spar problems]} (config/check "{:assistant {:never-send [\".env\"] :model \"x\"}}")]
      (is (= (:never-send sp/default-settings) (:never-send spar)))
      (is (= {"anthropic" anthropic} (:providers spar)))
      (is (= [{:owner :spar :problem :old-name}] problems))))
  (testing "with :spar there too, :spar is read, with the same problem"
    (let [{:keys [spar problems]} (config/check "{:spar {:never-send [\"a\"]} :assistant {:never-send [\"b\"]}}")]
      (is (= ["a"] (:never-send spar)))
      (is (= [{:owner :spar :problem :old-name}] problems))))
  (testing "an old key under :spar is an unknown key"
    (let [{:keys [spar problems]} (config/check "{:spar {:model \"x\"}}")]
      (is (= anthropic (get-in spar [:providers "anthropic"])))
      (is (= [[:unknown-key [:spar :model]]] (map (juxt :problem :path) problems))))))

(deftest the-share-a-cut-drops
  (testing "it is a share above 0 and below 1"
    (doseq [[v ok?] [[0.5 true] [0.25 true] [0 false] [1 false] ["half" false]]]
      (let [{:keys [problems]} (config/check (str "{:spar {:providers {\"anthropic\" {:talk-drop " (pr-str v) "}}}}"))]
        (is (= ok? (empty? problems)) (pr-str v))))))

(deftest wrong-values-fall-back
  (testing "an entry's options and prices are checked by the rules of its adapter"
    (let [{:keys [problems]}
          (config/check (str "{:spar {:providers {\"x\" {:adapter :anthropic :model \"m\""
                             " :options {:effort \"huge\" :tone \"warm\"}"
                             " :prices {\"m\" {:input 1.0 :reasoning 2.0}}}}}}"))]
      (is (= [[:invalid [:spar :providers "x" :options :effort]]
              [:unknown-key [:spar :providers "x" :options :tone]]
              [:invalid [:spar :providers "x" :prices]]]
             (map (juxt :problem :path) problems)))))
  (testing "an entry with no adapter or no model is left out"
    (let [{:keys [spar problems]}
          (config/check "{:spar {:providers {\"a\" {:model \"m\"} \"b\" {:adapter :nope :model \"m\"} \"c\" {:adapter :anthropic}}}}")]
      (is (= #{"anthropic"} (set (keys (:providers spar)))))
      (is (= [[:invalid [:spar :providers "b" :adapter]]
              [:incomplete [:spar :providers "a"]] [:incomplete [:spar :providers "b"]] [:incomplete [:spar :providers "c"]]]
             (map (juxt :problem :path) problems)))))
  (testing "an entry of the base Chat Completions adapter needs its own address, a variant has one"
    (let [{:keys [spar problems]}
          (config/check (str "{:spar {:providers {\"vllm\" {:adapter :openai-compatible :model \"m\"}"
                             " \"local\" {:adapter :ollama :model \"qwen3\"}"
                             " \"own\" {:adapter :openai-compatible :model \"m\" :url \"http://localhost:8000/v1/chat/completions\"}}}}"))]
      (is (= [[:incomplete [:spar :providers "vllm"]]] (map (juxt :problem :path) problems)))
      (is (= {:name "local" :adapter :ollama :model "qwen3" :url "http://localhost:11434/v1/chat/completions"
              :max-output 16384 :talk-limit 30000 :talk-drop 0.5 :diff-limit 0.5}
             (get-in spar [:providers "local"])))
      (is (= "http://localhost:8000/v1/chat/completions" (get-in spar [:providers "own" :url])))))
  (testing "a provider that names no entry falls back to the default one"
    (let [{:keys [spar problems]} (config/check "{:spar {:provider \"gone\"}}")]
      (is (= "anthropic" (:provider spar)))
      (is (= [[:invalid [:spar :provider]]] (map (juxt :problem :path) problems))))))

(deftest provider-problems-in-words
  (are [problem text] (= text (config/problem-text problem))
    {:owner :spar :problem :incomplete :path [:spar :providers "a"]}
    "Ignored the provider \"a\" in config.edn: it needs :adapter and :model, and :url when its adapter has none."
    {:owner :spar :problem :old-name}
    (str "Ignored :assistant in config.edn. BareSpar's settings are under :spar now: rename the key, "
         "and move keys such as :model and :effort into a provider entry, as the settings file shows.")
    {:problem :unknown-key :path [:spar :providers "x" :options :tone]}
    "Ignored the unknown key :tone under :spar :providers \"x\" :options in config.edn."))

(deftest shown-folders
  (testing "with nothing set, the file shows no ignored folder"
    (doseq [text [nil "" "{}" "{:theme"]]
      (is (= p/default-files (:files (config/check text))))))
  (testing "the folders the file names are kept as it names them"
    (let [{:keys [files problems]} (config/check "{:files {:show [\"drafts\" \"./notes\"]}}")]
      (is (= [] problems))
      (is (= ["drafts" "./notes"] (:show files)))))
  (testing "a wrong folder is left out and named, and the others are kept"
    (let [{:keys [files problems]} (config/check "{:files {:show [\"drafts\" \"/etc\" \"./notes\"]}}")]
      (is (= ["drafts" "./notes"] (:show files)))
      (is (= ["Ignored :files :show \"/etc\" in config.edn: it must be a folder in the project, such as \"drafts\" or \"./notes\"."]
             (map config/problem-text problems)))))
  (testing "a folder outside the project, one that names no folder or a value that is no vector is a problem"
    (are [v] (= [[:invalid [:files :show]]]
                (map (juxt :problem :path) (:problems (config/check (str "{:files {:show " v "}}")))))
      "[\"/etc\"]" "[\"../other\"]" "[\"a/../../b\"]" "[\" \"]" "[\"./\"]" "\"out\"" "[:out]")))
