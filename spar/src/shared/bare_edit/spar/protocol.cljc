(ns bare-edit.spar.protocol
  "BareSpar's part of the messages between the browser and the server, as data.
  The editor's protocol merges its requests and events into its own, see
  [[bare-edit.protocol/ops]]. The defaults of BareSpar's settings are here too.")

(def default-settings
  "BareSpar's settings when the settings file names none.
  `:provider` names the entry of `:providers` the calls go to, and `:never-send` names
  the files never sent, see [[bare-edit.spar.privacy/never-send]]."
  {:provider   "anthropic"
   :providers  {"anthropic" {:adapter :anthropic
                             :model   "claude-opus-5-5"
                             :key-env "ANTHROPIC_API_KEY"
                             :options {:effort "high" :cache-ttl "1h"}
                             :by-role {:talk        {:options {:effort "medium"}}
                                       :skeleton    {:model "claude-sonnet-5-5" :options {:effort "medium"}}
                                       :what-next   {:model "claude-sonnet-5-5" :options {:effort "medium"}}
                                       :exit-check  {:model "claude-sonnet-5-5" :options {:effort "low"}}
                                       :blind-spots {:model "claude-sonnet-5-5"}}
                             :by-assistant {:coding {:talk {:model "claude-sonnet-5-5"}}}
                             :prices  {"claude-opus-5-5"   {:input 4.00 :output 20.00 :cache-read 0.20
                                                            :cache-write 5.00 :cache-write-1h 8.00}
                                       "claude-sonnet-5-5" {:input 2.00 :output 10.00 :cache-read 0.10
                                                            :cache-write 2.50 :cache-write-1h 4.00}
                                       "claude-haiku-5-5"  {:input 0.10 :output 0.50 :cache-read 0.01
                                                            :cache-write 0.125 :cache-write-1h 0.20}}}}
   :never-send [".env" ".env.*" "*.pem" "*.key" "*credentials*" "*secret*"
                "id_rsa*" "id_ed25519*" "id_ecdsa*" "id_dsa*" "*.p12" "*.pfx" "*.jks" "*.keystore"
                ".netrc" ".npmrc" ".pgpass" "*.kdbx"]})

(def example-entries
  "Provider entries the settings file shows as examples, in order, not used unless copied.
  Each is `{:example/name :example/about :example/entry}`: the entry's name, the paragraph
  the file shows above it, and the entry."
  [{:example/name  "anthropic"
    :example/about (str "The default entry for Claude, as BareEdit ships it. It stays in BareEdit even when "
                        "this file leaves it out, so setting :provider back to \"anthropic\" is enough to "
                        "use it again. This copy is for when you have changed the entry and want it back: "
                        "replace yours with it and take off all its ;; marks.")
    :example/entry (get-in default-settings [:providers "anthropic"])}
   {:example/name  "openai"
    :example/about (str "An example for OpenAI, tried on each kind of call but not measured for quality: "
                        "the same choices on OpenAI's models, gpt-6.3-astra where Opus answers and "
                        "gpt-6.2-sol where Sonnet does. Astra costs about twice as much as Opus. To use it, "
                        "copy the entry next to the \"anthropic\" one, take off all its ;; marks, and set "
                        ":provider to \"openai\". The efforts go from low to xhigh.")
    :example/entry {:adapter      :openai
                    :model        "gpt-6.3-astra"
                    :key-env      "OPENAI_API_KEY"
                    :options      {:reasoning_effort "high"}
                    :by-role      {:talk        {:options {:reasoning_effort "medium"}}
                                   :skeleton    {:model "gpt-6.2-sol" :options {:reasoning_effort "medium"}}
                                   :what-next   {:model "gpt-6.2-sol" :options {:reasoning_effort "medium"}}
                                   :exit-check  {:model "gpt-6.2-sol" :options {:reasoning_effort "low"}}
                                   :blind-spots {:model "gpt-6.2-sol"}}
                    :by-assistant {:coding {:talk {:model "gpt-6.2-sol"}}}
                    :prices       {"gpt-6.3-astra" {:input 8.00 :output 40.00 :cache-read 0.40 :cache-write 10.00}
                                   "gpt-6.2-sol"   {:input 2.00 :output 10.00 :cache-read 0.10 :cache-write 2.50}
                                   "gpt-6-luna"    {:input 0.10 :output 0.50 :cache-read 0.01 :cache-write 0.125}}}}
   {:example/name  "deepseek"
    :example/about (str "An example for DeepSeek, tried on each kind of call: deepseek-v4-pro for the chats, "
                        "the skeleton and the reviews, and deepseek-flash for blind spots, the exit check "
                        "and what next. Flash runs with thinking off, at the effort none: with thinking on, "
                        "it often sends a blank reply, which the pane shows as one that could not be used. "
                        "A review on Pro takes a few minutes. The prices are the peak ones; off-peak, they "
                        "are half. To use it, copy the entry next to the \"anthropic\" one, take off all its "
                        ";; marks, and set :provider to \"deepseek\". The efforts are none, low, high and max.")
    :example/entry {:adapter :deepseek
                    :model   "deepseek-v4-pro"
                    :key-env "DEEPSEEK_API_KEY"
                    :options {:reasoning_effort "high"}
                    :by-role {:blind-spots {:model "deepseek-flash" :options {:reasoning_effort "none"}}
                              :exit-check  {:model "deepseek-flash" :options {:reasoning_effort "none"}}
                              :what-next   {:model "deepseek-flash" :options {:reasoning_effort "none"}}}
                    :prices  {"deepseek-v4-pro" {:input 1.32 :output 3.96 :cache-read 0.044}
                              "deepseek-flash"  {:input 0.30 :output 1.20 :cache-read 0.006}}}}])

(defn over
  "The map `top` laid over the map `base`, all the way down.
  A key whose value is a map in both is laid over the same way, and any other value of
  `top` replaces the base's."
  [base top]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (over a b) b)) base top))

(defn for-role
  "The provider entry `entry` as a call of the assistant `assistant` in the role `role` uses it.
  The overlay that `:by-role` holds for `role` is laid [[over]] the entry, and then the one
  `:by-assistant` holds for `assistant` and `role`, so the most specific wins. The result
  has neither key."
  [entry assistant role]
  (-> (dissoc entry :by-role :by-assistant)
      (over (get-in entry [:by-role role]))
      (over (get-in entry [:by-assistant assistant role]))))

(def ops
  "BareSpar's operations, each with its request keys and their kinds, and its reply keys.
  A call is named by its `:call`, BareSpar's own key, which its events carry."
  {:spar/call       {:request {:call :int :assistant :keyword :recipe :keyword :parts :map :provider :map}
                     :reply #{:value :asked :answered :model :usage :stop-reason :sent}}
   :spar/scratch-ns {:request {:path :string :text :string :experiment :int :repl :keyword} :reply #{:ns :form}}
   :spar/stop       {:request {:call :int}                  :reply #{}}})

(def removes-namespaces
  "The REPLs that can remove a namespace, where each experiment run gets one of its own.
  There it is removed when the run stops. A ClojureScript REPL cannot remove one."
  #{:clj})

(def events
  "The events BareSpar's server sends unasked, each holding the `:call` it belongs to."
  #{:spar/move :spar/text :spar/suggestion-follows :spar/suggestion :spar/point})
