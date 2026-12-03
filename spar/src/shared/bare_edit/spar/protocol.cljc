(ns bare-edit.spar.protocol
  "BareSpar's part of the messages between the browser and the server, as data.
  Its requests and events are named under `:spar`, and the editor's protocol merges them
  into its own, see [[bare-edit.protocol/ops]] and [[bare-edit.protocol/events]], so one
  check covers every message. The defaults of BareSpar's settings are here too.")

(def default-settings
  "BareSpar's settings when the settings file names none.
  `:provider` names the entry of `:providers` the calls go to. Each entry names its
  `:adapter`, the way its API is spoken to, and its `:model`. `:key-env` names the
  environment variable that holds the API key, never the key. `:options` are the
  adapter's own, such as the effort. `:prices` are dollars per million tokens, by model,
  for each kind of token. `:never-send` names the files never sent to the model, as globs
  matched against a file's name, see [[bare-edit.spar.privacy/never-send]]."
  {:provider   "anthropic"
   :providers  {"anthropic" {:adapter :anthropic
                             :model   "claude-opus-5-5"
                             :key-env "ANTHROPIC_API_KEY"
                             :options {:effort "high" :cache-ttl "1h"}
                             :prices  {"claude-opus-5-5" {:input 4.00 :output 20.00 :cache-read 0.20
                                                          :cache-write 5.00 :cache-write-1h 8.00}}}}
   :never-send [".env" ".env.*" "*.pem" "*.key" "*credentials*" "*secret*"
                "id_rsa*" "id_ed25519*" "id_ecdsa*" "id_dsa*" "*.p12" "*.pfx" "*.jks" "*.keystore"
                ".netrc" ".npmrc" ".pgpass" "*.kdbx"]})

(def ops
  "BareSpar's operations, each with its request keys and their kinds, and its reply keys.
  `:spar/call` asks the model, `:spar/stop` stops a call, and `:spar/scratch-ns` gives the
  `ns` form of an experiment's scratch namespace. A call is named by its `:call`, BareSpar's
  own key for it, not by the request's id, which is the editor's: its events carry it, and
  `:spar/stop` names it."
  {:spar/call       {:request {:call :int :assistant :keyword :recipe :keyword :parts :map :provider :map}
                     :reply #{:value :asked :answered :model :usage :stop-reason :sent}}
   :spar/scratch-ns {:request {:path :string :text :string} :reply #{:ns :form}}
   :spar/stop       {:request {:call :int}                  :reply #{}}})

(def events
  "The events BareSpar's server sends unasked.
  Each holds the `:call` it belongs to, the key its `:spar/call` request names: `:spar/move`
  with `:move`, `:spar/text` with the next piece of `:text`, `:spar/suggestion-follows`,
  `:spar/suggestion` with `:suggestion`, and `:spar/point` with `:point`."
  #{:spar/move :spar/text :spar/suggestion-follows :spar/suggestion :spar/point})
