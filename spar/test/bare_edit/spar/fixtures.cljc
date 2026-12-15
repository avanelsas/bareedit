(ns bare-edit.spar.fixtures
  "Values the browser's assistant tests share."
  (:require [bare-edit.spar.protocol :as sp]))

(def entry
  "A provider entry, as the server resolves it and a call carries it."
  {:name       "anthropic"
   :adapter    :anthropic
   :url        "https://api.anthropic.com/v1/messages"
   :model      "m"
   :max-output 64000
   :talk-limit 100000
   :talk-drop  0.5
   :diff-limit 0.5
   :key-env    "ANTHROPIC_API_KEY"
   :options    {:effort "high" :cache-ttl "1h"}
   :prices     {"m" {:input 4.0 :output 20.0}}})

(def settings
  "BareSpar's settings as the server sends them, with [[entry]] in use."
  {:provider   "anthropic"
   :providers  {"anthropic" entry}
   :never-send (:never-send sp/default-settings)
   :has-key    true})
