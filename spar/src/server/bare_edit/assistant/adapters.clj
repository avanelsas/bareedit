(ns bare-edit.assistant.adapters
  "The adapters the editor speaks to models with, by the name a provider entry gives.
  A provider entry's `:adapter` names one of these, so the entry says where its calls go."
  (:require [bare-edit.assistant.anthropic :as anthropic]
            [bare-edit.assistant.openai :as openai]))

(def by-name
  "Each adapter by its name.
  `:anthropic` is [[bare-edit.assistant.anthropic/adapter]], and the adapters of the Chat
  Completions API are [[bare-edit.assistant.openai/adapters]]."
  (merge {:anthropic anthropic/adapter} openai/adapters))
