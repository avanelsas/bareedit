(ns bare-edit.spar.adapters
  "The adapters BareSpar speaks to models with, by the name a provider entry gives.
  A provider entry's `:adapter` names one of these, so the entry says where its calls go."
  (:require [bare-edit.spar.anthropic :as anthropic]
            [bare-edit.spar.openai :as openai]))

(def by-name
  "Each adapter by its name.
  `:anthropic` is [[bare-edit.spar.anthropic/adapter]], and the adapters of the Chat
  Completions API are [[bare-edit.spar.openai/adapters]]."
  (merge {:anthropic anthropic/adapter} openai/adapters))
