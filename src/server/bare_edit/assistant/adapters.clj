(ns bare-edit.assistant.adapters
  "The adapters the editor speaks to models with, by the name a provider entry gives.
  A provider entry's `:adapter` names one of these, so the entry says where its calls go."
  (:require [bare-edit.assistant.anthropic :as anthropic]))

(def by-name
  "Each adapter by its name, see [[bare-edit.assistant.anthropic/adapter]]."
  {:anthropic anthropic/adapter})
