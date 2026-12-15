(ns bare-edit.spar.adapters
  "The adapters BareSpar speaks to models with, by the name a provider entry gives."
  (:require [bare-edit.spar.anthropic :as anthropic]
            [bare-edit.spar.openai :as openai]))

(def by-name
  "Each adapter by its name."
  (merge {:anthropic anthropic/adapter} openai/adapters))

(def entry-defaults
  "The keys of a provider entry that its adapter gives when the entry leaves them out."
  [:url :max-output :talk-limit :talk-drop :diff-limit])
