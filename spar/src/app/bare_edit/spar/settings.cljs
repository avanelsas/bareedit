(ns bare-edit.spar.settings
  "BareSpar's part of a new settings file, its default settings as comments."
  (:require [bare-edit.spar.protocol :as sp]))

(def ^:private entry-keys
  "The keys of a provider entry, in the order the settings file shows them."
  [:adapter :model :key-env :options :by-role :prices])

(defn lines
  "The lines of the settings file that show BareSpar's default settings, as comments."
  []
  (let [{:keys [provider providers never-send]} sp/default-settings
        [entry-name entry] (first providers)
        width (apply max (map #(count (str %)) entry-keys))
        open (str " ;;        :providers  {" (pr-str entry-name) " {")
        indent (str " ;;" (apply str (repeat (- (count open) 3) " ")))
        lines (for [k entry-keys] (str (.padEnd (str k) width) " " (pr-str (get entry k))))]
    (concat
     [" ;; BareSpar, BareEdit's sparring partner: the assistants for explorations, specs,"
      " ;; plans and code. Its calls go to the entry of the providers that :provider names,"
      " ;; so changing it switches the model. Each entry names its :adapter, the way its API"
      " ;; is spoken to, and its :model. The adapter :anthropic is supported. Those for the"
      " ;; Chat Completions API are experimental: :openai, :openrouter, :ollama"
      " ;; and :lm-studio, and also :openai-compatible, which needs its own :url. The key is"
      " ;; read from the environment variable that :key-env names, never from this file, and"
      " ;; an entry without :key-env sends no key. An entry may also set :url, :max-output,"
      " ;; the :talk-limit, the input tokens the chat may send before its oldest turns are"
      " ;; left out, the :talk-drop, the share of them left out at once, and the"
      " ;; largest change to a document or file, as a share of its text, that the chat"
      " ;; sends as the changes, the :diff-limit, where 0 always sends the whole text. Each"
      " ;; is over its adapter's own. The options of :anthropic"
      " ;; are :effort, one of low, medium, high, xhigh or max, :cache-ttl, \"5m\" or \"1h\","
      " ;; and :fallbacks, false for a model with no fallback on refusal, such as Haiku."
      " ;; An entry's :by-role sets a :model and options over its own for one kind of"
      " ;; call: the chat :talk, the reviews :review and :review-changes, :exit-check,"
      " ;; the spec's :skeleton, the :blind-spots, or :what-next, such as"
      " ;; {:exit-check {:options {:effort \"low\"}}}. The entry's :model and an :effort in"
      " ;; :options cover only the kinds :by-role leaves alone, so a chat's effort is set"
      " ;; under :by-role, in :talk, and so is the model of the four kinds sent to Sonnet."
      " ;; The others take :reasoning_effort and :temperature. The prices are dollars per"
      " ;; million tokens, by model, for the cost line, and the ones you set are added to"
      " ;; these. The files in :never-send are never sent to the model: each is a pattern"
      " ;; matched against a file's name, where * stands for any characters."
      (str " ;; :spar {:provider   " (pr-str provider))
      (str open (first lines))]
     (map #(str indent %) (butlast (rest lines)))
     [(str indent (last lines) "}}")
      (str " ;;        :never-send " (pr-str never-send) "}")])))
