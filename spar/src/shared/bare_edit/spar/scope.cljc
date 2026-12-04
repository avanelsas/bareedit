(ns bare-edit.spar.scope
  "What a question about code is about, from a file's text and the ranges of its forms.")

(defn top-form
  "The `[from to]` of the top-level form at the position `pos`, among `forms`, or `nil`.
  `forms` are the ranges of a file's top-level forms, in order. Where two forms meet,
  the left one holds `pos`."
  [forms pos]
  (first (filter (fn [[from to]] (<= from pos to)) forms)))

(defn scope-of
  "What a question about the range `from` to `to` of `text` is about, as `{:from :to :text :form}`.
  It is that range when it holds text, else the top-level form at `from` among `forms`,
  else the place `from`. `:form` is the text of the top-level form that holds the start."
  [text forms from to]
  (let [[tf tt :as top] (top-form forms from)
        form (when top (subs text tf tt))]
    (cond
      (< from to) {:from from :to to :text (subs text from to) :form form}
      top         {:from tf :to tt :text form :form form}
      :else       {:from from :to from :text "" :form nil})))
