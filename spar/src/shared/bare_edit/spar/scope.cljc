(ns bare-edit.spar.scope
  "What a question about code is about, from a file's text and the ranges of its forms.
  BareEdit gives each open file's text and the `[from to]` ranges of its top-level forms,
  read from its syntax tree. The rule that picks the scope is BareSpar's, and lives here
  as pure functions of those values, see [[scope-of]].")

(defn top-form
  "The `[from to]` of the top-level form at the position `pos`, among `forms`, or `nil`.
  `forms` are the ranges of a file's top-level forms, in order. A form holds `pos` when
  `pos` lies within it or on either of its ends, so at the place where two forms meet the
  first, the left one, is the form."
  [forms pos]
  (first (filter (fn [[from to]] (<= from pos to)) forms)))

(defn scope-of
  "What a question about the range `from` to `to` of `text` is about, as `{:from :to :text :form}`.
  It is that range when it holds text, else the top-level form at `from`, see [[top-form]],
  else the place `from` between forms, with no text. `:form` is the text of the top-level
  form that holds the start, which names what the scope is about, or `nil` between
  forms. `forms` are the ranges of the top-level forms of `text`."
  [text forms from to]
  (let [[tf tt :as top] (top-form forms from)
        form (when top (subs text tf tt))]
    (cond
      (< from to) {:from from :to to :text (subs text from to) :form form}
      top         {:from tf :to tt :text form :form form}
      :else       {:from from :to from :text "" :form nil})))
