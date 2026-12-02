(ns bare-edit.spar.words
  "Words made from lists, shared by every sentence BareSpar writes.")

(defn series
  "The words `items` as one phrase, the last joined by `last-word`, such as `a, b and c`.
  One item is itself, and none is empty text."
  [items last-word]
  (let [items (vec items)]
    (if (< (count items) 2)
      (apply str items)
      (str (apply str (interpose ", " (pop items))) " " last-word " " (peek items)))))
