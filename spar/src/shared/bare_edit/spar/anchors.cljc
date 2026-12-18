(ns bare-edit.spar.anchors
  "Where the assistant's suggestions sit in a text, as pure functions of values.
  A suggestion is placed once, against the text the model saw, as `:suggestion/at`, and where it is
  now is computed from the changes since. A change is
  `{:change/path :change/version :change/by :change/edits}`: the path of the file it changed,
  or `:document` for the session's document, the version it makes, who made it, `:developer`,
  `:disk` or the ids of the suggestions it applied, and its edits, `[from to inserted]` in the
  coordinates before it, in order, never overlapping."
  (:require [clojure.string :as str]))

;; ── Sections and placing ───────────────────────────────────────────────

(defn- lines
  "Each line of `doc`, in order, as `{:from :next :text}`.
  That is where it starts, where the next one starts, and its text without the line ending."
  [doc]
  (loop [from 0 out []]
    (if (> from (count doc))
      out
      (let [nl (str/index-of doc "\n" from)
            end (or nl (count doc))]
        (recur (inc end) (conj out {:from from :next (if nl (inc nl) end) :text (subs doc from end)}))))))

(defn- fence
  "The fence that the line `text` opens or closes a code block with, such as `\"```\"`, or `nil`."
  [text]
  (second (re-find #"^ {0,3}(`{3,}|~{3,})" text)))

(defn- closes?
  "Whether the fence `closing` closes the code block that the fence `opening` opened."
  [opening closing]
  (and closing
       (= (first opening) (first closing))
       (>= (count closing) (count opening))))

(defn headings
  "The headings of the Markdown text `doc`, in order, leaving out lines in code blocks.
  Each is `{:level :title :from :next}`: its level, its text without the marks and the
  spaces around it, where its line starts, and where the line after it starts."
  [doc]
  (loop [[line & more] (lines (str doc)) open nil out []]
    (if-not line
      out
      (let [{:keys [text]} line
            f (fence text)]
        (cond
          open (recur more (when-not (closes? open f) open) out)
          f    (recur more f out)
          :else (if-let [[_ marks title] (re-find #"^ {0,3}(#{1,6})(?:[ \t]+(.*?))?[ \t]*\r?$" text)]
                  (recur more nil (conj out (assoc (select-keys line [:from :next])
                                                   :level (count marks) :title (str title))))
                  (recur more nil out)))))))

(defn section-range
  "The body of the section headed `heading` in `doc`, as `[from to]`, or `nil` when there is none.
  The section is the first level-two heading with that text, and its body runs from the line
  after it to the next heading of level one or two, or to the end of `doc`."
  [doc heading]
  (let [[h & after] (drop-while #(not (and (= 2 (:level %)) (= heading (:title %))))
                                (headings doc))]
    (when h
      [(:next h) (or (some #(when (<= (:level %) 2) (:from %)) after) (count (str doc)))])))

(defn- occurrences
  "The indexes where `sub` starts in `s`, in order. An empty `sub` occurs nowhere."
  [s sub]
  (if (str/blank? sub)
    []
    (loop [from 0 found []]
      (if-let [i (str/index-of s sub from)]
        (recur (inc i) (conj found i))
        found))))

(defn- trailing-newlines
  "How many characters of line endings, newlines and carriage returns, `s` ends with."
  [s]
  (count (re-find #"[\r\n]*$" s)))

(defn- at-end?
  "Whether the suggestion `s` adds at the end of its place, having no text to find."
  [{:suggestion/keys [op find]}]
  (and (= :add op) (str/blank? find)))

(defn place-in
  "Where the suggestion `s` goes in the range `region` of `text`, by its op and find.
  Returns `{:at [from to]}`, the code that `:suggestion/find` names, or the end of `region`
  for an add with no find, or `{:problem {:reason :not-found :count n}}` unless the find
  occurs once."
  [text region {:suggestion/keys [find] :as s}]
  (let [[from to] region]
   (if (at-end? s)
    {:at [to to]}
    (let [hits (occurrences (subs text from to) find)]
      (if (= 1 (count hits))
        (let [start (+ from (first hits))]
          {:at [start (+ start (count find))]})
        {:problem {:reason :not-found :count (count hits)}})))))

(defn place
  "Where the suggestion `s` goes in `doc`, by its section, op and find.
  Returns `{:at [from to]}`, the text that `:suggestion/find` names in `:suggestion/section`,
  or the end of the section's text for an add with no find. Returns
  `{:problem {:reason :count}}` when it cannot be placed: `:no-section`, or `:not-found` with
  how often the find occurs in the section."
  [doc {:suggestion/keys [section find] :as s}]
  (if-let [[from to] (section-range doc section)]
    (let [body (subs doc from to)]
      (if (at-end? s)
        (let [end (- to (trailing-newlines body))]
          {:at [end end]})
        (let [hits (occurrences body find)]
          (if (= 1 (count hits))
            (let [start (+ from (first hits))]
              {:at [start (+ start (count find))]})
            {:problem {:reason :not-found :count (count hits)}}))))
    {:problem {:reason :no-section :count 0}}))

;; ── Following a range through changes ──────────────────────────────────

(defn edit-between
  "The one edit that turns the text `old` into the text `new`, as `[from to inserted]`, or `nil`."
  [old new]
  (when (not= old new)
    (let [n (min (count old) (count new))
          start (loop [i 0]
                  (if (and (< i n) (= (nth old i) (nth new i))) (recur (inc i)) i))
          end (loop [i 0]
                (if (and (< i (- n start))
                         (= (nth old (- (count old) i 1)) (nth new (- (count new) i 1))))
                  (recur (inc i))
                  i))]
      [start (- (count old) end) (subs new start (- (count new) end))])))

(defn- touches?
  "Whether the edit `edit`, `[from to inserted]`, changes or inserts text inside the range `r`.
  Meeting an end does not count. An empty range is touched by an edit that spans it."
  [edit r]
  (let [[from to] edit
        [a b] r]
    (if (= a b)
      (< from a to)
      (or (and (< from b) (> to a))
          (and (= from to) (< a from b))))))

(defn- map-position
  "Where position `p` is after `edits`, none of which change text around it.
  An insertion exactly at `p` moves it when `after?` is true, and leaves it when false."
  [p edits after?]
  (reduce (fn [q [from to inserted]]
            (if (or (< to p)
                    (and (= to p) (< from to))
                    (and (= from to p) after?))
              (+ q (- (count inserted) (- to from)))
              q))
          p
          edits))

(defn follow
  "Where the range `r`, a `[from to]`, is after the change `c`.
  Returns `{:range r'}`, or `{:touched c}` when an edit of `c` touches it. Text inserted
  at either end stays outside the range, except that an empty range moves past text
  inserted where it is."
  [r c]
  (let [[a b] r
        edits (:change/edits c)]
    (if (some #(touches? % r) edits)
      {:touched c}
      {:range [(map-position a edits true)
               (map-position b edits (= a b))]})))

(defn follow-changes
  "Where an anchor is after `changes`, from where it was before them, `result`.
  `result` and the answer are `{:range r}` or `{:touched change}`, and touched stays touched."
  [result changes]
  (reduce (fn [result c]
            (if (:range result)
              (let [next (follow (:range result) c)]
                (if (:touched next) (reduced next) next))
              (reduced result)))
          result
          changes))

(defn changes-after
  "The changes of `changes` with a version after the suggestion `s` was made."
  [s changes]
  (filter #(> (:change/version %) (:suggestion/version s)) changes))

(defn anchor-now
  "Where the suggestion `s` is now, after the session's `changes`.
  Returns `{:range r}`, `{:touched change}` for the first change that touched it, or
  `{:unplaced true}` when `s` has no `:suggestion/at`."
  [{:suggestion/keys [at] :as s} changes]
  (if (nil? at)
    {:unplaced true}
    (follow-changes {:range at} (changes-after s changes))))

(defn- point-after
  "Where the position `p` is after `edits`, also when an edit changes text around it.
  A position inside a changed range lands at the end of the text inserted there."
  [p edits]
  (loop [[[from to inserted :as e] & more] edits
         delta 0]
    (cond
      (nil? e)   (+ p delta)
      (<= to p)  (recur more (+ delta (- (count inserted) (- to from))))
      (< from p) (+ from delta (count inserted))
      :else      (+ p delta))))

(defn point-now
  "Where the start of the suggestion `s` is now, after `changes`, or `nil` without `:suggestion/at`.
  Unlike [[anchor-now]], it goes on through a change that touched it."
  [{:suggestion/keys [at version]} changes]
  (when at
    (reduce (fn [p c] (point-after p (:change/edits c)))
            (first at)
            (filter #(> (:change/version %) version) changes))))

;; ── Status ─────────────────────────────────────────────────────────────

(defn- overlap?
  "Whether the ranges `r1` and `r2` share text, or are the same empty place."
  [r1 r2]
  (let [[a b] r1
        [c d] r2]
    (or (and (< a d) (< c b))
        (= a b c d))))

(defn- clash?
  "Whether the placed edits `s1` and `s2` cannot both be accepted as they are.
  They clash where they overlap, except two additions at the same empty place, which go
  in one after the other."
  [s1 s2]
  (let [[a b :as r1] (:suggestion/at s1)]
    (and (overlap? r1 (:suggestion/at s2))
         (not (and (= a b) (= :add (:suggestion/op s1) (:suggestion/op s2)))))))

(defn status-at
  "What the suggestion `s` is now, as [[status]] says, from `now`, what [[anchor-now]] gives.
  `now` is not needed with a `decision`. `earlier` are the suggestions its call made before
  it. A `:point` conflicts with nothing."
  [s decision now earlier]
  (let [at :suggestion/at
        edit? #(not= :point (:suggestion/op %))
        clash (when (and (at s) (edit? s))
                (first (filter #(and (at %) (edit? %) (clash? % s)) earlier)))]
    (cond
      decision        {:status (:decision/answer decision)}
      (:unplaced now) {:status :unplaced}
      (:touched now)  {:status :stale :change (:touched now)}
      clash           {:status :conflicting :with (:suggestion/id clash)}
      :else           {:status :pending :range (:range now)})))

(defn status
  "What the suggestion `s` is now, as a map with `:status` and its reason.
  `decision` is the latest decision on it, or `nil`, `changes` all the session's
  changes, and `earlier` the suggestions its call made before it. In this order:

  - `{:status answer}` when there is a decision, with its answer, such as `:accepted`
  - `{:status :unplaced}` when it has no `:suggestion/at`
  - `{:status :stale :change c}` when a change touched it, with that change
  - `{:status :conflicting :with id}` when it overlaps an earlier suggestion of its call
  - `{:status :pending :range r}` otherwise, with where it is now"
  [s decision changes earlier]
  (status-at s decision (when-not decision (anchor-now s changes)) earlier))

;; ── Accepting ──────────────────────────────────────────────────────────

(defn- list-item?
  "Whether the line `line` is an item of a Markdown list, such as `- x`, `* x` or `1. x`."
  [line]
  (boolean (re-find #"^\s*([-*+]|\d+[.)])\s" line)))

(defn- last-line
  "The last line of `text` that is not blank, or `nil`."
  [text]
  (last (remove str/blank? (str/split-lines text))))

(defn- newlines
  "How many newline characters `s` starts with, at most two."
  [s]
  (count (re-find #"^\n{0,2}" s)))

(defn- added
  "The text that adds `text` at the position `p` of `doc`, as a list item or a paragraph.
  A paragraph has a blank line on each side, an item of the list before it has none, and
  `doc` keeps the newline it ends with."
  [doc p text]
  (let [text (str/replace (str text) #"^\n+|\n+$" "")
        before (subs doc 0 p)
        after (subs doc p)
        gap (if (and (list-item? text) (list-item? (str (last-line before)))) 1 2)
        need (fn [have] (apply str (repeat (max 0 (- gap have)) "\n")))]
    (str (when (seq before) (need (count (re-find #"\n{0,2}$" before))))
         text
         (cond
           (not (str/blank? after)) (need (newlines after))
           (and (empty? after) (str/ends-with? before "\n")) "\n"))))

(defn- added-code
  "The code that adds `text` after the code `find`, or after a whole form when `find` is blank."
  [find text]
  (str (if (str/blank? find) "\n\n" "\n") text))

(defn edit-for
  "The edit `[from to inserted]` that accepts the suggestion `s`, now at `r` in `doc`.
  An addition is joined as the `language` of `doc` writes it, Markdown by default."
  ([doc s r] (edit-for doc s r :markdown))
  ([doc s r language]
   (let [{:suggestion/keys [op text find]} s
         [from to] r]
     (case op
       :replace [from to text]
       :delete  [from to ""]
       :add     [to to (if (= :markdown language) (added doc to text) (added-code find text))]))))

(defn- section-end
  "Where the suggestion `s` goes in the Markdown text `doc`, as `[from to]`, or `nil`.
  It is the end of its section, when `s` adds there and the section is in `doc`."
  [doc s]
  (when (and (at-end? s) (not (str/blank? (:suggestion/section s))))
    (:at (place doc s))))

(defn- shift
  "How far the edits that made `text` from `doc` moved what comes after them."
  [doc text]
  (- (count text) (count doc)))

(defn- placed-now
  "Where the suggestion `s`, at `range` in `doc`, goes in `text`, which the edits so far made.
  At the end of a Markdown section it goes where that end is now, and else `range` moves by
  how much the edits so far changed the length. `language` is as for [[edit-for]]."
  [doc text s range language]
  (or (when (= :markdown language) (section-end text s))
      (mapv #(+ % (shift doc text)) range)))

(defn- with-edit
  "The edits `edits`, in the coordinates of `doc`, with `edit` added.
  `edit` is `[from to inserted]` in `text`, the text that `edits` made, and `changed` is the
  text after it. Each of `edits` is `{:from :to :at :inserted}`, with its range in `doc` and
  where it starts in `text`. An edit that starts within the text of the last one, or right
  after it, joins it, so that the two read as one insertion there."
  [doc text edits edit changed]
  (let [[f t inserted] edit
        moved (shift doc text)
        {last-from :from last-to :to last-at :at} (peek edits)]
    (if (and last-to (<= f (+ last-to moved)))
      (let [to (max last-to (- t moved))]
        (conj (pop edits) {:from last-from :to to :at last-at
                           :inserted (subs changed last-at (+ to (shift doc changed)))}))
      (conj edits {:from (- f moved) :to (- t moved) :at f :inserted inserted}))))

(defn edits-for
  "The edits that accept the pending suggestions `ready` together in `doc`, as one change.
  Each of `ready` is `{:suggestion s :range r}`, and `language` is as for [[edit-for]].
  Returns `{:edits :ids :skipped}`. The text is the one that accepting them one at a time
  gives: an addition to the end of a section goes where that end is then. A suggestion that
  overlaps an earlier one is skipped."
  ([doc ready] (edits-for doc ready :markdown))
  ([doc ready language]
   (let [ordered (sort-by (comp vec :range)
                          (for [{s :suggestion :as item} ready]
                            (update item :range #(placed-now doc doc s % language))))
         step (fn [{:keys [text end edits] :as acc} {s :suggestion [from to :as range] :range}]
                (let [[f t inserted :as edit] (edit-for text s (placed-now doc text s range language) language)
                      changed (str (subs text 0 f) inserted (subs text t))
                      last-at (:at (peek edits))]
                  (if (or (and end (< from end)) (and last-at (< f last-at)))
                    (update acc :skipped conj (:suggestion/id s))
                    (-> acc
                        (update :edits #(with-edit doc text % edit changed))
                        (update :ids conj (:suggestion/id s))
                        (assoc :end to :text changed)))))
         {:keys [edits ids skipped]} (reduce step {:text doc :end nil :edits [] :ids [] :skipped []} ordered)]
     {:edits (mapv (juxt :from :to :inserted) edits) :ids ids :skipped skipped})))

(defn apply-edits
  "The text `doc` with `edits` made, each `[from to inserted]` in its coordinates, in order."
  [doc edits]
  (let [[out end] (reduce (fn [[out at] [from to inserted]]
                            [(str out (subs doc at from) inserted) to])
                          ["" 0]
                          edits)]
    (str out (subs doc end))))
