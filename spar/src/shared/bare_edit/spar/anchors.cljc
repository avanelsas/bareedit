(ns bare-edit.spar.anchors
  "Where the assistant's suggestions sit in the document, as pure functions of values.
  A suggestion never changes after it arrives. It is placed once, against the document the
  model saw, and keeps that range as `:at`. Where it is now, and whether it is still worth
  answering, are computed from the changes made since. A change is
  `{:version :by :edits}`: the document version it makes, who made it (`:developer`,
  `:disk`, or the ids of the suggestions it applied), and its edits as
  `[from to inserted]`, all in the coordinates of the document before the change, in
  order and not overlapping."
  (:require [clojure.string :as str]))

;; ── Sections and placing ───────────────────────────────────────────────

(defn section-range
  "The body of the section headed `heading` in `doc`, as `[from to]`.
  The body starts after the heading's line and ends where the next level-two heading
  starts, or at the end of `doc`. Returns `nil` when there is no such section."
  [doc heading]
  (let [line (str "## " heading "\n")
        at (cond
             (str/starts-with? doc line) 0
             :else (some-> (str/index-of doc (str "\n" line)) inc))]
    (when at
      (let [from (+ at (count line))
            next-heading (str/index-of doc "\n## " (max 0 (dec from)))]
        [from (if next-heading (inc next-heading) (count doc))]))))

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
  "How many newline characters end the string `s`."
  [s]
  (count (re-find #"\n*$" s)))

(defn place-in
  "Where the suggestion `s` goes in the range `region` of `text`, the code the model saw.
  `region` is `[from to]`, the code the question was about. `s` holds `:op` and `:find`. Returns `{:at [from to]}`: for `:replace` and `:delete` the
  code that changes, and for `:add` the code it follows, or an empty range at the end of
  the range when `:find` is blank. Returns `{:problem {:reason :not-found :count n}}` when
  `:find` does not occur exactly once in the range."
  [text region {:keys [op find]}]
  (let [[from to] region]
   (if (and (= op :add) (str/blank? find))
    {:at [to to]}
    (let [hits (occurrences (subs text from to) find)]
      (if (= 1 (count hits))
        (let [start (+ from (first hits))]
          {:at [start (+ start (count find))]})
        {:problem {:reason :not-found :count (count hits)}})))))

(defn place
  "Where the suggestion `s` goes in `doc`, the document the model saw.
  `s` holds `:section`, `:op` and `:find`. Returns `{:at [from to]}`: for `:replace` and
  `:delete` the text that changes, for `:add` the text it follows, or an empty range at the
  end of the section's text when `:find` is blank. Returns `{:problem {:reason :count}}`
  when it cannot be placed: `:reason` is `:no-section`, or `:not-found` with the number of
  times `:find` occurs in the section, which is not once."
  [doc {:keys [section op find]}]
  (if-let [[from to] (section-range doc section)]
    (let [body (subs doc from to)]
      (if (and (= op :add) (str/blank? find))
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
  "The one edit that turns the text `old` into the text `new`, as `[from to inserted]`.
  It spans what lies between the start and the end the two texts share. Returns `nil`
  when they are the same."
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
  "Whether the edit `edit`, a `[from to inserted]`, touches the range `r`, a `[from to]`.
  An edit touches a range when it changes text inside it, or inserts text strictly inside
  it. An edit that only meets an end does not. An empty range is touched by an edit that
  spans it."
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
        edits (:edits c)]
    (if (some #(touches? % r) edits)
      {:touched c}
      {:range [(map-position a edits true)
               (map-position b edits (= a b))]})))

(defn follow-changes
  "Where an anchor is after `changes`, from where it was before them, `result`.
  `result` is `{:range r}` or `{:touched change}`, and so is the answer. A touched anchor
  stays touched, so later changes do not matter to it. Following all changes at once, or
  some and then the rest, gives the same answer."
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
  (filter #(> (:version %) (:version s)) changes))

(defn anchor-now
  "Where the suggestion `s` is in the current document, given the session's `changes`.
  Follows `:at` through each change with a version after the suggestion's `:version`.
  Returns `{:range r}`, `{:touched change}` for the first change that touched it, or
  `{:unplaced true}` when `s` has no `:at`."
  [{:keys [at] :as s} changes]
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
  "Where the start of the suggestion `s` is in the current document, given `changes`.
  Unlike [[anchor-now]], it follows the start also through a change that touched it, so a
  stale suggestion still has a place to be shown. Returns `nil` when `s` has no `:at`."
  [{:keys [at version]} changes]
  (when at
    (reduce (fn [p c] (point-after p (:edits c)))
            (first at)
            (filter #(> (:version %) version) changes))))

;; ── Status ─────────────────────────────────────────────────────────────

(defn- overlap?
  "Whether the ranges `r1` and `r2` share text, or are the same empty place."
  [r1 r2]
  (let [[a b] r1
        [c d] r2]
    (or (and (< a d) (< c b))
        (= a b c d))))

(defn status-at
  "What the suggestion `s` is now, given `now`, where it is now, see [[status]].
  `now` is what [[anchor-now]] gives. With a `decision`, it is not needed. `earlier` are
  the suggestions its call made before it. A point of a review of code, operation
  `:point`, has no edit, so it conflicts with nothing."
  [s decision now earlier]
  (let [edit? #(not= :point (:op %))
        clash (when (and (:at s) (edit? s))
                (first (filter #(and (:at %) (edit? %) (overlap? (:at %) (:at s))) earlier)))]
    (cond
      decision        {:status (:decision decision)}
      (:unplaced now) {:status :unplaced}
      (:touched now)  {:status :stale :by (:by (:touched now)) :version (:version (:touched now))}
      clash           {:status :conflicting :with (:id clash)}
      :else           {:status :pending :range (:range now)})))

(defn status
  "What the suggestion `s` is now, as a map with `:status` and its reason.
  `decision` is the developer's latest `{:decision}` on it, or `nil`. `changes` are all
  changes of the session. `earlier` are the suggestions the same call made before `s`,
  which for a review are the points before it. In this order:

  - `{:status :accepted}` or `{:status :rejected}` when there is a decision
  - `{:status :unplaced}` when it has no `:at`
  - `{:status :stale :by :version}` when a change touched it, naming that change
  - `{:status :conflicting :with id}` when it overlaps an earlier suggestion of its call
  - `{:status :pending :range r}` otherwise, with where it is now

  See [[status-at]], which takes where the suggestion is now instead of the changes."
  [s decision changes earlier]
  (status-at s decision (when-not decision (anchor-now s changes)) earlier))

;; ── Accepting ──────────────────────────────────────────────────────────

(defn- list-item?
  "Whether the line `line` is an item of a Markdown list, such as `- x`, `* x` or `1. x`."
  [line]
  (boolean (re-find #"^\s*([-*+]|\d+[.)])\s" line)))

(defn- line-before
  "The line of `doc` that ends at the position `p`, from its start up to `p`."
  [doc p]
  (let [start (some-> (str/last-index-of (subs doc 0 p) "\n") inc)]
    (subs doc (or start 0) p)))

(defn- newlines
  "How many newline characters `s` starts with, at most two."
  [s]
  (count (re-find #"^\n{0,2}" s)))

(defn- added
  "The text that adds `text` at the position `p` of `doc`, with what separates it.
  A list item added after a list item goes on the next line. Anything else is a paragraph
  of its own: a blank line comes before it, and a blank line stays between it and what
  follows, unless only the end of the document follows."
  [doc p text]
  (let [before (subs doc 0 p)
        after (subs doc p)
        need (fn [n have] (apply str (repeat (max 0 (- n have)) "\n")))]
    (if (and (list-item? text) (list-item? (line-before doc p)))
      (str "\n" text (when (and (seq after) (zero? (newlines after))) "\n"))
      (str (when (seq before) (need 2 (newlines (apply str (reverse before)))))
           text
           (when-not (str/blank? after) (need 2 (newlines after)))))))

(defn- added-code
  "The code that adds `text` after the range ending at `to`, for a suggestion with `find`.
  After a whole form, when `find` is blank, it is a form of its own, after a blank line.
  After code inside a form, it goes on the next line."
  [find text]
  (str (if (str/blank? find) "\n\n" "\n") text))

(defn edit-for
  "The edit `[from to inserted]` that accepts the suggestion `s`, now at `r` in `doc`.
  A replacement puts its `:text` in place of the range, and a deletion removes the range.
  An addition puts its `:text` after the range, joined by the `language` of `doc`. In
  Markdown, the language of a document and the default, a list item after a list item
  goes on the next line, and anything else is a paragraph of its own, with a blank line
  before and after. In code, the addition is joined as [[added-code]] says."
  ([doc s r] (edit-for doc s r :markdown))
  ([doc s r language]
   (let [{:keys [op text find]} s
         [from to] r]
     (case op
       :replace [from to text]
       :delete  [from to ""]
       :add     [to to (if (= :markdown language) (added doc to text) (added-code find text))]))))

(defn edits-for
  "The edits that accept the pending suggestions `ready` together in `doc`, as one change.
  `doc` is in `language`, Markdown by default, which decides how an addition is joined,
  see [[edit-for]].
  Each item of `ready` is `{:suggestion s :range r}`, with `r` where `s` is now. The
  suggestions are taken in document order. One that overlaps a suggestion before it is
  skipped, so the edits never overlap. Returns `{:edits :ids :skipped}`: the edits in the
  coordinates before the change, the ids applied, and the ids skipped."
  ([doc ready] (edits-for doc ready :markdown))
  ([doc ready language]
  (let [ordered (sort-by (comp vec :range) ready)
        step (fn [acc {:keys [suggestion range]}]
               (let [[_ last-to] (:last acc)]
                 (if (and last-to (< (first range) last-to))
                   (update acc :skipped conj (:id suggestion))
                   (-> acc
                       (update :edits conj (edit-for doc suggestion range language))
                       (update :ids conj (:id suggestion))
                       (assoc :last range)))))]
    (dissoc (reduce step {:edits [] :ids [] :skipped []} ordered) :last))))

(defn apply-edits
  "The text `doc` with `edits` made, as [[edits-for]] returns them.
  Each edit is `[from to inserted]`, in the coordinates of `doc`, in order and not
  overlapping. The editor makes the same edits in its tab as one change, and a test of
  BareEdit's checks that the two texts agree."
  [doc edits]
  (let [[out end] (reduce (fn [[out at] [from to inserted]]
                            [(str out (subs doc at from) inserted) to])
                          ["" 0]
                          edits)]
    (str out (subs doc end))))
