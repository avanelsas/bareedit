(ns bare-edit.assistant.anchors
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

(defn anchor-now
  "Where the suggestion `s` is in the current document, given the session's `changes`.
  Follows `:at` through each change with a version after the suggestion's `:version`.
  Returns `{:range r}`, `{:touched change}` for the first change that touched it, or
  `{:unplaced true}` when `s` has no `:at`."
  [{:keys [at version]} changes]
  (if (nil? at)
    {:unplaced true}
    (reduce (fn [result c]
              (if (:range result)
                (let [next (follow (:range result) c)]
                  (if (:touched next) (reduced next) next))
                (reduced result)))
            {:range at}
            (filter #(> (:version %) version) changes))))

;; ── Status ─────────────────────────────────────────────────────────────

(defn- overlap?
  "Whether the ranges `r1` and `r2` share text, or are the same empty place."
  [r1 r2]
  (let [[a b] r1
        [c d] r2]
    (or (and (< a d) (< c b))
        (= a b c d))))

(defn status
  "What the suggestion `s` is now, as a map with `:status` and its reason.
  `decision` is the developer's latest `{:decision}` on it, or `nil`. `changes` are all
  changes of the session. `earlier` are the suggestions the same call made before `s`,
  which for a review are the points before it. In this order:

  - `{:status :accepted}` or `{:status :rejected}` when there is a decision
  - `{:status :unplaced}` when it has no `:at`
  - `{:status :stale :by :version}` when a change touched it, naming that change
  - `{:status :conflicting :with id}` when it overlaps an earlier suggestion of its call
  - `{:status :pending :range r}` otherwise, with where it is now"
  [s decision changes earlier]
  (let [now (anchor-now s changes)
        clash (when (:at s)
                (first (filter #(and (:at %) (overlap? (:at %) (:at s))) earlier)))]
    (cond
      decision        {:status (:decision decision)}
      (:unplaced now) {:status :unplaced}
      (:touched now)  {:status :stale :by (:by (:touched now)) :version (:version (:touched now))}
      clash           {:status :conflicting :with (:id clash)}
      :else           {:status :pending :range (:range now)})))

;; ── Accepting ──────────────────────────────────────────────────────────

(defn edit-for
  "The edit `[from to inserted]` that accepts the suggestion `s`, which is now at `r`.
  A replacement puts its `:text` in place of the range, a deletion removes the range, and
  an addition puts its `:text` on a new line after the range."
  [s r]
  (let [{:keys [op text]} s
        [from to] r]
    (case op
      :replace [from to text]
      :delete  [from to ""]
      :add     [to to (str "\n" text)])))

(defn edits-for
  "The edits that accept the pending suggestions `ready` together, as one change.
  Each item of `ready` is `{:suggestion s :range r}`, with `r` where `s` is now. The
  suggestions are taken in document order. One that overlaps a suggestion before it is
  skipped, so the edits never overlap. Returns `{:edits :ids :skipped}`: the edits in the
  coordinates before the change, the ids applied, and the ids skipped."
  [ready]
  (let [ordered (sort-by (comp vec :range) ready)
        step (fn [acc {:keys [suggestion range]}]
               (let [[_ last-to] (:last acc)]
                 (if (and last-to (< (first range) last-to))
                   (update acc :skipped conj (:id suggestion))
                   (-> acc
                       (update :edits conj (edit-for suggestion range))
                       (update :ids conj (:id suggestion))
                       (assoc :last range)))))]
    (dissoc (reduce step {:edits [] :ids [] :skipped []} ordered) :last)))
