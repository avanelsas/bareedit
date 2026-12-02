(ns bare-edit.assistant.diff
  "The changes between two versions of a document, line by line, as text a model reads.
  A review of the changes sends it, so the model knows what changed since the last
  review. The lines are matched by their longest common subsequence, which suits the size
  of an exploration document."
  (:require [clojure.string :as str]))

(def context-lines
  "How many unchanged lines show around each change."
  2)

(defn- lines
  "The lines of the text `text`, without their line ends."
  [text]
  (if (= "" text) [] (str/split text #"\n" -1)))

(defn- common-lengths
  "The table of the longest common subsequence of the line vectors `a` and `b`.
  The entry at `[i j]` is its length for the lines of `a` from `i` and of `b` from `j`."
  [a b]
  (let [n (count a)
        m (count b)]
    (reduce (fn [table i]
              (reduce (fn [table j]
                        (assoc table [i j]
                               (if (= (a i) (b j))
                                 (inc (get table [(inc i) (inc j)] 0))
                                 (max (get table [(inc i) j] 0) (get table [i (inc j)] 0)))))
                      table
                      (range (dec m) -1 -1)))
            {}
            (range (dec n) -1 -1))))

(defn- shared-ends
  "How many lines the line vectors `a` and `b` share at their start and at their end.
  Returns `[head tail]`. The two never overlap, so neither counts a line twice."
  [a b]
  (let [n (min (count a) (count b))
        head (count (take-while true? (map = a b)))
        tail (count (take-while true? (map = (rseq a) (rseq b))))]
    [head (min tail (- n head))]))

(defn- middle-changes
  "The changes between the line vectors `a` and `b`, which share no first or last line.
  Each is `[mark line]`, see [[line-changes]]."
  [a b]
  (let [table (common-lengths a b)]
    (loop [i 0 j 0 out []]
      (cond
        (and (< i (count a)) (< j (count b)) (= (a i) (b j)))
        (recur (inc i) (inc j) (conj out [:same (a i)]))

        (and (< i (count a))
             (or (>= j (count b))
                 (>= (get table [(inc i) j] 0) (get table [i (inc j)] 0))))
        (recur (inc i) j (conj out [:gone (a i)]))

        (< j (count b))
        (recur i (inc j) (conj out [:added (b j)]))

        :else out))))

(defn line-changes
  "The lines of the texts `old` and `new`, in order, each as `[mark line]`.
  `mark` is `:same` for a line in both, `:gone` for a line only in `old`, and `:added`
  for a line only in `new`. The lines both texts share at their start and end are taken
  off first, so the matching works on the part that changed."
  [old new]
  (let [a (lines old)
        b (lines new)
        [head tail] (shared-ends a b)
        same #(for [line %] [:same line])]
    (vec (concat (same (subvec a 0 head))
                 (middle-changes (subvec a head (- (count a) tail)) (subvec b head (- (count b) tail)))
                 (same (subvec a (- (count a) tail)))))))

(def ^:private marks
  "The mark before each kind of line in the text of a diff."
  {:same "  " :gone "- " :added "+ "})

(defn- shown-lines
  "The indexes of the lines of `changes` that a diff shows, in order, in groups.
  A changed line shows with [[context-lines]] lines around it, and the lines that follow
  each other form one group."
  [changes]
  (let [changed (keep-indexed (fn [i [mark]] (when (not= :same mark) i)) changes)
        shown (into (sorted-set)
                    (for [i changed
                          k (range (- i context-lines) (+ i context-lines 1))
                          :when (< -1 k (count changes))]
                      k))]
    (reduce (fn [groups k]
              (if (= (dec k) (peek (peek groups)))
                (conj (pop groups) (conj (peek groups) k))
                (conj groups [k])))
            []
            shown)))

(defn text
  "The changes from the text `old` to the text `new`, as text, or `nil` when they are the same.
  A removed line starts with `- `, an added one with `+ `, and an unchanged one with two
  spaces. Only [[context-lines]] unchanged lines show around each change, and `…` stands
  for the unchanged lines left out between two changes."
  [old new]
  (let [changes (line-changes old new)
        groups (shown-lines changes)]
    (when (seq groups)
      (str/join "\n…\n"
                (for [group groups]
                  (str/join "\n" (for [k group
                                       :let [[mark line] (changes k)]]
                                   (str (marks mark) line))))))))
