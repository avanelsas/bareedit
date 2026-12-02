(ns bare-edit.assistant.json
  "Reading the model's JSON reply, whole or while it is still arriving.
  One parser does both. It reads as far as the text goes and says of each value whether it
  is done. [[parse]] asks for one done value. [[partial-json]] reads a reply that is cut
  off anywhere, and says which top-level values are complete, which string is still
  growing, and which items of top-level arrays are complete. Objects become maps with
  keyword keys. Pure, and the same in Clojure and ClojureScript."
  (:require [clojure.string :as str]))

(defn- code-char
  "The character with the UTF-16 code unit `n`, as a string."
  [n]
  #?(:clj (str (char n)) :cljs (.fromCharCode js/String n)))

(defn- hex
  "The number written in hexadecimal by the string `s`.
  Returns `nil` when `s` is not four hexadecimal digits."
  [s]
  (when (re-matches #"[0-9a-fA-F]{4}" s)
    #?(:clj (Integer/parseInt s 16) :cljs (js/parseInt s 16))))

(def ^:private escapes
  "The character each one-letter JSON escape stands for."
  {\" "\"" \\ "\\" \/ "/" \b "\b" \f "\f" \n "\n" \r "\r" \t "\t"})

(defn decode-string
  "The text of the JSON string body `s`, the part between the quotes, with escapes decoded.
  Stops before an escape that is cut off at the end, so a string that is still arriving
  gives the text up to its last complete character. An unknown escape gives the
  character after the backslash."
  [s]
  (let [n (count s)]
    (loop [i 0 out []]
      (if (>= i n)
        (str/join out)
        (let [c (nth s i)]
          (if (not= c \\)
            (recur (inc i) (conj out (str c)))
            (let [e (get s (inc i))]
              (cond
                (nil? e) (str/join out)
                (= e \u0075) (if-let [code (and (<= (+ i 6) n) (hex (subs s (+ i 2) (+ i 6))))]
                               (recur (+ i 6) (conj out (code-char code)))
                               (str/join out))
                :else (recur (+ i 2) (conj out (get escapes e (str e))))))))))))

;; ── One parser, for whole and cut-off text ─────────────────────────────
;;
;; Each reader takes the text and an index, and returns `{:value :end :done? :kind}`: the
;; value read so far, the index after it, whether it is complete, and its kind (`:object`,
;; `:array`, `:string` or `:scalar`). An object also gives `:entries`, and an array
;; `:items`, each a reader result, so a caller can tell the complete parts from the rest.
;; A reader that finds the text at an end gives `{:end n :done? false :empty? true}`.

(declare ^:private read-value)

(defn- space?
  "Whether the character `c` is JSON white space."
  [c]
  (contains? #{\space \tab \newline \return} c))

(defn- skip-space
  "The index of the first character at or after `i` in `s` that is not white space."
  [s i]
  (loop [i i]
    (if (and (< i (count s)) (space? (nth s i)))
      (recur (inc i))
      i)))

(defn- fail
  "Throws a parse problem that names the place `i`."
  [i]
  (throw (ex-info (str "Not valid JSON at " i) {:at i})))

(defn- read-string-at
  "The string in `s` that starts with the quote at `i`."
  [s i]
  (let [n (count s)
        result (fn [end done?]
                 {:value (decode-string (subs s (inc i) (if done? (dec end) end)))
                  :end end :done? done? :kind :string})]
    (loop [j (inc i) esc? false]
      (cond
        (>= j n)         (result n false)
        esc?             (recur (inc j) false)
        (= \\ (nth s j)) (recur (inc j) true)
        (= \" (nth s j)) (result (inc j) true)
        :else            (recur (inc j) false)))))

(def ^:private literals
  "The JSON words and their values."
  {"true" true "false" false "null" nil})

(defn- read-literal
  "The word `true`, `false` or `null` in `s` at `i`. A word cut off at the end is not done."
  [s i]
  (let [rest-of (subs s i)
        word (some #(when (str/starts-with? rest-of %) %) (keys literals))
        cut-off? (some #(str/starts-with? % rest-of) (keys literals))]
    (cond
      word     {:value (literals word) :end (+ i (count word)) :done? true :kind :scalar}
      cut-off? {:end (count s) :done? false :kind :scalar}
      :else    (fail i))))

(defn- read-number
  "The number in `s` at `i`.
  A number that reaches the end of `s` is not done, because more digits may follow."
  [s i]
  (let [m (re-find #"^-?\d*(\.\d*)?([eE][+-]?\d*)?" (subs s i))
        text (if (string? m) m (first m))
        end (+ i (count text))]
    (cond
      (empty? text) (fail i)
      (< end (count s))
      {:value #?(:clj  (if (re-find #"[.eE]" text) (Double/parseDouble text) (Long/parseLong text))
                 :cljs (js/Number text))
       :end end :done? true :kind :scalar}
      :else {:end end :done? false :kind :scalar})))

(defn- read-parts
  "The parts of the array or object in `s` that opens at `i` and closes with `close`.
  `read-part` reads one part at an index and returns a reader result, or `nil` when the
  text ends before the part has begun. Returns the parts read and the container's `:end`
  and `:done?`."
  [s i close read-part]
  (let [n (count s)]
    (loop [j (skip-space s (inc i)) parts []]
      (cond
        (>= j n)            {:parts parts :end n :done? false}
        (= close (nth s j)) {:parts parts :end (inc j) :done? true}
        :else
        (let [part (read-part s j)]
          (if (or (nil? part) (not (:done? part)))
            {:parts (cond-> parts part (conj part)) :end n :done? false}
            (let [k (skip-space s (:end part))]
              (cond
                (>= k n)            {:parts (conj parts part) :end n :done? false}
                (= \, (nth s k))    (recur (skip-space s (inc k)) (conj parts part))
                (= close (nth s k)) {:parts (conj parts part) :end (inc k) :done? true}
                :else               (fail k)))))))))

(defn- read-entry
  "One `\"key\": value` entry of an object in `s` at `i`, as a reader result with `:key`.
  Returns `nil` when the text ends before the value has begun."
  [s i]
  (when-not (= \" (nth s i)) (fail i))
  (let [k (read-string-at s i)
        j (skip-space s (:end k))]
    (when (and (:done? k) (< j (count s)))
      (when-not (= \: (nth s j)) (fail j))
      (let [v (read-value s (skip-space s (inc j)))]
        (when-not (:empty? v)
          (assoc v :key (keyword (:value k))))))))

(defn- read-item
  "One item of an array in `s` at `i`, as a reader result, or `nil` at the end of `s`."
  [s i]
  (let [v (read-value s i)]
    (when-not (:empty? v) v)))

(defn- read-value
  "The JSON value in `s` that starts at `i`, as a reader result."
  [s i]
  (let [c (get s i)]
    (cond
      (nil? c) {:end (count s) :done? false :empty? true}
      (= c \{) (let [{:keys [parts end done?]} (read-parts s i \} read-entry)]
                 {:value (into {} (map (juxt :key :value)) parts) :entries parts
                  :end end :done? done? :kind :object})
      (= c \[) (let [{:keys [parts end done?]} (read-parts s i \] read-item)]
                 {:value (mapv :value parts) :items parts :end end :done? done? :kind :array})
      (= c \") (read-string-at s i)
      (#{\t \f \n} c) (read-literal s i)
      :else (read-number s i))))

(defn parse
  "The value of the JSON text `s`, or `nil` with nothing but white space.
  Objects become maps with keyword keys. Throws when `s` is not one complete, valid JSON
  value. `s` is whole, so a number at its very end is complete: the readers see it with a
  space after it, which JSON allows."
  [s]
  (let [padded (str s " ")
        i (skip-space padded 0)]
    (when (< i (count padded))
      (let [{:keys [value end done?]} (read-value padded i)]
        (when-not done? (fail (count s)))
        (when (< (skip-space padded end) (count padded)) (fail end))
        value))))

(defn partial-json
  "What the JSON object `s`, which may be cut off anywhere, holds so far.
  Returns `{:complete :growing :started :items}`:

  - `:complete`, a map from each top-level key whose value is complete to that value
  - `:growing`, a map from the top-level key whose string value is still arriving to its
    text so far, up to its last complete character
  - `:started`, the set of top-level keys whose value has begun
  - `:items`, a map from each top-level key whose value is an array to its complete items
    so far

  Throws when what has arrived cannot be the start of a JSON object."
  [s]
  (let [i (skip-space s 0)
        entries (if (< i (count s))
                  (let [top (read-value s i)]
                    (when-not (= :object (:kind top)) (fail i))
                    (:entries top))
                  [])
        open (first (remove :done? entries))]
    {:complete (into {} (map (juxt :key :value)) (filter :done? entries))
     :growing  (if (= :string (:kind open)) {(:key open) (:value open)} {})
     :started  (set (map :key entries))
     :items    (into {}
                     (for [e entries :when (= :array (:kind e))]
                       [(:key e) (mapv :value (filter :done? (:items e)))]))}))

;; ── Checking a value against a schema ──────────────────────────────────

(defn valid?
  "Whether `value`, as [[parse]] gives it, has the shape the JSON schema `schema` describes.
  The schema is written in EDN, and uses only what the reply schemas use: `:type` of
  `\"object\"`, `\"array\"`, `\"string\"`, `\"number\"`, `\"boolean\"` or `\"null\"`,
  `:properties`, `:required`, `:additionalProperties` false, `:items`, `:enum` and
  `:anyOf`. Property names are keywords in both the schema and the value."
  [schema value]
  (let [{:keys [type properties required additionalProperties items enum anyOf]} schema]
    (cond
      anyOf (boolean (some #(valid? % value) anyOf))
      (and enum (not (some #{value} enum))) false
      :else
      (case type
        "object"  (and (map? value)
                       (every? #(contains? value (keyword %)) required)
                       (or (not= false additionalProperties)
                           (every? #(contains? properties %) (keys value)))
                       (every? (fn [[k v]] (or (not (contains? properties k))
                                               (valid? (get properties k) v)))
                               value))
        "array"   (and (vector? value) (every? #(valid? items %) value))
        "string"  (string? value)
        "number"  (number? value)
        "boolean" (boolean? value)
        "null"    (nil? value)
        true))))
