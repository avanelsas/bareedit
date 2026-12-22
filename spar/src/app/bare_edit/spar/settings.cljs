(ns bare-edit.spar.settings
  "BareSpar's part of a new settings file, its default settings as comments."
  (:require [bare-edit.spar.protocol :as sp]
            [clojure.string :as str]))

(def ^:private entry-keys
  "The keys of a provider entry, in the order the settings file shows them."
  [:adapter :model :key-env :options :by-role :by-assistant :prices])

(def ^:private width
  "The longest line of a comment, its ` ;; ` included."
  90)

(defn- comment-lines
  "The text `text` as comment lines of at most [[width]], the first opening with `lead`.
  Lines after the first open with `more`, or with `lead` when no `more` is given. A line
  never starts with a keyword, since the settings file's test reads such a line as a
  setting: a word that would start one stays on the line before."
  ([lead text] (comment-lines lead lead text))
  ([lead more text]
   (loop [words (str/split text #" ") line nil lines []]
     (if-let [w (first words)]
       (let [joined (str (or line (if (seq lines) more lead)) (when line " ") w)]
         (if (and line (> (count joined) width) (not (str/starts-with? w ":")))
           (recur (rest words) (str more w) (conj lines line))
           (recur (rest words) joined lines)))
       (cond-> lines line (conj line))))))

(def ^:private advice
  "What each kind of call costs against what it gives, as found in tests.
  Each holds the words for the kind, `:what`, a call of it, `:call`, whose default model and
  effort its line shows, and the `:advice`."
  [{:what "The exploration, spec and plan chats" :call [:exploration :talk]
    :advice (str "At low effort they cost about half, and the replies held in a test. On Sonnet "
                 "they cost about a third, but missed tensions and judged where they should only "
                 "ask, so Opus is advised.")}
   {:what "The coding chat" :call [:coding :talk]
    :advice (str "On Opus it costs about three times as much, and its replies were no better in "
                 "a test. Low effort saves nothing here, since its replies are short.")}
   {:what "The reviews" :call [:exploration :review]
    :advice (str "On Sonnet they cost about half and came close in a test. Haiku is not "
                 "advised: its reviews were long and weak.")}
   {:what "The exit check" :call [:exploration :exit-check]
    :advice (str "On Opus it costs about twice as much, with points no better in a test. Haiku "
                 "held up, at a twentieth of the cost.")}
   {:what "The spec's skeleton" :call [:spec :skeleton]
    :advice (str "On Opus it costs about twice as much, no better in a test. Haiku added what "
                 "the exploration did not say.")}
   {:what "What next" :call [:coding :what-next]
    :advice (str "On Opus it costs about twice as much, no better in a test. Haiku held up, at "
                 "a tenth of the cost.")}
   {:what "The blind spots" :call [:exploration :blind-spots]
    :advice (str "On Opus they cost about twice as much, no better in a test. Haiku held up, at "
                 "a tenth of the cost.")}])

(defn- default-choice
  "The default model and effort of a call of `assistant` in `role`, as words."
  [assistant role]
  (let [{:keys [provider providers]} sp/default-settings
        {:keys [model options]} (sp/for-role (get providers provider) assistant role)]
    (str model " at " (:effort options) " effort")))

(defn- cost-lines
  "The comment lines that weigh cost against quality, each kind of call with its default."
  []
  (concat
   (comment-lines " ;; "
                  (str "Cost and quality. Each kind of call has its own model and effort. In an "
                       "entry, :by-role sets a :model and :options for a role in every assistant: "
                       "the chat :talk, the reviews :review and :review-changes, :exit-check, the "
                       "spec's :skeleton, :blind-spots, or :what-next, such as {:talk {:options "
                       "{:effort \"low\"}}}. Then :by-assistant sets them for one assistant's "
                       "role, such as {:coding {:talk {:model \"claude-opus-5-5\"}}}. The most "
                       "specific wins: :by-assistant over :by-role, and :by-role over the entry. "
                       "The defaults are what held up best for their cost in tests:"))
   (mapcat (fn [{:keys [what call advice]}]
             (comment-lines " ;;   " " ;;     " (str what ": " (apply default-choice call) ". " advice)))
           advice)
   (comment-lines " ;; "
                  (str "Each reply shows the model and options that answered, and the cost line "
                       "adds them up. A long chat costs more with each message until it reaches "
                       "its :talk-limit, and then leaves out the share :talk-drop of its oldest "
                       "turns. The cache keeps a chat for an hour, so a pause between messages "
                       "costs nothing extra. Set :cache-ttl to \"5m\" only when you answer within "
                       "minutes."))))

(def ^:private split-keys
  "The keys of a provider entry whose map shows one key on each line, aligned."
  #{:by-role :prices})

(defn- value-lines
  "The lines of the value `v`: one line, or for a map of `split?` one key on each line.
  The keys of a split map are aligned, and the lines after the first start with a space,
  so that their keys stand under the first."
  [v split?]
  (if (and split? (map? v) (< 1 (count v)))
    (let [width (apply max (map #(count (pr-str %)) (keys v)))
          entries (for [[k x] v] (str (.padEnd (pr-str k) width) " " (pr-str x)))]
      (concat [(str "{" (first entries))]
              (map #(str " " %) (butlast (rest entries)))
              [(str " " (last entries) "}")]))
    [(pr-str v)]))

(defn- key-lines
  "The keys of `entry` that it has, in the order of [[entry-keys]], each with its value.
  The maps of [[split-keys]] take a line for each of their keys."
  [entry]
  (let [key-width (apply max (map #(count (str %)) entry-keys))
        indent (apply str (repeat (inc key-width) " "))]
    (mapcat (fn [k]
              (let [[first-line & more] (value-lines (get entry k) (split-keys k))]
                (cons (str (.padEnd (str k) key-width) " " first-line)
                      (map #(str indent %) more))))
            (filter #(contains? entry %) entry-keys))))

(defn- example-lines
  "The lines that show [[bare-edit.spar.protocol/example-entries]], each its text, then its entry.
  The entry is commented twice: taking one comment mark off, as the settings file's test does,
  leaves it a comment."
  []
  (mapcat (fn [{:example/keys [about entry] entry-name :example/name}]
            (let [open (str " ;; ;; " (pr-str entry-name) " {")
                  indent (str " ;; ;;" (apply str (repeat (- (count open) 6) " ")))
                  [first-line & more] (key-lines entry)]
              (concat [""]
                      (comment-lines " ;; " about)
                      [(str open first-line)]
                      (map #(str indent %) (butlast more))
                      [(str indent (last more) "}")])))
          sp/example-entries))

(defn lines
  "The lines of the settings file that show BareSpar's default settings, as comments."
  []
  (let [{:keys [provider providers never-send]} sp/default-settings
        [entry-name entry] (first providers)
        open (str " ;;        :providers  {" (pr-str entry-name) " {")
        indent (str " ;;" (apply str (repeat (- (count open) 3) " ")))
        lines (key-lines entry)]
    (concat
     [" ;; BareSpar, BareEdit's sparring partner: the assistants for explorations, specs,"
      " ;; plans and code. Its calls go to the entry of the providers that :provider names,"
      " ;; so changing it switches the model. Each entry names its :adapter, the way its API"
      " ;; is spoken to, and its :model. The adapter :anthropic is supported. Those for the"
      " ;; Chat Completions API are experimental: :openai, :openrouter, :deepseek, :ollama"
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
      " ;; The others take :reasoning_effort and :temperature. The prices are dollars per"
      " ;; million tokens, by model, for the cost line, and the ones you set are added to"
      " ;; these. The files in :never-send are never sent to the model: each is a pattern"
      " ;; matched against a file's name, where * stands for any characters."
      ""]
     (cost-lines)
     (example-lines)
     [""
      (str " ;; :spar {:provider   " (pr-str provider))
      (str open (first lines))]
     (map #(str indent %) (butlast (rest lines)))
     [(str indent (last lines) "}}")
      (str " ;;        :never-send " (pr-str never-send) "}")])))
