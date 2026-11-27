(ns bare-edit.settings
  "The text of a new settings file, built from BareDOM's own presets.
  It names every setting with the value the preset gives it, as comments, so the reader sees
  the whole file and saving it unchanged gives the same look as no file."
  (:require [bare-edit.protocol :as p]
            [bare-edit.skip :as skip]
            [baredom.components.x-theme.model :as theme]
            [clojure.string :as str]))

(def colour-tokens
  "Each syntax colour of the settings, paired with the theme token that holds it.
  The settings text lists them in this order."
  [[:comment  theme/tk-color-syntax-comment]
   [:keyword  theme/tk-color-syntax-keyword]
   [:string   theme/tk-color-syntax-string]
   [:constant theme/tk-color-syntax-constant]
   [:function theme/tk-color-syntax-function]
   [:type     theme/tk-color-syntax-type]
   [:tag      theme/tk-color-syntax-tag]])

(def ^:private browser-px
  "The browser's usual default font size in pixels, the size of one `rem`."
  16)

(defn- pixels
  "The size in pixels of the CSS length `s` in `rem` or `px`, or `nil` for any other unit.
  A `rem` is [[browser-px]] pixels."
  [s]
  (when-let [[_ n unit] (re-matches #"([0-9.]+)(rem|px)" (str s))]
    (let [v (* (js/parseFloat n) (if (= unit "rem") browser-px 1))]
      (if (== v (js/Math.round v)) (js/Math.round v) v))))

(defn preset-values
  "The settings that the built-in preset named `preset` gives, as a settings map.
  Returns `{:font-family :font-size :syntax {:light :dark}}`, read from BareDOM's own tokens.
  The dark colours are the light ones with the preset's dark changes."
  [preset]
  (let [{:keys [light dark]} (theme/preset-tokens preset)
        colours (fn [tokens] (into {} (for [[k token] colour-tokens] [k (get tokens token)])))]
    {:font-family (get light theme/tk-font-family-mono)
     :font-size   (pixels (get light theme/tk-font-size-base))
     :syntax      {:light (colours light) :dark (colours (merge light dark))}}))

(defn- wrapped
  "The printed `items` on lines of at most `width` characters.
  The first line starts with `first-lead` and the others with `lead`."
  [first-lead lead width items]
  (reduce (fn [lines w]
            (let [line (peek lines)]
              (if (<= (+ (count line) 1 (count w)) width)
                (conj (pop lines) (str line " " w))
                (conj lines (str lead " " w)))))
          [first-lead] (map pr-str items)))

(defn- colour-lines
  "The lines of the `:syntax` map `syntax`, aligned, without their comment marks."
  [syntax]
  (let [light-open ":syntax {:light {"
        dark-open  "         :dark  {"
        width      (apply max (map (comp count str first) colour-tokens))
        indent     (apply str (repeat (count light-open) " "))
        entry      (fn [k v] (str (.padEnd (str k) width) " " (pr-str v)))
        block      (fn [open colours close]
                     (let [[e & more] (for [[k _] colour-tokens] (entry k (get colours k)))
                           lines      (into [(str open e)] (map #(str indent %)) more)]
                       (conj (pop lines) (str (peek lines) close))))]
    (concat (block light-open (:light syntax) "}")
            (block dark-open (:dark syntax) "}}"))))

(defn- skip-lines
  "The lines of the settings file that show the skipped folders, as comments.
  The folders skipped always are named in the text, and the setting is shown empty, since
  the folders it names are added to them."
  []
  (concat
   [" ;; The folders whose files the file list never shows. These are skipped always,"
    " ;; since tools generate what they hold:"]
   (wrapped " ;;" " ;;" 80 skip/always-skipped)
   [" ;; Name more under :skip. A name or path matches wherever it is in the project,"
    " ;; such as \"out\" or \"resources/public/js\". One that starts with ./ matches only"
    " ;; at the root, such as \"./out\". Every other file is shown, hidden ones and those"
    " ;; git ignores too."
    (str " ;; :files {:skip " (pr-str (:skip p/default-files)) "}")]))

(def ^:private assistant-keys
  "The settings of the assistant, in the order the settings file shows them."
  [:model :key-env :effort :talk-limit :cache-ttl :never-send :prices])

(defn- assistant-lines
  "The lines of the settings file that show the assistant's default settings, as comments."
  []
  (let [width (apply max (map #(count (str %)) assistant-keys))
        entry (fn [k] (str (.padEnd (str k) width) " " (pr-str (get p/default-assistant k))))
        [e & more] (map entry assistant-keys)]
    (concat
     [" ;; The assistant, for explorations, specs and code. It reads your API key from"
      " ;; the environment variable that :key-env names, never from this file. :effort is"
      " ;; low, medium, high, xhigh or max. :talk-limit is how many input tokens the chat may"
      " ;; send before its oldest turns are left out. :cache-ttl is \"5m\" or \"1h\". The"
      " ;; files in :never-send are never sent to the model: each is a pattern matched against"
      " ;; a file's name, where * stands for any characters. :prices are dollars per million"
      " ;; tokens, by model, for the cost line. Prices you set are added to these."
      (str " ;; :assistant {" e)]
     (map #(str " ;;             " %) (butlast more))
     [(str " ;;             " (last more) "}")])))

(defn default-text
  "The text of a new settings file for the preset named `preset`.
  Without `preset`, it is BareDOM's default preset. Only `:preset` is set. Every other
  setting is a comment with the preset's value, since a set colour or font stays when the
  preset changes. The settings of the file list and of the assistant follow, as comments
  with their defaults."
  ([] (default-text theme/default-preset))
  ([preset]
   (let [{:keys [font-family font-size syntax]} (preset-values preset)]
     (str/join
      "\n"
      (concat
       [";; BareEdit settings, for every project."
        ";; Save to apply. A wrong value is ignored and named in a warning."
        ";;"
        (str ";; The lines below that start with ;; show the values of the preset " (pr-str preset) ".")
        ";; Remove the ;; to change one. A colour you set stays when you change"
        ";; the preset, so set only the ones you want to differ."
        "{:theme"]
       (wrapped " {;; One of:" "  ;;        " 72 (sort theme/allowed-presets))
       [(str "  :preset " (pr-str preset))
        ""
        (str "  ;; The size of the interface, in pixels, from " (:min p/ui-font-sizes)
             " to " (:max p/ui-font-sizes) ". Without it, the")
        (str "  ;; browser's default, normally " browser-px ". Code keeps its own :font-size.")
        (str "  ;; :ui-font-size " browser-px)
        ""
        (str "  ;; The column of the guide line in the editor, from " (:min p/ruler-columns)
             " to " (:max p/ruler-columns) ", or false for none.")
        (str "  ;; :ruler " (:default p/ruler-columns))
        ""
        "  ;; The font of the editor and the results."
        (str "  ;; :font-family " (pr-str font-family))]
       (when font-size [(str "  ;; :font-size   " font-size)])
       [""
        "  ;; The colours of code, for light and dark mode."]
       (map #(str "  ;; " %) (colour-lines syntax))
       ["  }"
        ""]
       (skip-lines)
       [""]
       (assistant-lines)
       ["}"
        ""])))))
