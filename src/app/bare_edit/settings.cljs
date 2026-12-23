(ns bare-edit.settings
  "The text of a new settings file, built from BareDOM's own presets.
  It names every setting with the value the preset gives it, as comments."
  (:require [bare-edit.protocol :as p]
            [bare-edit.spar.settings :as spar-settings]
            [baredom.components.x-theme.model :as theme]
            [clojure.string :as str]))

(def colour-tokens
  "Each syntax colour of the settings, paired with the theme token that holds it, in order."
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
  "The size in pixels of the CSS length `s` in `rem` or `px`, or `nil` for any other unit."
  [s]
  (when-let [[_ n unit] (re-matches #"([0-9.]+)(rem|px)" (str s))]
    (let [v (* (js/parseFloat n) (if (= unit "rem") browser-px 1))]
      (if (== v (js/Math.round v)) (js/Math.round v) v))))

(defn preset-values
  "The settings that the built-in preset named `preset` gives, as a settings map.
  Returns `{:font-family :editor-font-size :syntax {:light :dark}}`, read from BareDOM's own tokens."
  [preset]
  (let [{:keys [light dark]} (theme/preset-tokens preset)
        colours (fn [tokens] (into {} (for [[k token] colour-tokens] [k (get tokens token)])))]
    {:font-family      (get light theme/tk-font-family-mono)
     :editor-font-size (pixels (get light theme/tk-font-size-base))
     :syntax           {:light (colours light) :dark (colours (merge light dark))}}))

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

(defn- show-lines
  "The lines of the settings file that explain the folders git ignores to show, as comments."
  []
  [" ;; In a git repository, the file list leaves out what .gitignore ignores. Name an"
   " ;; ignored folder under :show to list its files anyway, such as \"drafts\", which"
   " ;; matches wherever it is, or \"./drafts\", which matches only at the root."
   (str " ;; :files {:show " (pr-str (:show p/default-files)) "}")])

(defn default-text
  "The text of a new settings file for the preset named `preset`, or BareDOM's default.
  Only `:preset` is set, and every other setting is a comment with its value."
  ([] (default-text theme/default-preset))
  ([preset]
   (let [{:keys [font-family editor-font-size syntax]} (preset-values preset)]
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
        (str "  ;; browser's default, normally " browser-px ". Code has its own sizes, below.")
        (str "  ;; :ui-font-size " browser-px)
        ""
        (str "  ;; The column of the guide line in the editor, from " (:min p/ruler-columns)
             " to " (:max p/ruler-columns) ", or false for none.")
        (str "  ;; :ruler " (:default p/ruler-columns))
        ""
        "  ;; The font of the editor and the results."
        (str "  ;; :font-family " (pr-str font-family))]
       (when editor-font-size
         [""
          "  ;; The font size of the editor, in pixels."
          (str "  ;; :editor-font-size " editor-font-size)
          ""
          "  ;; The font size of the results, in pixels. Without it, :editor-font-size."
          (str "  ;; :results-font-size " editor-font-size)])
       [""
        "  ;; The colours of code, for light and dark mode."]
       (map #(str "  ;; " %) (colour-lines syntax))
       ["  }"
        ""]
       (show-lines)
       [""]
       (spar-settings/lines)
       ["}"
        ""])))))
