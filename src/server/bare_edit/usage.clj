(ns bare-edit.usage
  "The summary of what the calls to a model spent, as `bareedit --usage` prints it.
  It reads the usage file next to the settings file, and prices the spends at the prices
  the settings give now."
  (:require [bare-edit.config :as config]
            [bare-edit.spar.spend :as spend]
            [bare-edit.spar.talk :as talk]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(defn read-spends
  "The spends in `text`, the usage file's text, as `{:spends :unreadable}`.
  `:unreadable` counts the lines that are not one EDN map."
  [text]
  (let [values (for [line (str/split-lines (or text ""))
                     :when (not (str/blank? line))]
                 (try (edn/read-string line) (catch Exception _ nil)))]
    {:spends     (filterv map? values)
     :unreadable (count (remove map? values))}))

(defn- dollars-text
  "The dollars `d` of a total, with `+` when `partial?` says some tokens had no price."
  [d partial?]
  (str (if d (format "$%.2f" (double d)) "-") (when partial? "+")))

(defn- share-text
  "The share `x`, from 0 to 1, as a whole percentage, or `-` for `nil`."
  [x]
  (if x (format "%d%%" (Math/round (* 100 (double x)))) "-"))

(def ^:private columns
  "The columns of the totals, each `[heading width value]`.
  `value` gives the column's text for a total."
  [["assistant"   12 #(name (:total/assistant %))]
   ["role"        15 #(name (:total/role %))]
   ["model"       24 #(str (:total/model %))]
   ["calls"        6 #(str (:total/calls %))]
   ["input"       12 #(format "%,d" (talk/input-tokens (:total/usage %)))]
   ["cached"       7 #(share-text (:total/cache-share %))]
   ["output"      10 #(format "%,d" (get-in % [:total/usage :output] 0))]
   ["cost"        10 #(dollars-text (:total/dollars %) (:total/partial? %))]])

(defn- row
  "One line of the table, from `texts`, one for each of the [[columns]]."
  [texts]
  (str/trimr (str/join " " (map (fn [[_ width] t] (format (str "%-" width "s") t)) columns texts))))

(defn report
  "The text `bb usage` prints for the spends `spends` from the file `file`.
  `providers` are the provider entries by name, whose prices the spends are priced at, and
  `unreadable` is the count of lines that could not be read."
  [file providers spends unreadable]
  (if (empty? spends)
    (str "No calls are recorded in " file " yet.\n")
    (let [cost (spend/cost providers spends)]
      (str/join "\n"
                (concat
                 [(str (count spends) " calls recorded in " file)
                  ""
                  (row (map first columns))]
                 (for [t (spend/totals providers spends)]
                   (row (for [[_ _ value] columns] (value t))))
                 [""
                  (str "Total: " (dollars-text (:dollars cost) (:partial? cost))
                       ", at the prices in the settings now. A + means some tokens had no price.")
                  ""
                  "Pauses between talk calls of one assistant, approximate:"]
                 (for [g (spend/gaps spends)]
                   (str (format "  %-12s " (name (:gaps/assistant g)))
                        (str/join ", " (for [{:keys [kind words]} spend/gap-kinds]
                                         (str words " " (get g kind))))))
                 (when (pos? unreadable)
                   ["" (str unreadable " lines could not be read and are left out.")])
                 [""])))))

(defn -main
  "Prints what the calls to a model spent, from the usage file next to the settings file."
  [& _args]
  (let [file (config/usage-file config/default-file)
        {:keys [spends unreadable]} (read-spends (when (fs/exists? file) (slurp file)))
        providers (get-in (config/check (config/read-file config/default-file)) [:spar :providers])]
    (print (report file providers spends unreadable))
    (flush)))
