(ns bare-edit.spar.index
  "A static reading of the project's Clojure and ClojureScript code, as values.
  Each file is read with edamame, with no REPL, so it works for code that does not compile
  yet. It is a reading, not an analysis: a call made through `apply`, a function held in a
  map, or code a macro writes is not seen, a local with the name of a var of its file is
  taken for that var, and a form is known by its lines."
  (:require [clojure.string :as str]
            [edamame.core :as edamame]))

(defn- parse-options
  "The options the file `path` is read with, taking the reader conditionals of its platform."
  [path]
  {:all true
   :read-cond :allow
   :features (if (str/ends-with? (str path) ".cljs") #{:cljs} #{:clj})
   :auto-resolve (fn [a] (if (= :current a) 'current a))
   :readers (fn [_tag] identity)})

(def ^:private def-forms
  "The forms whose second element is the name of what they define, `deftest` among them."
  '#{def defn defn- defmacro defmulti defonce defprotocol defrecord deftype definterface deftest})

(def ^:private named-forms
  "The forms whose second element names a var, those of [[def-forms]] and `defmethod`.
  A `defmethod` defines no var, but adds a method to the one it names."
  (conj def-forms 'defmethod))

(defn- defined-name
  "The name that the top-level form `form` defines, or adds a method to, or `nil`."
  [form]
  (when (and (seq? form) (named-forms (first form)) (symbol? (second form)))
    (second form)))

(defn clojure-file?
  "Whether the project path `path` is a Clojure or ClojureScript source file."
  [path]
  (boolean (re-find #"\.clj[cs]?$" (str path))))

(defn- requires
  "The `:aliases` and `:refers` of the `ns` form `ns-form`, as maps of symbols to namespaces.
  A prefix list is left out."
  [ns-form]
  (reduce (fn [acc spec]
            (if (and (vector? spec) (symbol? (first spec)))
              (let [target (first spec)
                    {as :as refer :refer} (apply hash-map (rest spec))]
                (cond-> acc
                  (symbol? as)      (assoc-in [:aliases as] target)
                  (sequential? refer) (update :refers merge (zipmap refer (repeat target)))))
              acc))
          {:aliases {} :refers {}}
          (mapcat rest (filter #(and (seq? %) (#{:require :require-macros} (first %)))
                               (rest ns-form)))))

(defn- arglists
  "The arglists of the `defn` or `defmacro` body `body`, the forms after its name."
  [body]
  (let [body (drop-while #(or (string? %) (map? %)) body)]
    (if (vector? (first body))
      [(first body)]
      (vec (keep #(when (and (seq? %) (vector? (first %))) (first %)) body)))))

(defn- definition
  "What the top-level form `form` defines, `{:name :arglists :doc :private :line :lines :test}`.
  It is `nil` for a form that defines nothing."
  [form]
  (when (and (defined-name form) (def-forms (first form)))
    (let [[op nm & body] form
          doc (when (string? (first body)) (first body))
          doc (if (and (= 'def op) (= 1 (count body))) nil doc)]
      (cond-> {:name     (str nm)
               :private  (boolean (or (= 'defn- op) (:private (meta nm))))
               :line     (:row (meta form))
               :lines    [(:row (meta form)) (:end-row (meta form))]}
        doc                              (assoc :doc doc)
        (= 'deftest op)                  (assoc :test true)
        (#{'defn 'defn- 'defmacro} op)   (assoc :arglists (mapv str (arglists body)))))))

(defn- used-vars
  "The vars that the form `form` names, as `[ns name]` pairs.
  It leaves out the var that the form defines or adds a method to.
  A qualified name is resolved by `aliases`. A plain name is resolved by `refers`, else
  it is a var of the namespace `own-ns` when it is among the names `own`."
  [form {:keys [aliases refers own-ns own]}]
  (let [defined (defined-name form)]
    (cond->> (->> (tree-seq coll? seq form)
                  (filter symbol?)
                  (keep (fn [sym]
                          (if-let [n (some-> (namespace sym) symbol)]
                            [(get aliases n n) (name sym)]
                            (if-let [target (get refers sym)]
                              [target (name sym)]
                              (when (and own-ns (own sym)) [own-ns (name sym)])))))
                  distinct)
      defined (remove #{[own-ns (name defined)]}))))

(defn reading
  "The reading of the source `text` of the file `path`, `{:path :ns :aliases :refers :defs :uses}`.
  Each use is a var of another namespace, or of the file's own namespace that a form other
  than its own `def` or `defmethod` names, `{:ns :name :form}`, with `:form` the `[from to]`
  lines of its top-level form. A file that cannot be read has `:problem`, and no defs."
  [path text]
  (try
    (let [forms (edamame/parse-string-all (str text) (parse-options path))
          ns-form (first (filter #(and (seq? %) (= 'ns (first %))) forms))
          ns-name (some-> ns-form second)
          req (if ns-form (requires ns-form) {:aliases {} :refers {}})
          defs (vec (keep definition forms))
          names (assoc req :own-ns ns-name :own (set (map (comp symbol :name) defs)))]
      {:path    path
       :ns      (some-> ns-name str)
       :aliases (into {} (map (fn [[k v]] [(str k) (str v)])) (:aliases req))
       :refers  (into {} (map (fn [[k v]] [(str k) (str v)])) (:refers req))
       :defs    defs
       :uses    (vec (for [form forms
                             :when (not= form ns-form)
                             :let [{:keys [row end-row]} (meta form)]
                             :when row
                             [target nm] (used-vars form names)]
                         {:ns (str target) :name nm :form [row end-row]}))})
    (catch Exception e
      {:path path :ns nil :defs [] :uses [] :problem (ex-message e)})))

(defn new-cache
  "A new, empty cache of readings, by path, each with the hash of the text it read."
  []
  (atom {}))

(defn read-project
  "The readings of the Clojure files among `paths`, read by `read-text`, as a vector.
  `cache`, see [[new-cache]], keeps each reading with the hash of its text, so a file
  whose text is the same as when it was read last is not read again."
  [cache paths read-text]
  (vec (for [path paths
             :when (clojure-file? path)
             :let [text (read-text path)]
             :when text
             :let [h (hash text)
                   [kept-hash kept] (get @cache path)]]
         (if (= h kept-hash)
           kept
           (let [r (reading path text)]
             (swap! cache assoc path [h r])
             r)))))

(defn used-in
  "The reading `file`, with only what the top-level forms on the lines `lines`, `[from to]`, use."
  [file lines]
  (let [[a b] lines]
    (update file :uses (fn [uses] (filterv (fn [{[f t] :form}] (and (<= f b) (<= a t))) uses)))))

(defn signatures
  "The definitions that the file `file` uses from the other files of `project`, by namespace.
  `file` and each of `project` are readings, see [[reading]]. Returns a vector of
  `{:ns :defs}`, in namespace order, each def `{:name :arglists :doc}`, private ones
  left out."
  [file project]
  (let [by-ns (into {} (for [r project :when (:ns r)] [(:ns r) r]))
        wanted (group-by :ns (remove #(= (:ns file) (:ns %)) (:uses file)))]
    (vec (for [[ns uses] (sort-by key wanted)
               :let [r (by-ns ns)]
               :when r
               :let [names (set (map :name uses))
                     defs (filter #(and (names (:name %)) (not (:private %))) (:defs r))]
               :when (seq defs)]
           {:ns ns :defs (mapv #(select-keys % [:name :arglists :doc]) defs)}))))

(defn defined-at
  "The name of the var that the reading `file` defines on the lines `lines`, or `nil`.
  `lines` is `[from to]`. It is the first definition whose form overlaps them."
  [file lines]
  (let [[a b] lines]
    (:name (first (filter (fn [{[f t] :lines}] (and f (<= f b) (<= a t))) (:defs file))))))

(defn callers
  "The places in `project` that use the var `nm` of the namespace `ns`, as `{:path :form}`.
  `project` is a list of readings. `:form` is the `[from to]` lines of the top-level form
  that uses it, in path and line order."
  [project ns nm]
  (vec (sort-by (juxt :path :form)
                (distinct (for [r project
                                u (:uses r)
                                :when (and (= ns (:ns u)) (= nm (:name u)))]
                            {:path (:path r) :form (:form u)})))))

(defn callers-text
  "The callers `found`, see [[callers]], as text for a prompt, at most `limit` of them.
  Each is its path and lines, then the code of its form, which `read-text` gives from the
  file. When there are more, a last line says how many are left out."
  [found read-text limit]
  (let [shown (take limit found)
        more (- (count found) (count shown))]
    (str/join "\n\n"
              (concat (for [{:keys [path] [a b] :form} shown]
                        (str path " lines " a "-" b ":\n"
                             (str/join "\n" (->> (str/split-lines (or (read-text path) ""))
                                                 (drop (dec a))
                                                 (take (inc (- b a)))))))
                      (when (pos? more) [(str "And " more " more.")])))))

(defn scratch-ns
  "The scratch namespace an experiment about the file read as `file` runs in, as `{:ns :form}`.
  Its name ends in `suffix`, unless that is `nil`. Its `ns` form, as text, refers the file's
  public vars and repeats its aliases and refers, so a form reads there as it would in the file."
  [file suffix]
  (let [ns (:ns file)
        scratch (cond-> (str "bareedit.scratch." ns) suffix (str "." suffix))
        publics (sort (keep #(when-not (:private %) (symbol (:name %))) (:defs file)))
        by-target (group-by val (:refers file))]
    {:ns   scratch
     :form (pr-str (list 'ns (symbol scratch)
                         (apply list :require
                                (concat [[(symbol ns) :refer (vec publics)]]
                                        (for [[alias target] (sort (:aliases file))]
                                          [(symbol target) :as (symbol alias)])
                                        (for [[target refers] (sort by-target)]
                                          [(symbol target) :refer (vec (sort (map (comp symbol key) refers)))])))))}))

(defn- def-line
  "The definition `d`, `{:name :arglists}`, as its name and arglists on one line, such as `f [x]`."
  [{:keys [name arglists]}]
  (str name (when (seq arglists) (str " " (str/join " " arglists)))))

(defn signatures-text
  "The signatures `sigs`, see [[signatures]], as text for a prompt."
  [sigs]
  (str/join "\n\n"
            (for [{:keys [ns defs]} sigs
                  {:keys [doc] :as d} defs]
              (str ns "/" (def-line d)
                   (when doc (str "\n  " (str/replace (str/trim doc) #"\n\s*" "\n  ")))))))

(defn outline
  "The outline of `project`, a list of readings, by namespace, in namespace order.
  Each is `{:ns :defs :tests}`: its public definitions, each `{:name :arglists :doc}` with
  the first line of the docstring, and the names of its tests."
  [project]
  (vec (for [r (sort-by :ns (filter :ns project))
             :let [{tests true defs false} (group-by (comp boolean :test) (remove :private (:defs r)))]
             :when (or (seq tests) (seq defs))]
         {:ns    (:ns r)
          :defs  (mapv #(cond-> (select-keys % [:name :arglists])
                          (:doc %) (assoc :doc (first (str/split-lines (str/trim (:doc %))))))
                       defs)
          :tests (mapv :name tests)})))

(defn outline-text
  "The outline `outline`, see [[outline]], as text for a prompt."
  [outline]
  (str/join "\n\n"
            (for [{:keys [ns defs tests]} outline]
              (str/join "\n"
                        (concat [ns]
                                (for [{:keys [doc] :as d} defs]
                                  (str "  " (def-line d) (when doc (str ": " doc))))
                                (when (seq tests) [(str "  tests: " (str/join ", " tests))]))))))
