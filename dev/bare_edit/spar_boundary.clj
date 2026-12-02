(ns bare-edit.spar-boundary
  "Checks the boundary between BareSpar and the editor: what BareSpar's files require.
  Every source and test file under `spar/` may require namespaces under `bare-edit.spar`
  and any library, such as `clojure.string`. A require of another `bare-edit.*` namespace
  is a crossing. The crossings still allowed are data, in `spar/crossings.edn`, as
  `{path #{namespace}}`. The check fails on a crossing that the list does not allow, and
  on one that it allows but the file no longer has, so the list can only get shorter.
  Only the `ns` form is read, with each reader conditional branch of a `.cljc` file, so a
  namespace loaded at run time, such as with `requiring-resolve`, is not seen."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [edamame.core :as e]))

(def allowed-file
  "Where the crossings still allowed are listed."
  "spar/crossings.edn")

(defn- ns-form
  "The first form of the source `text`, read for the platform `feature`, `:clj` or `:cljs`."
  [text feature]
  (e/parse-next (e/reader text)
                (e/normalize-opts {:all true :read-cond :allow :features #{feature} :auto-resolve name})))

(defn- libs
  "The namespaces that the entry `spec` of a require clause names.
  An entry is a namespace, `[ns :as alias]` and the like, or a prefix list, written
  `(prefix ns ...)` or `[prefix ns [ns :as alias] ...]`, whose namespaces are the prefix,
  a dot and each name. A string, such as a JavaScript module, names none, and so does a
  flag such as `:reload`. Any other entry throws, so a form the check cannot read fails
  it instead of passing unseen."
  [spec]
  (let [head (when (sequential? spec) (first spec))
        after (when (sequential? spec) (second spec))
        prefix-list? (and (symbol? head) (or (seq? spec) (symbol? after) (vector? after)))]
    (cond
      (symbol? spec)                         [spec]
      (or (string? spec) (keyword? spec))    []
      (and (vector? spec) (string? head))    []
      prefix-list?                           (for [sub (rest spec), n (libs sub)] (symbol (str head "." n)))
      (and (vector? spec) (symbol? head))    [head]
      :else (throw (ex-info (str "Cannot read the require " (pr-str spec)) {:spec spec})))))

(defn requires
  "The namespaces that the `ns` form of the source `text` requires, read for `feature`.
  It reads the `:require`, `:require-macros` and `:use` clauses, see [[libs]]."
  [text feature]
  (set (for [clause (rest (ns-form text feature))
             :when (and (seq? clause) (#{:require :require-macros :use} (first clause)))
             spec (rest clause)
             n (libs spec)]
         n)))

(defn features
  "The platforms the file `path` is read for: both for `.cljc`, else its own."
  [path]
  (cond (str/ends-with? path ".cljc") [:clj :cljs]
        (str/ends-with? path ".cljs") [:cljs]
        :else [:clj]))

(defn crossing?
  "Whether the namespace `n` is the editor's: under `bare-edit`, but not under `bare-edit.spar`."
  [n]
  (let [s (str n)]
    (and (str/starts-with? s "bare-edit.") (not (str/starts-with? s "bare-edit.spar.")))))

(defn crossings
  "The crossings of the file `path` with the source `text`, as a set of namespaces.
  A require it cannot read throws, with `path` in its message."
  [path text]
  (try
    (set (filter crossing? (mapcat #(requires text %) (features path))))
    (catch clojure.lang.ExceptionInfo e
      (throw (ex-info (str path ": " (ex-message e)) (ex-data e))))))

(defn problems
  "What breaks the boundary, from the crossings `found` and those `allowed`.
  Both are `{path #{namespace}}`. Each problem is `{:problem :path :ns}`: `:new` for a
  crossing that `allowed` does not hold, and `:gone` for one it holds that `found` does
  not, sorted by path and namespace."
  [found allowed]
  (sort-by (juxt :path (comp str :ns) :problem)
           (concat (for [[path nss] found, n nss :when (not (contains? (get allowed path) n))]
                     {:problem :new :path path :ns n})
                   (for [[path nss] allowed, n nss :when (not (contains? (get found path) n))]
                     {:problem :gone :path path :ns n}))))

(defn problem-text
  "The sentence for the problem `problem`, see [[problems]]."
  [{:keys [problem path ns]}]
  (case problem
    :new  (str path " requires " ns ", which " allowed-file " does not allow. "
               "BareSpar may require only bare-edit.spar namespaces and libraries.")
    :gone (str path " no longer requires " ns ". Remove it from " allowed-file ".")))

(defn found-in
  "The crossings of every source and test file under the folder `root`, as `{path #{namespace}}`."
  [root]
  (into (sorted-map)
        (for [f (sort (map str (fs/glob root "**.{clj,cljs,cljc}")))
              :let [c (crossings f (slurp f))]
              :when (seq c)]
          [f c])))

(defn -main
  "Checks every file under `spar/` against [[allowed-file]].
  Prints each problem and exits with status 1 when there are any, so CI can run it. A
  require it cannot read is a problem too, see [[crossings]]."
  [& _]
  (try
    (let [broken (problems (found-in "spar") (edn/read-string (slurp allowed-file)))]
      (run! (comp println problem-text) broken)
      (if (seq broken)
        (System/exit 1)
        (println "BareSpar keeps the boundary.")))
    (catch clojure.lang.ExceptionInfo e
      (println (str (ex-message e) ". The check reads a namespace, [ns :as alias] and the like, "
                    "and prefix lists, so write the require as one of those."))
      (System/exit 1))))
