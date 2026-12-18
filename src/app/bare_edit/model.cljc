(ns bare-edit.model
  "Pure functions over plain values for the editor's files.
  They build the file tree, rank the file palette, check new paths, decide what a change on
  disk means, and find the source files the REPL names."
  (:require [clojure.string :as str]))

(defn- name-pieces
  "The runs of digits and the runs of other characters in the name `nm`, in order."
  [nm]
  (re-seq #"\d+|\D+" nm))

(defn- piece-key
  "What the name piece `s` sorts by: `[number text]`.
  `number` is `[length digits]` for a run of digits, without leading zeros, else `nil`.
  `text` is the piece in lower case."
  [s]
  [(when (re-matches #"\d+" s)
     (let [d (str/replace s #"^0+(?=\d)" "")] [(count d) d]))
   (str/lower-case s)])

(defn- name-key
  "What the file name `nm` sorts by in [[name-order]], as `[piece-keys nm]`."
  [nm]
  [(mapv piece-key (name-pieces nm)) nm])

(defn- compare-piece-keys
  "Compares the piece keys `[na ta]` and `[nb tb]`.
  By the numbers `na` and `nb` when both have one, else by the texts `ta` and `tb`."
  [[na ta] [nb tb]]
  (if (and na nb) (compare na nb) (compare ta tb)))

(defn- compare-name-keys
  "Compares the name keys `[pa a]` and `[pb b]`.
  By the piece keys `pa` and `pb` first, then by the names `a` and `b`."
  [[pa a] [pb b]]
  (let [c (or (first (remove zero? (map compare-piece-keys pa pb)))
              (compare (count pa) (count pb)))]
    (if (zero? c) (compare a b) c)))

(defn name-order
  "Compares the file names `a` and `b` in the order the file tree shows them.
  Case is ignored and runs of digits compare as numbers, so `file2` comes before `file10`."
  [a b]
  (compare-name-keys (name-key a) (name-key b)))

(defn- sort-names
  "The items `xs` sorted in [[name-order]] of their names, which `f` gives."
  [f xs]
  (->> xs
       (map (fn [x] [(name-key (f x)) x]))
       (sort-by first compare-name-keys)
       (map second)))

(defn tree-items
  "The `x-tree` items for `paths`, a list of project-relative file paths.
  In each folder, folders come before files, each in [[name-order]]. Each item's id is its path."
  [paths]
  (letfn [(insert [node [part & more]]
            (if more
              (update-in node [part :children] insert more)
              (assoc-in node [part :file?] true)))
          (items [prefix node]
            (let [{folders false files true} (update-vals (group-by (comp boolean :file? val) node)
                                                          #(sort-names key %))]
              (vec (concat
                    (for [[nm {:keys [children]}] folders
                          :let [id (str prefix nm)]]
                      {:id id :label nm :children (items (str id "/") children)})
                    (for [[nm _] files]
                      {:id (str prefix nm) :label nm})))))]
    (items "" (reduce #(insert %1 (str/split %2 #"/")) {} paths))))

(defn disk-action
  "What to do with an open buffer whose file on disk now has the version `version`.
  `unsaved?` says whether the buffer has unsaved changes, and `known-version` is the version
  it last read or saved. Returns `:none`, `:reload`, `:ask`, `:close` or `:mark-deleted`."
  [unsaved? known-version version]
  (cond (= version known-version) :none
        (= version :absent)       (if unsaved? :mark-deleted :close)
        unsaved?                  :ask
        :else                     :reload))

(defn- converted
  "The query word `w` with `.` as `/` and `-` as `_`, so a namespace name finds its file."
  [w]
  (-> w (str/replace "." "/") (str/replace "-" "_")))

(defn- base-name
  "The file name of `path` without its extension, in lower case."
  [path]
  (let [f (str/lower-case (last (str/split path #"/")))
        i (str/last-index-of f ".")]
    (if (and i (pos? i)) (subs f 0 i) f)))

(defn- word-forms
  "The forms of the query word `word` that a file name is matched against.
  They are the word as typed, converted, and as the last part of a namespace name."
  [word]
  (let [c (converted word)]
    [word c (last (str/split c #"/"))]))

(defn- tier
  "How well `path` matches `forms`, the [[word-forms]] of the query's last word, from 1 to 4.
  1 is an equal base name, 2 a start, 3 a part of it, and 4 a match elsewhere in the path."
  [path forms]
  (let [b (base-name path)]
    (cond (some #(= b %) forms)                1
          (some #(str/starts-with? b %) forms) 2
          (some #(str/includes? b %) forms)    3
          :else                                4)))

(defn rank-paths
  "The best `limit` paths in `paths` for the file palette's `query`, best first.
  Every word of the query must appear in the path, as typed or converted, see [[word-forms]].
  An empty query lists the shortest paths."
  [paths query limit]
  (let [words  (remove str/blank? (str/split (str/lower-case (str/trim (or query ""))) #"\s+"))
        word-pairs (mapv (fn [w] [w (converted w)]) words)
        match?     (fn [lp] (every? (fn [[w c]] (or (str/includes? lp w) (str/includes? lp c))) word-pairs))
        forms      (some-> (last words) word-forms)
        score      (fn [p] [(if forms (tier p forms) 0) (count p)])]
    ;; the paths sort by score; names are compared only among equal scores, and only in the
    ;; groups that reach the first `limit`
    (->> paths
         (keep (fn [p] (when (match? (str/lower-case p)) [(score p) p])))
         (sort-by first)
         (partition-by first)
         (mapcat #(sort-names identity (map second %)))
         (into [] (take limit)))))

(defn place-problem
  "Why `path` cannot name a file or folder in the project, as a sentence, or `nil` when it can.
  The project folder itself is not in the project."
  [path]
  (let [p (str/trim (or path ""))]
    (cond (str/blank? p)                                     "Enter a path."
          (or (str/starts-with? p "/") (re-find #"^[A-Za-z]:" p)
              (some #{".."} (str/split p #"/"))
              (every? #{"" "."} (str/split p #"/")))         "Use a path inside the project.")))

(defn path-problem
  "Why `path` cannot be a new file in the project, as a sentence, or `nil` when it can."
  [path]
  (or (place-problem path)
      (when (re-find #"(^|/)\.?$" (str/trim path)) "Add a file name.")))

(defn normalize-path
  "The path `path` without spaces around it, empty parts and `.` parts.
  So `./src//a.clj` is `src/a.clj`."
  [path]
  (str/join "/" (remove #{"" "."} (str/split (str/trim path) #"/"))))

(defn under?
  "Whether `path` is `place` or lies in the folder `place`."
  [place path]
  (or (= place path) (str/starts-with? path (str place "/"))))

(defn files-text
  "The count `n` of files in words, such as `1 file` or `3 files`."
  [n]
  (str n (if (= 1 n) " file" " files")))

(defn deletion
  "What deleting `place`, a normalized path, would remove from the project with the files `paths`.
  Returns `{:deletion/path :deletion/kind :deletion/files}`. The kind is `:file`, `:folder`
  with the files under it, or `:unlisted` when no file in `paths` is at or under `place`,
  as for an empty folder."
  [place paths]
  (let [files (filterv #(under? place %) paths)]
    {:deletion/path  place
     :deletion/kind  (cond (= [place] files) :file
                           (seq files)       :folder
                           :else             :unlisted)
     :deletion/files files}))

(defn folder-of
  "The folder of `path` with a trailing `/`, or `\"\"` for a file at the top or no path."
  [path]
  (if-let [i (some-> path (str/last-index-of "/"))]
    (subs path 0 (inc i))
    ""))

(defn settings?
  "Whether `path` names the settings file, which is not in the project."
  [path]
  (= :settings path))

(defn file-name
  "The last segment of `path`, the file's name, `config.edn` for the settings file."
  [path]
  (if (settings? path)
    "config.edn"
    (last (str/split path #"/"))))

(def languages
  "The editor's language for each file extension, without the dot.
  Any other file is plain text."
  {"clj" :clojure "cljs" :clojure "cljc" :clojure "edn" :clojure "bb" :clojure
   "md" :markdown "markdown" :markdown
   "html" :html "htm" :html
   "css" :css
   "json" :json
   "js" :javascript "mjs" :javascript "cjs" :javascript "jsx" :javascript})

(def language-names
  "The name the status bar shows for each language that has one."
  {:markdown "Markdown" :html "HTML" :css "CSS" :json "JSON" :javascript "JavaScript"})

(defn language-of
  "The editor's language for the file at `path`, such as `:clojure`, `:markdown` or `:text`."
  [path]
  (if (settings? path)
    :clojure
    (let [nm  (file-name path)
          dot (str/last-index-of nm ".")]
      (get languages (when (and dot (pos? dot)) (str/lower-case (subs nm (inc dot)))) :text))))

(defn ns-of
  "The namespace named by the `ns` form in the Clojure source `text`, or `nil`."
  [text]
  (second (re-find #"\(\s*ns\s+(?:\^\S+\s+)*([^\s()\[\]{}\"^;]+)" text)))

(defn form-head
  "The start of the code `code`, for a one-line heading: its first line, cut at `n` characters."
  [code n]
  (let [line (str/trim (first (str/split-lines (str code))))]
    (if (> (count line) n) (str (subs line 0 n) "…") line)))

(defn source-path
  "The plain path in `file`, where nREPL says a var is defined, or `file` as it is.
  A `file:` URL becomes its path, and a `jar:` URL the path inside the jar."
  [file]
  (cond (nil? file)                    nil
        (str/starts-with? file "file:") #?(:clj  (.getPath (java.net.URI. file))
                                           :cljs (js/decodeURIComponent (subs file 5)))
        (str/starts-with? file "jar:")  (or (second (str/split file #"!/" 2)) file)
        :else                           file))

(defn path-index
  "The project paths `paths` grouped by file name, the index [[definition]] looks in."
  [paths]
  (group-by file-name paths))

(defn definition
  "The project file that `file`, a plain path where a var is defined, names in `index`.
  `index` is the project's paths grouped by file name, see [[path-index]]. Returns
  `{:path path}`, `{:ambiguous paths}` when several fit, or `nil` when none does."
  [file index]
  (when (seq file)
    (let [paths    (get index (file-name file))
          exact    (some #{file} paths)
          absolute (str/starts-with? file "/")
          longest  (when absolute
                     (->> paths (filter #(str/ends-with? file (str "/" %))) (sort-by count) last))
          relative (when-not absolute (sort (filter #(str/ends-with? % (str "/" file)) paths)))]
      (cond exact                  {:path exact}
            longest                {:path longest}
            (= 1 (count relative)) {:path (first relative)}
            (seq relative)         {:ambiguous (vec relative)}))))

(def ^:private location
  "A source location in a stack trace or an error, `(file:line)` or `(file:line:column)`.
  The word before the parentheses, if any, is the code's namespace or class."
  #"(\S*?)\s?\(([^()\s:]+\.[A-Za-z]+):(\d+)(?::\d+)?\)")

(defn- owner-folder
  "The folder where the code of `owner`, the word before a location, lives, or `nil`."
  [owner]
  (let [all-but-last (fn [dotted] (butlast (str/split dotted #"\.")))]
    (cond (str/includes? owner "/")
          (let [ns (first (str/split owner #"/"))]
            (str/join "/" (map #(str/replace % "-" "_") (all-but-last ns))))
          (str/includes? owner ".")
          (let [class   (str/join "." (all-but-last owner))
                outer   (first (str/split class #"\$"))
                package (all-but-last outer)]
            (str/join "/" package)))))

(defn source-pieces
  "The text `text` cut into pieces at the source locations it names, in order.
  A piece is a string, or `{:text :file :line}` for a location, where `:file` is a project
  path or a path relative to a source folder."
  [text]
  (loop [rest-text (str text) pieces []]
    (if-let [[whole owner file line] (re-find location rest-text)]
      (let [i      (str/index-of rest-text whole)
            open   (+ i (str/index-of whole "("))
            close  (+ i (count whole))
            folder (when-not (str/includes? file "/") (owner-folder owner))]
        (recur (subs rest-text close)
               (conj pieces
                     (subs rest-text 0 (inc open))
                     {:text (subs rest-text (inc open) (dec close))
                      :file (if (seq folder) (str folder "/" file) file)
                      :line (parse-long line)}
                     ")")))
      (filterv #(not= "" %) (conj pieces rest-text)))))
