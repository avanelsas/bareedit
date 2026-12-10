(ns bare-edit.spar.index-test
  "Tests the static reading of a project's code, and the signatures a file uses."
  (:require [bare-edit.spar.context :as context]
            [bare-edit.spar.index :as index]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.seam :as seam]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private paths-src
  "A namespace that others use."
  "(ns app.paths\n  (:require [clojure.string :as str]))\n\n(defn inside?\n  \"Whether `rel` is inside `root`.\n  It compares whole segments.\"\n  [root rel]\n  (str/starts-with? rel root))\n\n(defn- helper [x] x)\n\n(defn join\n  ([a] a)\n  ([a b] (str a \"/\" b)))\n\n(def separator \"The separator.\" \"/\")\n")

(def ^:private files-src
  "A namespace that uses app.paths through an alias and a refer."
  "(ns app.files\n  (:require [app.paths :as paths :refer [join]]\n            [clojure.string :as str]))\n\n(defn save!\n  [root rel text]\n  (when (paths/inside? root rel)\n    (spit (join root rel) (str/trim text))))\n\n#?(:clj (defn host [] :jvm) :cljs (defn host [] :js))\n")

(deftest reading-a-file
  (let [r (index/reading "src/app/paths.clj" paths-src)]
    (is (= "app.paths" (:ns r)))
    (testing "each definition, with its arglists, docstring and privacy"
      (is (= {:name "inside?" :private false :line 4 :lines [4 8] :arglists ["[root rel]"]
              :doc "Whether `rel` is inside `root`.\n  It compares whole segments."}
             (first (:defs r))))
      (is (:private (second (:defs r))))
      (is (= ["[a]" "[a b]"] (:arglists (nth (:defs r) 2))))
      (is (= "The separator." (:doc (nth (:defs r) 3))))))
  (let [r (index/reading "src/app/files.cljc" files-src)]
    (testing "a var of another namespace is found through its alias and through a refer"
      (is (= #{{:ns "app.paths" :name "inside?" :form [5 8]}
               {:ns "app.paths" :name "join" :form [5 8]}
               {:ns "clojure.string" :name "trim" :form [5 8]}}
             (set (:uses r)))))
    (testing "a reader conditional is read in its Clojure branch"
      (is (some #(= "host" (:name %)) (:defs r)))))
  (testing "a ClojureScript file is read in its branch, with its tagged literals"
    (let [r (index/reading "src/app/view.cljs" "(ns app.view)\n(defn opts [] #js {:a 1})\n#?(:cljs (defn only-js []))")]
      (is (nil? (:problem r)))
      (is (= ["opts" "only-js"] (map :name (:defs r))))))
  (testing "a file that cannot be read says why, and defines nothing"
    (let [r (index/reading "src/bad.clj" "(defn broken [x")]
      (is (string? (:problem r)))
      (is (= [] (:defs r))))))

(deftest the-signatures-a-file-uses
  (let [project [(index/reading "src/app/paths.clj" paths-src)
                 (index/reading "src/app/files.cljc" files-src)]
        sigs (index/signatures (second project) project)]
    (testing "only the project's definitions the file uses, without private ones"
      (is (= [{:ns "app.paths"
               :defs [{:name "inside?" :arglists ["[root rel]"]
                       :doc "Whether `rel` is inside `root`.\n  It compares whole segments."}
                      {:name "join" :arglists ["[a]" "[a b]"]}]}]
             sigs)))
    (testing "as text, a qualified name and its arglists, with the docstring under it"
      (is (str/starts-with? (index/signatures-text sigs)
                            "app.paths/inside? [root rel]\n  Whether `rel` is inside `root`.\n  It compares whole segments.")))))

(deftest a-coding-call-gets-the-signatures
  (let [root (str (fs/create-temp-dir {:prefix "bareedit-index-"}))
        write (fn [rel text] (fs/create-dirs (fs/parent (fs/path root rel))) (spit (str (fs/path root rel)) text))]
    (write "src/app/paths.clj" paths-src)
    (write "src/app/files.cljc" files-src)
    (let [paths {:paths ["src/app/files.cljc" "src/app/paths.clj"] :cache (index/new-cache)}
          parts (context/fill {:read {:source "src/app/files.cljc" :files []}} :coding
                              (context/reader (seam/resolver root) {}) (:never-send sp/default-settings) paths [:signatures])]
      (is (str/includes? (:signatures parts) "app.paths/inside? [root rel]")))
    (testing "with a form asked about, only what the forms on its lines use"
      (let [ask (fn [lines text]
                  (:signatures (context/fill {:read {:source "src/app/files.cljc" :files []}
                                              :focus {:path "src/app/files.cljc" :name "" :lines lines :text text}}
                                             :coding (context/reader (seam/resolver root) {}) (:never-send sp/default-settings)
                                             {:paths ["src/app/files.cljc" "src/app/paths.clj"] :cache (index/new-cache)}
                                             [:signatures])))]
        (is (nil? (ask [10 10] "(defn host [] :jvm)")))
        (is (str/includes? (ask [5 8] "(defn save! ...)") "app.paths/inside? [root rel]"))
        (testing "a selection inside a form gets what that whole form uses"
          (is (str/includes? (ask [7 7] "(paths/inside? root rel)") "app.paths/join")))
        (testing "a place with no code gets what the whole file uses"
          (is (str/includes? (ask [3 3] "") "app.paths/inside? [root rel]")))))
    (testing "an unsaved buffer is read as it shows, so a new call shows up at once"
      (let [edited (str/replace paths-src "[root rel]" "[root rel opts]")
            parts (context/fill {:read {:source "src/app/files.cljc" :files []}} :coding
                                (context/reader (seam/resolver root) {"src/app/paths.clj" edited})
                                (:never-send sp/default-settings)
                                {:paths ["src/app/files.cljc" "src/app/paths.clj"] :cache (index/new-cache)}
                                [:signatures])]
        (is (str/includes? (:signatures parts) "app.paths/inside? [root rel opts]"))))))

(def ^:private calc-src
  "A namespace whose forms use each other."
  "(ns app.calc)\n(defn twice [x] (* 2 x))\n(defn fact [n] (if (< n 2) 1 (* n (fact (dec n)))))\n(defn four [] (twice 2))\n(defn eight [] (app.calc/twice 4))\n(defmulti area :shape)\n(defmethod area :square [s] (twice (:side s)))\n(defn countdown [n] (when (pos? n) (app.calc/countdown (dec n))))\n")

(deftest a-var-of-the-same-namespace
  (let [r (index/reading "src/app/calc.clj" calc-src)]
    (testing "is used by a plain name, by its qualified name and from a defmethod"
      (is (= [{:ns "app.calc" :name "twice" :form [4 4]}
              {:ns "app.calc" :name "twice" :form [5 5]}
              {:ns "app.calc" :name "twice" :form [7 7]}]
             (:uses r))))
    (testing "is not used by its own definition, a recursive call by either name included"
      (is (not-any? #{"fact" "area" "countdown"} (map :name (:uses r)))))
    (testing "has its callers"
      (is (= [{:path "src/app/calc.clj" :form [4 4]}
              {:path "src/app/calc.clj" :form [5 5]}
              {:path "src/app/calc.clj" :form [7 7]}]
             (index/callers [r] "app.calc" "twice"))))
    (testing "is left out of the signatures, which come from other files"
      (is (= [] (index/signatures r [r]))))))

(deftest a-form-is-known-by-its-lines
  (testing "a defmethod's uses are found, whatever its name means elsewhere"
    (let [r (index/reading "a.clj" "(ns a (:require [b :as b]))\n(defmulti area :shape)\n(defmethod area :circle\n  [c]\n  (b/pi-times (:r c)))\n")]
      (is (= [{:ns "b" :name "pi-times" :form [3 5]}] (:uses (index/used-in r [4 4])))))))

(deftest the-callers-of-a-var
  (let [project [(index/reading "src/app/paths.clj" paths-src)
                 (index/reading "src/app/files.cljc" files-src)]
        texts {"src/app/paths.clj" paths-src "src/app/files.cljc" files-src}]
    (testing "each form that uses it, with its file and lines"
      (is (= [{:path "src/app/files.cljc" :form [5 8]}] (index/callers project "app.paths" "inside?"))))
    (testing "as text, with the code of each form, and how many more there are"
      (let [text (index/callers-text [{:path "src/app/files.cljc" :form [5 8]} {:path "src/app/files.cljc" :form [5 8]}]
                                     texts 1)]
        (is (str/starts-with? text "src/app/files.cljc lines 5-8:\n(defn save!"))
        (is (str/ends-with? text "And 1 more."))))
    (testing "the var defined on a form's lines"
      (is (= "inside?" (index/defined-at (first project) [6 6]))))))

(deftest the-callers-come-only-when-wanted
  (let [root (str (fs/create-temp-dir {:prefix "bareedit-callers-"}))
        write (fn [rel text] (fs/create-dirs (fs/parent (fs/path root rel))) (spit (str (fs/path root rel)) text))
        _ (write "src/app/paths.clj" paths-src)
        _ (write "src/app/files.cljc" files-src)
        at-inside {:path "src/app/paths.clj" :name "inside?" :lines [4 8] :text "(defn inside? ...)"}
        fill (fn [wanted & [focus]]
               (context/fill {:read {:source "src/app/paths.clj" :files []}
                              :focus (or focus at-inside)}
                             :coding (context/reader (seam/resolver root) {}) (:never-send sp/default-settings)
                             {:paths ["src/app/files.cljc" "src/app/paths.clj"] :cache (index/new-cache)}
                             wanted))]
    (is (str/includes? (:callers (fill [:source :callers])) "src/app/files.cljc lines 5-8"))
    (is (not (contains? (fill [:source :signatures]) :callers)))
    (testing "with no code at the focus, there are none, and the part is there to leave out"
      (let [filled (fill [:source :callers] {:path "src/app/paths.clj" :name "" :lines [3 3] :text " "})]
        (is (contains? filled :callers))
        (is (nil? (:callers filled)))))))

(deftest the-scratch-namespace-of-a-file
  (testing "its name ends in the suffix, when there is one"
    (is (= "bareedit.scratch.app.files.experiment-3-abcde"
           (:ns (index/scratch-ns (index/reading "src/app/files.cljc" files-src) "experiment-3-abcde")))))
  (let [{:keys [ns form]} (index/scratch-ns (index/reading "src/app/files.cljc" files-src) nil)]
    (is (= "bareedit.scratch.app.files" ns))
    (testing "it refers the file's public vars, and repeats its aliases and refers"
      (is (= (str "(ns bareedit.scratch.app.files (:require [app.files :refer [host save!]] "
                  "[app.paths :as paths] [clojure.string :as str] [app.paths :refer [join]]))")
             form)))))

(deftest the-outline-of-a-project
  (let [project [(index/reading "src/app/a.clj"
                                "(ns app.a)\n(defn f\n  \"Does f.\n  More about f.\"\n  [x] x)\n(defn- hidden [] 1)\n(def limit 3)\n")
                 (index/reading "test/app/a_test.clj"
                                "(ns app.a-test (:require [clojure.test :refer [deftest is]]))\n(deftest f-works (is true))\n")
                 (index/reading "src/app/empty.clj" "(ns app.empty)\n")]
        o (index/outline project)]
    (testing "each namespace with its public vars, the first line of their docstrings, and its tests"
      (is (= [{:ns "app.a" :defs [{:name "f" :arglists ["[x]"] :doc "Does f."} {:name "limit"}] :tests []}
              {:ns "app.a-test" :defs [] :tests ["f-works"]}]
             o)))
    (testing "as text"
      (is (= "app.a\n  f [x]: Does f.\n  limit\n\napp.a-test\n  tests: f-works" (index/outline-text o))))))

