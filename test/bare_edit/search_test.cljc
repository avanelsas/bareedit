(ns bare-edit.search-test
  "Tests finding text, the same in Clojure and in ClojureScript."
  (:require [bare-edit.search :as search]
            [clojure.test :refer [deftest are is testing]]))

(defn- ranges
  "The places where the query `q`, see [[bare-edit.search/query?]], matches `line`."
  [q line]
  (search/line-ranges (:pattern (search/pattern q)) line))

(deftest queries
  (are [q line want] (= want (ranges q line))
    {:query/text "a"}                             "a A a"          [[0 1] [2 3] [4 5]]
    {:query/text "a" :query/match-case? true}     "a A a"          [[0 1] [4 5]]
    {:query/text "a.b"}                           "a.b axb"        [[0 3]]
    {:query/text "a.b" :query/regexp? true}       "a.b axb"        [[0 3] [4 7]]
    {:query/text "(+ 1"}                          "(+ 1 2)"        [[0 4]]
    {:query/text "map" :query/whole-word? true}   "map mapv (map"  [[0 3] [10 13]]
    {:query/text "x*" :query/regexp? true}        "axxb"           [[1 3]])
  (testing "a query with no text is blank"
    (is (search/blank? search/blank-query))
    (is (not (search/blank? {:query/text "a"}))))
  (testing "an empty query has no pattern, and a broken one has a problem"
    (is (nil? (search/pattern {:query/text ""})))
    (is (string? (:problem (search/pattern {:query/text "(" :query/regexp? true}))))))

(deftest searching-files
  (let [files [["src/a.clj" "(defn g [])"] ["src/b.clj" "(ns b)\n  (defn f [])\n"]]]
    (is (= {:matches [{:match/path "src/a.clj" :match/line 1 :match/excerpt "(defn g [])"}
                      {:match/path "src/b.clj" :match/line 2 :match/excerpt "(defn f [])"}]
            :more    false}
           (search/search {:query/text "defn"} files)))
    (testing "past the limit, the rest is left out"
      (is (= {:matches [{:match/path "src/a.clj" :match/line 1 :match/text "(defn g [])"}] :more true}
             (search/found (:pattern (search/pattern {:query/text "defn"})) files 1))))
    (testing "the search stops reading one match past the limit"
      (let [seen (atom [])
            lazy (map (fn [p] (swap! seen conj p) [p "x"]) '("a" "b" "c" "d"))]
        (search/found (:pattern (search/pattern {:query/text "x"})) lazy 1)
        (is (<= (count @seen) 2))))
    (testing "found keeps the whole line, and the reply gives an excerpt in its place"
      (let [q {:query/text "defn f"}]
        (is (= "  (defn f [])" (:match/text (first (:matches (search/found (:pattern (search/pattern q)) files 5))))))
        (is (= "(defn f [])" (:match/excerpt (first (:matches (search/search q files))))))))
    (is (= {:matches [] :more false} (search/search {:query/text ""} files)))
    (is (contains? (search/search {:query/text "[" :query/regexp? true} files) :problem))))
