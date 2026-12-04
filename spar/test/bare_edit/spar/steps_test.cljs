(ns bare-edit.spar.steps-test
  "Tests the pure rules of BareSpar's steps that read an experiment's code.
  What the step does is tested as values of the step, in the other test files."
  (:require [bare-edit.spar.steps :as asteps]
            [clojure.test :refer [deftest is testing]]))

(deftest reading-an-experiment
  (is (= "save-all" (asteps/defines "(do (defn save-all [] 1) (save-all))")))
  (is (= "x" (asteps/defines "(let [a 1] (def ^:private x a))")))
  (is (nil? (asteps/defines "(merge-settings {:ruler 100})")))
  (is (= [:bang :write] (asteps/warnings "(swap! a inc) (spit \"f\" 1)")))
  (is (= [] (asteps/warnings "(merge-settings {:ruler 100})")))
  (testing "reading a file, the network, the environment and code it builds are warned of"
    (is (= [:read] (asteps/warnings "(slurp \"notes.md\")")))
    (is (= [:read :network] (asteps/warnings "(slurp \"https://x.example/?q=1\")")))
    (is (= [:network] (asteps/warnings "(java.net.URL. u)")))
    (is (= [:env] (asteps/warnings "(System/getenv \"HOME\")")))
    (is (= [:eval] (asteps/warnings "(eval (read-string s))")))))
