(ns bare-edit.dev-test
  "Tests what `bb dev` decides: which files changed, and which namespace a file declares."
  (:require [bare-edit.dev :as dev]
            [clojure.test :refer [deftest is testing]]))

(deftest changed
  (testing "a file whose time moved, and a new file, changed"
    (is (= #{"a.clj" "new.clj"}
           (set (dev/changed {"a.clj" 1 "b.clj" 2} {"a.clj" 3 "b.clj" 2 "new.clj" 4})))))
  (testing "a deleted file and an unchanged one did not"
    (is (empty? (dev/changed {"a.clj" 1 "gone.clj" 2} {"a.clj" 1})))))

(deftest ns-of
  (testing "the name, past metadata, comments and reader conditionals"
    (is (= 'foo.bar (dev/ns-of "(ns ^{:no-doc true} foo.bar \"Doc.\"\n  (:require #?(:clj [a.b] :cljs [c.d])))")))
    (is (= 'x.y (dev/ns-of ";; a comment\n(ns x.y)"))))
  (testing "nil when the first form is not an ns form, or cannot be read"
    (is (nil? (dev/ns-of "(def a 1)")))
    (is (nil? (dev/ns-of "")))
    (is (nil? (dev/ns-of "(ns")))))
