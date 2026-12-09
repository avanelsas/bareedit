(ns bare-edit.spar.threads-test
  "Tests the threads of a coding session and their levels, as values."
  (:require [bare-edit.spar.threads :as threads]
            [clojure.test :refer [deftest is testing]]))

(deftest the-name-a-form-defines
  (is (= "save!" (threads/defined-name "(defn save!\n  [root rel]\n  ...)")))
  (is (= "helper" (threads/defined-name "(defn- helper [x] x)")))
  (is (= "kinds" (threads/defined-name "(def ^:private kinds {})")))
  (is (= "completed" (threads/defined-name "(defmulti completed (fn [r] r))")))
  (testing "a form that defines nothing names nothing"
    (is (nil? (threads/defined-name "(ns bare-edit.files)")))
    (is (nil? (threads/defined-name "(comment (save! 1))")))
    (is (nil? (threads/defined-name nil)))))

(deftest moving-a-level
  (is (= :data (threads/moved :direction :more)))
  (is (= :shape (threads/moved :code :less)))
  (testing "past either end there is no level"
    (is (nil? (threads/moved :code :more)))
    (is (nil? (threads/moved :direction :less)))))

(deftest what-a-thread-is-about
  (let [save {:path "src/files.clj" :name "save!" :from 100 :to 400}]
    (testing "the same var is the same thread, however the code around it moves"
      (is (threads/same? save (assoc save :from 140 :to 500)))
      (is (threads/same? save {:path "src/files.clj" :name "save!" :from 150 :to 160})))
    (testing "another var, or the same name in another file, is another thread"
      (is (not (threads/same? save (assoc save :name "load")))))
    (is (not (threads/same? save (assoc save :path "src/other.clj"))))
    (testing "a scope with no name is the same only when its range overlaps, in the same file"
      (is (threads/same? {:path "a.clj" :from 10 :to 20} {:path "a.clj" :from 15 :to 30}))
      (is (not (threads/same? {:path "a.clj" :from 10 :to 20} {:path "a.clj" :from 25 :to 30})))
      (is (not (threads/same? save (dissoc save :name)))))))

(deftest the-level-of-a-thread
  (let [a {:threads [{:thread/id 1} {:thread/id 2}]
           :levels  [{:level/thread 1 :level/to :data} {:level/thread 1 :level/to :shape}
                     {:level/thread 2 :level/to :data}]}]
    (is (= :shape (threads/level a 1)))
    (is (= :data (threads/level a 2)))
    (is (= :direction (threads/level a 3)))
    (is (= 2 (:thread/id (threads/current a))))
    (is (= :data (threads/current-level a)))
    (is (= :direction (threads/current-level {:threads [] :levels []})))))
