(ns bare-edit.spar.values-test
  "Tests BareSpar's step with plain values, without the editor.
  A step takes `{:spar :view :fx}` and returns the same shape, so a test gives it maps."
  (:require [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.session :as session]
            [bare-edit.spar.steps :as steps]
            [clojure.test :refer [deftest is testing]]))

(def ^:private view
  "A view of an editor with no open files, connected to the server."
  {:open {} :active nil :paths [] :connected? true :last-evaluation nil})

(defn- step
  "BareSpar's value and effects after `event`, from its value `spar`."
  [spar event]
  (select-keys (steps/step {:spar spar :view view :fx []} event) [:spar :fx]))

(deftest its-own-value
  (testing "settings that arrive are kept in BareSpar's value, with no effect"
    (is (= {:spar {:settings {:provider "a"}} :fx []} (step {} [:spar/settings {:provider "a"}]))))
  (testing "the draft is the pane's"
    (is (= "Hi" (get-in (step {} [:spar/draft "Hi"]) [:spar :pane :draft])))))

(deftest what-it-wants-of-the-editor
  (testing "a command with no session open is a toast that says so"
    (is (= [[:toast :info (assistants/nothing-open-text)]]
           (:fx (step {} [:spar/command {:id :spar/suggest-next-step :label "Suggest next step"}])))))
  (testing "showing the document of the session opens it"
    (let [spar {:session (session/start :exploration "docs/exploration.md" "# Exploration\n")}]
      (is (= [[:open "docs/exploration.md" nil]] (:fx (step spar [:spar/document])))))))
