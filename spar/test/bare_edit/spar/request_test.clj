(ns bare-edit.spar.request-test
  "Tests building the requests to the model from the recipes and the parts of a call."
  (:require [bare-edit.spar.anthropic :as anthropic]
            [bare-edit.spar.assistants :as assistants]
            [bare-edit.spar.blind-spots :as blind-spots]
            [bare-edit.spar.config :as spar-config]
            [bare-edit.spar.documents :as documents]
            [bare-edit.spar.lenses :as lenses]
            [bare-edit.spar.plan :as plan]
            [bare-edit.spar.principles :as principles]
            [bare-edit.spar.request :as request]
            [bare-edit.spar.stream :as stream]
            [bare-edit.spar.talk :as talk]
            [bare-edit.spar.threads :as threads]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private data
  "The recipes, schemas, wording and prompts from the resources."
  (request/load-data))

(defn- role-prompt
  "The system prompt `system` of a call at the stage `stage`, after its opening.
  It is `nil` when the prompt does not open with the principles."
  [stage system]
  (let [opening (principles/block stage)]
    (when (str/starts-with? system opening)
      (str/trim (subs system (count opening))))))

(def ^:private earlier
  "Two earlier turns of the talk, as they were sent and returned."
  [{:role :user :texts ["Hi"]}
   {:role :assistant :text "{}" :provider-data {:content [{:type "thinking" :thinking "" :signature "s"}
                                                         {:type "text" :text "{}"}]}}])

(def ^:private earlier-messages
  "The API messages of [[earlier]]."
  [{:role "user" :content [{:type "text" :text "Hi"}]}
   {:role "assistant" :content [{:type "thinking" :thinking "" :signature "s"} {:type "text" :text "{}"}]}])

(def ^:private entry
  "The default provider entry, as a call carries it."
  (get-in spar-config/defaults [:providers "anthropic"]))

(defn- build
  "The request for a call of `assistant` in the role `role` with `parts`, as the server builds it.
  It goes to the provider entry `provider`, and `data` is what [[request/load-data]] gives.
  The request also holds `:body`, the body the Anthropic adapter makes of it."
  [assistant role parts provider data]
  (let [built (request/build assistant role parts provider data)]
    (cond-> built
      (:request built) (assoc :body ((:body anthropic/adapter) anthropic/adapter (:request built))))))

(defn- texts-of
  "The texts of the newest turn of the request `built`."
  [built]
  (:texts (:asked built)))

(def ^:private talk-parts
  "The parts of a talk call."
  {:talk     earlier
   :result   {:id 12 :status :accepted}
   :pace     nil
   :text     "Maybe only the parts I mark."
   :files    [{:path "notes/idea.md" :text "Cards."}]
   :document "# Exploration\n"
   :pending  [{:id 13 :op :add :section "Unknowns" :text "- Would I review?"}]})

(deftest talk
  (let [{:keys [body] :as built} (build :exploration :talk talk-parts entry data)]
    (testing "the newest turn holds the parts in the recipe's order, worded from the data"
      (is (= ["(Your suggestion #12 is accepted.)"
              "Maybe only the parts I mark."
              "<files>\n<file path=\"notes/idea.md\">\nCards.\n</file>\n</files>"
              "<document>\n# Exploration\n\n</document>"
              "<pending-suggestions>\n#13 add in Unknowns: - Would I review?\n</pending-suggestions>"]
             (texts-of built))))
    (testing "the earlier turns come first, as their messages, and the newest turn last, both marked for the cache"
      (let [texts (mapv (fn [x] {:type "text" :text x}) (texts-of built))]
        (is (= (conj (assoc-in earlier-messages [1 :content 1 :cache_control] {:type "ephemeral" :ttl "1h"})
                     {:role "user" :content (assoc-in texts [(dec (count texts)) :cache_control] {:type "ephemeral" :ttl "1h"})})
               (:messages body)))))
    (testing "the reply's schema names the template's headings, with every reference filled in"
      (let [schema (get-in body [:output_config :format :schema])]
        (is (= "json_schema" (get-in body [:output_config :format :type])))
        (is (= (documents/required-headings :exploration)
               (get-in schema [:properties :suggestion :anyOf 0 :properties :section :enum])))
        (is (not (str/includes? (pr-str schema) ":ref/")))))
    (testing "the reply's schema lists `move` before `text`, so the model chooses its move before it writes"
      (is (= [:move :text :suggestion] (keys (get-in body [:output_config :format :schema :properties])))))
    (testing "the system prompt has the sections, and its cache mark keeps an hour"
      (is (str/includes? (get-in body [:system 0 :text]) "What would make it fail?"))
      (is (not (str/includes? (get-in body [:system 0 :text]) "{{SECTIONS}}")))
      (is (= {:type "ephemeral" :ttl "1h"} (get-in body [:system 0 :cache_control])))
      (is (not (contains? body :cache_control))))
    (testing "the settings set the model and the effort of a talk, and there are no tools"
      (is (= "claude-opus-5-5" (:model body)))
      (is (= "medium" (get-in body [:output_config :effort])))
      (is (not (contains? body :tools))))))

(deftest a-neutral-request
  (let [{:keys [request asked]} (request/build :exploration :talk talk-parts entry data)]
    (testing "it holds the system prompt, the turns with the newest last, the schema and the provider entry"
      (is (= #{:system :turns :schema :provider} (set (keys request))))
      (is (:cached (first (:system request))))
      (is (= (conj (assoc-in earlier [1 :cached] true) (assoc (dissoc asked :names) :cached true)) (:turns request)))
      (is (= "claude-opus-5-5" (get-in request [:provider :model])))
      (is (= :anthropic (get-in request [:provider :adapter]))))
    (testing "its turns hold the neutral keys only, and the newest and the one before it are cached"
      (is (every? #(every? #{:role :texts :text :provider-data :cached} (keys %)) (:turns request)))
      (is (= [nil true true] (map :cached (:turns request)))))))

(deftest only-a-call-that-is-gone-on-from-caches-its-turns
  (let [exit (request/build :exploration :exit-check {:talk earlier :document "# E\n" :pending []} entry data)]
    (testing "an exit check sends the talk, with no turn marked for the cache"
      (is (:cached (first (get-in exit [:request :system]))))
      (is (not-any? :cached (get-in exit [:request :turns]))))))

(deftest how-a-part-is-sent
  (testing "with no earlier copy it is sent whole"
    (is (= [:full] (request/sent-as nil "a" 0.5))))
  (testing "the same as its earlier copy, it is sent as the same"
    (is (= [:same] (request/sent-as "a\nb" "a\nb" 0.5))))
  (testing "small changes are sent as changes"
    (let [old (str/join "\n" (map str (range 40)))
          new (str/replace old "\n20\n" "\ntwenty\n")]
      (is (= [:changes "  18\n  19\n- 20\n+ twenty\n  21\n  22"] (request/sent-as old new 0.5)))))
  (testing "changes longer than the limit allows send it whole"
    (is (= [:full] (request/sent-as "a" "b" 0.5)))
    (is (= [:full] (request/sent-as (str/join "\n" (range 40)) (str/join "\n" (range 1 41)) 0)))))

(deftest each-snapshot-names-its-own-tag
  (testing "the wording of every part sent against its last copy opens with the tag its markers name"
    (doseq [k (:snapshots (:parts data))]
      (is (some? (request/tag (:parts data) k)) (str k))))
  (testing "such as the pending suggestions"
    (is (= "pending-suggestions" (request/tag (:parts data) :pending)))))

(deftest each-snapshot-is-sent-against-its-last-copy
  (let [document (str "# Exploration\n\n" (str/join "\n" (map #(str "Line " %) (range 40))) "\n")
        parts (assoc talk-parts :talk [] :document document)
        first-asked (:asked (request/build :exploration :talk parts entry data))
        reply {:role :assistant :text "{}"}
        later (assoc parts :talk [first-asked reply] :result nil :text "And then?")
        {:keys [request asked]} (request/build :exploration :talk later entry data)
        [first-sent _ newest] (:turns request)]
    (testing "the newest turn names the part of each of its texts"
      (is (= [:result :text :files :document :pending] (:names first-asked)))
      (is (= [:text :files :document :pending] (:names asked))))
    (testing "an earlier turn is sent as it was asked, the document whole"
      (is (= (:texts first-asked) (:texts first-sent))))
    (testing "the newest turn sends what did not change as the same as its last copy"
      (is (= ["And then?"
              "<files>(the same as its last copy above)</files>"
              "<document>(the same as its last copy above)</document>"
              "<pending-suggestions>(the same as its last copy above)</pending-suggestions>"]
             (:texts newest))))
    (testing "and a small change to the document as the changes"
      (let [edited (assoc later :document (str/replace document "Line 20" "Line twenty"))
            texts (:texts (peek (:turns (:request (request/build :exploration :talk edited entry data)))))]
        (is (some #(str/starts-with? % "<document-changes>(its last copy above") texts))
        (is (some #(str/includes? % "- Line 20\n+ Line twenty") texts))))
    (testing "the turn it asked holds every part whole, for the calls after it"
      (is (some #(str/includes? % "Line 39") (:texts asked))))))

(deftest earlier-turns-are-sent-the-same-on-every-call
  (let [step (fn [talk text document]
               (let [parts (assoc talk-parts :talk talk :result nil :text text :document document)
                     {:keys [request asked]} (request/build :exploration :talk parts entry data)]
                 {:turns (:turns request) :talk (conj talk asked {:role :assistant :text "{}"})}))
        one (step [] "One." "# A\n\nfirst\n")
        two (step (:talk one) "Two." "# A\n\nfirst\nsecond\n")
        three (step (:talk two) "Three." "# B\n")
        unmarked (fn [turns] (map #(dissoc % :cached) turns))]
    (testing "each call sends the turns of the call before it byte for byte, then its own"
      (is (= (unmarked (:turns one)) (unmarked (take 1 (:turns two)))))
      (is (= (unmarked (:turns two)) (unmarked (take 3 (:turns three))))))
    (testing "a window that starts later sends its first turn whole"
      (let [window (drop 2 (:talk two))
            parts (assoc talk-parts :talk (vec window) :result nil :text "Three." :document "# B\n")
            first-sent (first (:turns (:request (request/build :exploration :talk parts entry data))))]
        (is (some #(str/includes? % "first\nsecond") (:texts first-sent)))))
    (testing "a turn made before parts were named keeps its texts"
      (is (= [{:role :user :texts ["Hi"]}] (request/as-sent (:parts data) 0.5 [{:role :user :texts ["Hi"]}]))))))

(deftest optional-parts
  (testing "no result, no files and no pending suggestions leave out what they would say"
    (let [built (build :exploration :talk (assoc talk-parts :result nil :files [] :pending [])
                               (assoc-in entry [:options :cache-ttl] "5m") data)]
      (is (= ["Maybe only the parts I mark." "<document>\n# Exploration\n\n</document>"
              "<pending-suggestions>\nNone.\n</pending-suggestions>"]
             (texts-of built))))))

(deftest a-call-that-must-step-back
  (testing "the pace comes after what became of the suggestion, and says how many replies went by"
    (is (= "(Your last 4 replies did not step back. Make this one a reflect or next-step move.)"
           (second (texts-of (build :spec :talk (assoc talk-parts :pace 4) entry data)))))))

(deftest a-section-not-needed
  (testing "the talk and the review of a spec name the words of a section not needed"
    (doseq [recipe [:talk :review]]
      (let [parts (if (= :review recipe) {:scope "whole" :files [] :document "# Spec\n" :diff nil} talk-parts)
            system (get-in (build :spec recipe parts entry data) [:body :system 0 :text])]
        (is (str/includes? system (str "\"" documents/not-needed "\"")))
        (is (not (str/includes? system "{{")))))))

(deftest a-five-minute-cache
  (is (= {:type "ephemeral"}
         (get-in (build :exploration :talk talk-parts (assoc-in entry [:options :cache-ttl] "5m") data)
                 [:body :system 0 :cache_control]))))

(deftest review
  (let [{:keys [body] :as built} (build :exploration :review {:scope "changes" :files [] :document "# E\n" :diff "+ x"}
                                                entry data)]
    (testing "a review sends no talk, only its own turn"
      (is (= 1 (count (:messages body)))))
    (is (= ["Review scope: changes" "<document>\n# E\n\n</document>" "<diff since the last review>\n+ x\n</diff>"]
           (texts-of built)))
    (is (= #{:points :checks :principles} (set (keys (get-in body [:output_config :format :schema :properties])))))))

(deftest exit-check
  (let [{:keys [body] :as built} (build :exploration :exit-check {:talk earlier :document "# E\n" :pending []}
                                                entry data)]
    (testing "the exit check sends the talk, then a fixed request and the document"
      (is (= 3 (count (:messages body))))
      (is (= "The developer wants to end this session." (first (texts-of built)))))
    (testing "its system prompt is its own"
      (is (str/includes? (get-in body [:system 0 :text]) "wants to end the session")))))

(deftest missing-parts
  (testing "a part the recipe names, or the talk it sends, must be there"
    (is (= {:missing [:document :pending :talk]}
           (build :exploration :exit-check {} entry data)))))

(deftest a-spec-has-its-own-sections
  (let [{:keys [body]} (build :spec :talk talk-parts entry data)
        schema (get-in body [:output_config :format :schema])]
    (testing "a spec's suggestion can name only a spec's sections"
      (is (= (documents/required-headings :spec)
             (get-in schema [:properties :suggestion :anyOf 0 :properties :section :enum]))))
    (testing "its prompt is the spec's, with the spec's sections and their questions"
      (is (str/includes? (get-in body [:system 0 :text]) "write a spec"))
      (is (str/includes? (get-in body [:system 0 :text]) "What are three example values of the core data?")))
    (testing "every recipe of the exploration has one for the spec, and the spec has a skeleton"
      (is (every? (set (keys (get-in data [:recipes :spec]))) (keys (get-in data [:recipes :exploration]))))
      (is (contains? (get-in data [:recipes :spec]) :skeleton)))))

(deftest a-skeleton-reads-the-files-and-the-spec
  (let [{:keys [body] :as built} (build :spec :skeleton {:files [{:path "docs/exploration.md" :text "# Exploration"}]
                                                                 :document "# Spec\n"}
                                                entry data)]
    (testing "it sends no earlier turns, only the exploration among the files and the new spec"
      (is (= 1 (count (:messages body))))
      (is (str/includes? (pr-str (texts-of built)) "docs/exploration.md")))
    (testing "its prompt says not to invent, and names the spec's sections"
      (is (str/includes? (get-in body [:system 0 :text]) "Do not invent what the exploration does not say."))
      (is (str/includes? (get-in body [:system 0 :text]) "What are three example values of the core data?")))))

(deftest a-review-asks-for-the-kinds-checks
  (doseq [kind [:exploration :spec]]
    (let [{:keys [body]} (build kind :review {:scope "whole" :files [] :document "# D\n" :diff nil}
                                        entry data)
          system (get-in body [:system 0 :text])]
      (testing (str kind ": the prompt lists its checks, and a check can be only one of them")
        (is (every? #(str/includes? system (str "- " %)) (documents/checks kind)))
        (is (not (str/includes? system "{{CHECKS}}")))
        (is (= (documents/checks kind)
               (get-in body [:output_config :format :schema :properties :checks :items :properties :check :enum])))))))

(deftest a-shared-rule-is-written-once
  (let [prompt (fn [kind role parts]
                 (get-in (build kind role parts entry data) [:body :system 0 :text]))
        talk #(prompt % :talk talk-parts)
        review #(prompt % :review {:scope "whole" :files [] :document "# E\n" :diff nil})]
    (testing "each kind's talk prompt has its own part, then the rules every kind shares"
      (is (str/includes? (talk :exploration) "sparring partner"))
      (is (str/includes? (talk :spec) "write a spec"))
      (doseq [kind [:exploration :spec]]
        (is (str/includes? (talk kind) "Ask one question at most, always.") (str kind))
        (is (str/includes? (talk kind) "Challenge only when the developer asks") (str kind))))
    (testing "each kind's review prompt has its own readiness checks, and the shared rules"
      (is (str/includes? (review :exploration) "- The problem statement is stable"))
      (is (str/includes? (review :spec) "- No section is still empty"))
      (doseq [kind [:exploration :spec]]
        (is (str/includes? (review kind) "Give no verdict of your own.") (str kind))))
    (testing "every file a recipe names is there"
      (is (every? string? (vals (:prompts data)))))))

(deftest a-coding-talk-call
  (let [parts {:talk [] :result nil :plan-step nil :text "How should this merge?"
               :level "Shape"
               :focus {:path "src/a.clj" :lines [3 5] :name "merge-settings" :text "(defn merge-settings [a b])"}
               :source {:path "src/a.clj" :text "(ns a)"}
               :deps [{:path "deps.edn" :text "{}"}]
               :signatures "app.paths/inside? [root rel]\n  Whether it is inside."
               :evaluations [{:repl :clj :path "src/a.clj" :status :error :older true
                              :form "(f nil)" :value "" :out "" :err "NPE" :message "threw"}]
               :spec nil :files []}
        {:keys [body] :as built} (build :coding :talk parts entry data)
        text (str/join "\n" (texts-of built))]
    (testing "the reply has one schema at every level, so a change of level keeps the cache"
      (let [schema (get-in body [:output_config :format :schema])]
        (is (= ["text" "suggestion"] (:required schema)))
        (is (= ["op" "find" "text" "principle"] (get-in schema [:properties :suggestion :anyOf 0 :required])))
        (is (= schema (get-in (build :coding :talk (assoc parts :level "Code") entry data)
                              [:body :output_config :format :schema])))))
    (testing "the newest turn holds the dependencies, the file, the form asked about and the level"
      (is (str/includes? text "<file path=\"deps.edn\">"))
      (is (str/includes? text "<source path=\"src/a.clj\">"))
      (is (str/includes? text "<signatures of what the source uses from the project>\napp.paths/inside? [root rel]"))
      (is (str/includes? text "<evaluation repl=\"clj\" path=\"src/a.clj\" status=\"error\" older=\"true\">\n(f nil)\nvalue: \nout: \nerr: NPE"))
      (testing "an evaluation whose file could not be compared says so, and a current one says nothing"
        (let [worded (fn [older] (some #(when (str/includes? % "<evaluation") %)
                                       (texts-of (build :coding :talk (assoc-in parts [:evaluations 0 :older] older)
                                                                entry data))))]
          (is (str/includes? (worded :unknown) "older=\"unknown\""))
          (is (not (str/includes? (worded false) "older")))))
      (is (str/includes? text "<asked-about path=\"src/a.clj\" lines=\"3-5\" name=\"merge-settings\">"))
      (is (str/includes? text "Answer at the level Shape. Never above it."))
      (is (not (str/includes? text "<spec"))))
    (testing "its prompt lists the levels from their data, so the model reads the one definition"
      (is (str/includes? (get-in body [:system 0 :text]) (threads/levels-text)))
      (is (not (str/includes? (get-in body [:system 0 :text]) "{{LEVELS}}"))))
    (testing "the callers come only when asked for"
      (is (not (str/includes? text "<callers")))
      (is (some #(str/includes? % "<callers of the asked-about var>\nsrc/b.clj lines 2-4")
                (texts-of (build :coding :talk (assoc parts :requested #{:callers} :callers "src/b.clj lines 2-4:\n(f x)")
                                 entry data)))))))

(deftest a-part-on-request
  (let [recipe (get-in data [:recipes :coding :talk])]
    (testing "a coding talk call sends the callers only when they are asked for"
      (is (not (some #{:callers} (request/wanted recipe nil))))
      (is (some #{:callers} (request/wanted recipe #{:callers}))))
    (testing "a review sends them always"
      (is (some #{:callers} (request/wanted (get-in data [:recipes :coding :review]) nil))))
    (testing "every part a recipe sends on request is one of its parts"
      (doseq [[kind by-role] (:recipes data)
              [role r] by-role]
        (is (every? (set (:parts r)) (:on-request r)) (str kind " " role))))))

(deftest a-review-of-code-looks-through-its-lens
  (let [parts {:lens "bugs" :deps [] :spec nil :plan-step nil :signatures nil :callers nil :files []
               :source {:path "src/a.clj" :text "(ns a)"}
               :focus {:path "src/a.clj" :lines [3 5] :name "f" :text "(defn f [x] x)"}}
        {:keys [body] :as built} (build :coding :review parts entry data)
        system (get-in body [:system 0 :text])]
    (testing "the prompt is the lens's, then the rules every review shares"
      (is (str/starts-with? (role-prompt :coding system) "You review code for whether it works."))
      (is (str/includes? system "# Your answer")))
    (testing "the default lens is the Clojure principles"
      (let [principles (build :coding :review (assoc parts :lens "principles") entry data)
            system (get-in principles [:body :system 0 :text])]
        (is (str/starts-with? (role-prompt :coding system) "You review code against the design principles of Clojure above"))
        (testing "with the lens's practices, from its data, and each principle once, in the opening"
          (is (str/includes? system (lenses/asks-text (lenses/lens :principles))))
          (is (not (str/includes? system "{{ASKS}}")))
          (doseq [n (principles/names)]
            (is (= 1 (count (re-seq (re-pattern (str "- " n ":")) system))) n)))
        (testing "and a point names one of them"
          (is (= (lenses/names (lenses/lens :principles))
                 (get-in principles [:body :output_config :format :schema :properties :points :items :properties :why :enum]))))))
    (testing "its points carry a place and no edit"
      (is (= ["why" "point" "find"]
             (get-in body [:output_config :format :schema :properties :points :items :required]))))
    (testing "the newest turn asks for the review"
      (is (= "Review the asked-about code." (last (texts-of built)))))))

(deftest a-plan-has-its-own-prompts
  (let [talk (build :plan :talk (assoc talk-parts :document "# Plan\n") entry data)
        review (build :plan :review {:scope "whole" :read {:files []} :files [] :document "# Plan\n" :diff nil}
                              entry data)]
    (testing "the chat plans the build, and names the plan's sections"
      (is (str/starts-with? (role-prompt :plan (get-in talk [:body :system 0 :text])) "You help a developer plan how to build from their spec."))
      (is (str/includes? (get-in talk [:body :system 0 :text]) "Which do you build first?")))
    (testing "the words that open a plan from a spec are the ones the prompt answers"
      (is (str/includes? (get-in talk [:body :system 0 :text])
                         (str "On \"" (documents/first-words :plan) "\""))))
    (testing "the step the prompt shows is the one the reader reads, with no marker left"
      (is (str/includes? (get-in talk [:body :system 0 :text]) (plan/step-text plan/example-step)))
      (is (not (str/includes? (get-in talk [:body :system 0 :text]) "{{"))))
    (testing "a suggestion can name only a plan's sections, and a review only its checks"
      (is (= (documents/required-headings :plan)
             (get-in talk [:body :output_config :format :schema :properties :suggestion :anyOf 0 :properties :section :enum])))
      (is (= (documents/checks :plan)
             (get-in review [:body :output_config :format :schema :properties :checks :items :properties :check :enum]))))))

(deftest a-call-goes-with-its-roles-options
  (let [by-role (assoc entry :by-role {:talk {:options {:effort "low"}}})
        talk (build :exploration :talk talk-parts by-role data)
        review (build :exploration :review {:scope "whole" :files [] :document "# E\n" :diff nil} by-role data)]
    (testing "a call of a role with an overlay sends its options over the entry's"
      (is (= "low" (get-in talk [:body :output_config :effort])))
      (is (= {:effort "low" :cache-ttl "1h"} (get-in talk [:request :provider :options]))))
    (testing "a call of another role sends the entry's"
      (is (= "high" (get-in review [:body :output_config :effort]))))
    (testing "a role's overlay may name its own model"
      (is (= "claude-haiku-5-5"
             (get-in (build :exploration :talk talk-parts (assoc entry :by-role {:talk {:model "claude-haiku-5-5"}}) data)
                     [:body :model]))))
    (testing "the request's provider holds no overlays"
      (is (not (contains? (get-in talk [:request :provider]) :by-role))))))

(deftest a-what-next-call
  (let [{:keys [body]} (build :coding :what-next
                                      {:deps [] :acceptance nil :outline "a\n  f [x]" :plan {:path "docs/plan.md" :text "# Plan"}
                                       :plan-step {:path "docs/plan.md" :text "- **1. A** (doing)"}
                                       :files []}
                                      entry data)
        schema (get-in body [:output_config :format :schema])]
    (testing "it asks what to implement next, with the plan and the outline"
      (is (str/starts-with? (role-prompt :coding (get-in body [:system 0 :text])) "You help a developer who writes the code decide what to implement next."))
      (is (str/includes? (str (:messages body)) "<plan path=\\\"docs/plan.md\\\">"))
      (is (str/includes? (str (:messages body)) "What should I implement next?")))
    (testing "BareSpar names the current step, so the model judges only that one"
      (is (str/includes? (str (:messages body)) "<current-step-of-the-plan path=\\\"docs/plan.md\\\">")))
    (testing "it shows a step as the plan writes one, from the same example as the plan talk"
      (is (str/includes? (get-in body [:system 0 :text]) (plan/step-text plan/example-step)))
      (is (not (str/includes? (get-in body [:system 0 :text]) "{{"))))
    (testing "the reply names a done step and the next one by number, or null"
      (is (= ["done" "next" "text"] (:required schema))))))

(deftest the-exploration-review-names-what-it-sets-aside
  (let [system (get-in (build :exploration :review {:scope "whole" :files [] :document "# E\n" :diff nil} entry data)
                       [:body :system 0 :text])
        [_ quoted] (re-find #"The principles' \"([^\"]+)\" above is for the talk\." system)]
    (testing "the review says that the principles' words against judging are for the talk"
      (is (some? quoted)))
    (testing "and the principles of an exploration still say those words, so the exception points at them"
      (is (str/includes? (principles/block :exploration) quoted)))))

(deftest every-prompt-opens-with-the-principles
  (doseq [[assistant by-role] (:recipes data)
          role (keys by-role)]
    (testing (str assistant " " role)
      (is (= :ref/principles (first (get-in by-role [role :prompt]))))
      (is (= (principles/block (assistants/stage assistant))
             (subs (request/prompt-text (get by-role role) {:lens "principles"} (assistants/stage assistant) (:prompts data))
                   0 (count (principles/block (assistants/stage assistant)))))))))

(deftest no-prompt-file-lists-a-principle
  (doseq [[file text] (:prompts data)
          n (principles/names)]
    (is (not (str/includes? text (str "- " n ":"))) (str file " lists " n))))

(deftest a-review-of-a-document-names-a-principle-or-a-practice
  (doseq [kind [:exploration :spec :plan]]
    (let [review (build kind :review {:scope "whole" :read {:files []} :files [] :document "# D\n" :diff nil}
                                entry data)
          system (get-in review [:body :system 0 :text])]
      (testing (str kind ": a point's why is one of the labels")
        (is (= (principles/labels kind)
               (get-in review [:body :output_config :format :schema :properties :points :items :properties :why :enum]))))
      (testing (str kind ": the prompt lists the stage's practices, with no marker left")
        (is (str/includes? system (principles/practices-text kind)))
        (is (not (str/includes? system "{{")))))))

(deftest results-name-the-principles
  (testing "a talk suggestion names one principle, or none"
    (let [{:keys [body]} (build :spec :talk (assoc talk-parts :document "# Spec\n") entry data)]
      (is (= [{:type "string" :enum (principles/names)} {:type "null"}]
             (get-in body [:output_config :format :schema :properties :suggestion :anyOf 0 :properties :principle :anyOf])))))
  (testing "so does an edit to code"
    (let [{:keys [body]} (build :coding :talk {:result nil :deps [] :spec nil :plan-step nil :signatures nil :files []
                                                       :source {:path "a.clj" :text "(ns a)"} :evaluations [] :focus nil
                                                       :level "Code" :text "Fix it." :talk []}
                                        entry data)]
      (is (= (principles/names)
             (get-in body [:output_config :format :schema :properties :suggestion :anyOf 0 :properties :principle :anyOf 0 :enum])))))
  (testing "a review scores the document against each principle, in three states"
    (let [{:keys [body]} (build :plan :review {:scope "whole" :files [] :document "# Plan\n" :diff nil} entry data)
          item (get-in body [:output_config :format :schema :properties :principles :items])]
      (is (= (principles/names) (get-in item [:properties :principle :enum])))
      (is (= ["holds" "bent" "concern"] (get-in item [:properties :state :enum]))))))


(defn- recorded-reply
  "The result of reading the recorded stream `name` as a reply of the recipe `recipe`."
  [recipe name]
  (let [schema (request/schema (:schemas data) (get-in data [:recipes :exploration recipe :schema])
                               {:kind :exploration :stage :exploration})]
    (stream/result (reduce (fn [st ev] (first (stream/event st anthropic/adapter ev)))
                           (stream/start (get-in data [:recipes :exploration recipe :stream]) schema)
                           (keep #(some-> (stream/data-line %) (json/parse-string true))
                                 (str/split-lines (slurp (str "spar/test/fixtures/spar/" name ".sse"))))))))

(deftest the-body-is-the-same-as-before
  (let [first-parts {:talk [] :result nil :pace nil :text "I want flashcards." :files [] :document "# Exploration\n" :pending []}
        first-call (build :exploration :talk first-parts entry data)
        reply (recorded-reply :talk "talk")
        session (assoc talk/empty-session
                       :calls [{:t 1 :call/id 1 :call/recipe :talk :call/from 1 :call/provider entry}]
                       :replies [{:t 2 :reply/call 1 :reply/asked (:asked first-call) :reply/stopped false
                                  :reply/answered (:answered reply) :reply/model (:model reply)
                                  :reply/usage (:usage reply) :reply/stop-reason (:stop-reason reply)}])
        body-text (fn [role parts] (json/generate-string (:body (build :exploration role parts entry data))))
        fixture #(slurp (str "spar/test/fixtures/spar/" % ".json"))]
    (testing "the next talk call sends the recorded reply back with its thinking, byte for byte as the API got it before"
      (is (= (fixture "talk-next")
             (body-text :talk (assoc first-parts :talk (vec (talk/earlier-turns session {:prompt :talk :from 1 :provider "anthropic" :model "claude-opus-5-5"} identity))
                                     :text "Only the parts I mark.")))))
    (testing "under another system prompt it goes without its thinking, byte for byte as before"
      (is (= (fixture "exit-check-next")
             (body-text :exit-check {:talk (vec (talk/earlier-turns session {:prompt :exit-check :from 1 :provider "anthropic" :model "claude-opus-5-5"} identity))
                                     :document "# Exploration\n" :pending []}))))))

(deftest a-blind-spots-call
  (doseq [assistant [:exploration :spec :plan]
          :let [stage (assistants/stage assistant)
                built (build assistant :blind-spots {:read {:files []} :files [] :document "# Doc\n"
                                                     :blind-spots-ask {:count 2 :known ["Undo" "Edges"]}}
                             entry data)
                system (get-in built [:body :system 0 :text])
                item (get-in built [:body :output_config :format :schema :properties :blind-spots :items])]]
    (testing (str assistant ": the prompt lists the stage's areas, with no marker left")
      (is (str/includes? system (blind-spots/areas-text stage)))
      (is (not (str/includes? system "{{"))))
    (testing (str assistant ": a blind spot names one of the stage's areas")
      (is (= (blind-spots/names stage) (get-in item [:properties :area :enum]))))
    (testing (str assistant ": the message asks for the count, and names what is known")
      (is (= "Name at most 2 blind spots. Known already, do not name: Undo, Edges." (last (texts-of built))))
      (is (= "Name at most 3 blind spots. Known already, do not name: none."
             (request/part-text (:parts data) :blind-spots-ask {:count 3 :known []}))))))

(deftest the-values-a-schema-lists
  (testing "no value a reply schema lists holds a double quote, which OpenAI's strict schemas refuse"
    (let [values (concat (mapcat documents/checks (keys documents/kinds))
                         (mapcat documents/required-headings (keys documents/kinds))
                         (mapcat principles/labels principles/stages)
                         (mapcat blind-spots/names principles/stages)
                         (mapcat lenses/names lenses/lenses))]
      (is (seq values))
      (is (= [] (filterv #(str/includes? % "\"") values))))))
