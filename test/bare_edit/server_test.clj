(ns bare-edit.server-test
  "Tests the real server over HTTP and a WebSocket, driven as the browser would."
  (:require [bare-edit.config :as config]
            [bare-edit.protocol :as p]
            [bare-edit.search :as search]
            [bare-edit.server :as server]
            [bare-edit.spar.protocol :as sp]
            [babashka.fs :as fs]
            [babashka.process :as process]
            [babashka.http-client :as http]
            [babashka.http-client.websocket :as ws]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(def ^:dynamic *srv*
  "The server the current test runs against, as [[bare-edit.server/start!]] returns it."
  nil)

(use-fixtures :each
  (fn [t]
    (let [srv (server/start! {:root        (str (fs/create-temp-dir))
                              :config-file (str (fs/path (fs/create-temp-dir) "config.edn"))})]
      (try (binding [*srv* srv] (t))
           (finally ((:stop srv)))))))

(defn- connect
  "Opens a WebSocket like the editor page does, to the server in the map `srv`.
  The map gives `:port` and `:token`, and optionally an `:origin` to send instead of the
  page's. Returns `{:ws :inbox}`, where the inbox queues each incoming message as text."
  [{:keys [port token origin] :as _srv}]
  (let [inbox (java.util.concurrent.LinkedBlockingQueue.)
        conn  (ws/websocket {:uri (str "ws://127.0.0.1:" port "/ws?token=" token)
                             :headers {"Origin" (or origin (str "http://127.0.0.1:" port))}
                             :on-message (fn [_ws data _last] (.put inbox (str data)))})]
    {:ws conn :inbox inbox}))

(defn- ask
  "Sends `msg`, a message map or raw text, on the connection `conn` and returns the reply.
  Returns `nil` when no message arrives within 3 seconds."
  [{:keys [ws inbox] :as _conn} msg]
  (ws/send! ws (if (string? msg) msg (p/encode msg)))
  (some-> (.poll inbox 3 java.util.concurrent.TimeUnit/SECONDS) p/decode))

(deftest page-is-served
  (spit (:config-file *srv*) "{:theme {:preset \"ocean\"}}")
  (let [resp (http/get (str "http://127.0.0.1:" (:port *srv*) "/") {:throw false})]
    (is (= 200 (:status resp)))
    (is (re-find #"BareEdit" (:body resp)))
    (testing "the page carries the look and feel, so it shows before the page connects"
      (is (str/includes? (:body resp) "<html data-config=\"{:preset &quot;ocean&quot;}\""))))
  (testing "a value is escaped as an attribute"
    (is (= "<html data-config=\"{:font-family &quot;&lt;/x&gt; &amp; &#39;y&#39;&quot;}\" lang=\"en\">"
           (server/page-with-config "<html lang=\"en\">" {:font-family "</x> & 'y'"})))))

(deftest only-on-loopback
  (is (re-find #"^http://127\.0\.0\.1:\d+/\?token=[0-9a-f]{48}$" (:url *srv*))))

(deftest requests-get-replies
  (let [c (connect *srv*)]
    (testing "the look and feel: the defaults with no file, then the file's"
      (let [r (ask c (p/request :config 1 {}))]
        (is (= {:id 1 :status :ok :config {:preset "default"} :problems []}
               (select-keys r [:id :status :config :problems])))
        (testing "BareSpar's settings come under :spar, without the key, and say whether it is set"
          (is (= (:provider sp/default-settings) (get-in r [:spar :provider])))
          (is (= (get-in sp/default-settings [:providers "anthropic" :model])
                 (get-in r [:spar :providers "anthropic" :model])))
          (is (boolean? (get-in r [:spar :has-key])))))
      (spit (:config-file *srv*) "{:theme {:preset \"ocean\" :editor-font-size \"big\"}}")
      (let [r (ask c (p/request :config 1 {}))]
        (is (= {:preset "ocean"} (:config r)))
        (is (re-find #"Ignored :theme :editor-font-size" (first (:problems r))))))
    (testing "the project's name is its folder's"
      (is (= (str (fs/file-name (:root *srv*))) (:name (ask c (p/request :project 1 {}))))))
    (testing "a malformed request with an id gets an :error reply"
      (let [r (ask c {:op :save :id 2 :path "a.clj"})]
        (is (= :error (:status r)))
        (is (nil? (p/reply-problems :save r)))))
    (testing "text that is not EDN gets no reply, and the connection stays usable"
      (is (nil? (ask c "{:op")))
      (is (= 3 (:id (ask c (p/request :config 3 {}))))))
    (testing "files: list, save a new file, read it back, and a stale save conflicts"
      (is (= {:id 4 :status :ok :paths [] :unreadable []} (ask c (p/request :paths 4 {}))))
      (let [{v :version :as saved} (ask c (p/request :save 5 {:path "src/a.clj" :text "(ns a)" :version :absent}))]
        (is (= :ok (:status saved)))
        (is (= {"src/a.clj" {:file/text "(ns a)" :file/version v}}
               (:files (ask c (p/request :read 6 {:paths ["src/a.clj"] :known {}})))))
        (is (= :conflict (:status (ask c (p/request :save 7 {:path "src/a.clj" :text "x" :version :absent})))))))
    (testing "rename: a file moves, and never over another or out of the project"
      (let [v (get-in (ask c (p/request :read 12 {:paths ["src/a.clj"] :known {}})) [:files "src/a.clj" :file/version])]
        (ask c (p/request :save 13 {:path "src/b.clj" :text "(ns b)" :version :absent}))
        (is (= :error (:status (ask c (p/request :rename 14 {:from "src/a.clj" :to "src/b.clj" :version v})))))
        (is (= :error (:status (ask c (p/request :rename 15 {:from "src/a.clj" :to "../x.clj" :version v})))))
        (is (= :conflict (:status (ask c (p/request :rename 16 {:from "src/a.clj" :to "src/c.clj" :version :absent})))))
        (is (= {:id 17 :status :ok :version v}
               (ask c (p/request :rename 17 {:from "src/a.clj" :to "src/c.clj" :version v}))))
        (is (= ["src/b.clj" "src/c.clj"] (:paths (ask c (p/request :paths 18 {})))))))
    (testing "delete: a file or a folder goes, never outside the project"
      (ask c (p/request :save 19 {:path "old/x.clj" :text "" :version :absent}))
      (is (= :error (:status (ask c (p/request :delete 20 {:path ".." :files [] :known {}})))))
      (is (= :error (:status (ask c (p/request :delete 21 {:path "old" :files [] :known {}})))))
      (is (= {:id 22 :status :ok} (ask c (p/request :delete 22 {:path "old" :files ["old/x.clj"] :known {}}))))
      (is (= ["src/b.clj" "src/c.clj"] (:paths (ask c (p/request :paths 23 {})))))
      (ask c (p/request :save 24 {:path "hidden.txt" :text "" :version :absent}))
      (is (= "BareEdit does not show hidden.txt. Delete it outside the editor."
             (:message (ask c (p/request :delete 25 {:path "hidden.txt" :files [] :known {}}))))))
    (testing "paths that leave the project are refused"
      (is (= :error (:status (ask c (p/request :read 8 {:paths ["../etc/passwd"] :known {}})))))
      (is (= :error (:status (ask c (p/request :save 9 {:path "/tmp/x" :text "" :version :absent}))))))
    (testing "an operation that fails still gets an :error reply"
      (ask c (p/request :save 10 {:path "d/x.clj" :text "" :version :absent}))
      (let [r (ask c (p/request :save 11 {:path "d" :text "" :version :absent}))]
        (is (= [11 :error] [(:id r) (:status r)]))
        (is (re-find #"^Operation :save failed: " (:message r)))))))

(deftest refused-connections
  (testing "wrong token"
    (is (thrown? Exception (connect (assoc *srv* :token "nope")))))
  (testing "wrong origin, such as localhost, which is a different origin"
    (is (thrown? Exception (connect (assoc *srv* :origin (str "http://localhost:" (:port *srv*))))))))

(deftest an-operation-without-a-method
  (is (= {:id 1 :status :unavailable :message "Operation :nothing is not available yet."}
         (server/handle {} {:op :nothing :id 1}))))

(deftest barespar-requests-go-to-barespar
  (let [c (connect *srv*)]
    (testing "a request of BareSpar's is answered by BareSpar, with one well-formed reply"
      (let [r (ask c (p/request :spar/stop 3 {:call 99}))]
        (is (= {:id 3 :status :ok} r))
        (is (nil? (p/reply-problems :spar/stop r)))
        (is (nil? (.poll ^java.util.concurrent.LinkedBlockingQueue (:inbox c) 300 java.util.concurrent.TimeUnit/MILLISECONDS)))))
    (testing "and so is one BareSpar refuses, with its reason"
      (let [r (ask c (p/request :spar/call 4 {:call 1 :assistant :exploration :recipe :dance :parts {} :provider {}}))]
        (is (= {:id 4 :status :error :message "Unknown recipe: :exploration :dance"} r))
        (is (nil? (p/reply-problems :spar/call r)))))
    (testing "a call keeps to the project by the server's own rule"
      (let [entry (get-in (ask c (p/request :config 5 {})) [:spar :providers "anthropic"])
            r (ask c (p/request :spar/call 6 {:call 2 :assistant :exploration :recipe :talk :provider entry
                                              :parts {:talk [] :result nil :pace nil :text "Hi" :read {:files ["../secret"]}
                                                      :document "# Exploration\n" :pending []}}))]
        (is (= {:id 6 :status :error :message "Not a file in this project: ../secret"} r))))
    (testing "BareSpar's state is made when the server starts"
      (is (= #{:calls :index :data} (set (keys (:spar *srv*))))))))

(deftest searching-the-project
  (let [root (fs/create-temp-dir)
        ask  (fn [q] (server/handle {:root (str root)}
                                       (p/request :search 1 {:query (merge search/blank-query q)})))]
    (spit (str (fs/path root "a.clj")) "(ns a)\n(defn f [])")
    (is (= {:id 1 :status :ok :matches [{:match/path "a.clj" :match/line 2 :match/excerpt "(defn f [])"}] :more false}
           (ask {:query/text "DEFN"})))
    (is (= :error (:status (ask {:query/text "(" :query/regexp? true}))))
    (is (seq (p/request-problems (p/request :search 1 {:query "DEFN"}))) "a query is a map")))

(deftest the-settings-file
  (let [file (str (fs/path (fs/create-temp-dir) "new" "folder" "config.edn"))
        ctx  {:config-file file}
        ask  (fn [op args] (server/handle ctx (p/request op 1 args)))]
    (testing "with no file, a file still to create"
      (is (= {:id 1 :status :ok :file p/absent-file} (ask :read-settings {}))))
    (testing "the first save creates the folders and the file"
      (let [{:keys [status version]} (ask :save-settings {:text "{}" :version :absent})]
        (is (= :ok status))
        (is (= "{}" (slurp file)))
        (is (= {:id 1 :status :ok :file {:file/text "{}" :file/version version}} (ask :read-settings {})))))
    (testing "a save from an older version is refused"
      (is (= :conflict (:status (ask :save-settings {:text "{:theme {}}" :version :absent}))))
      (is (= "{}" (slurp file))))))

(deftest the-file-list-follows-the-settings-file
  (let [root (fs/create-temp-dir)
        file (str (fs/path (fs/create-temp-dir) "config.edn"))
        ask  (fn [op args] (server/handle {:root (str root) :config-file file} (p/request op 1 args)))
        paths #(:paths (ask :paths {}))]
    (fs/create-dirs (fs/path root "drafts"))
    (spit (str (fs/path root "drafts" "post.md")) "")
    (spit (str (fs/path root ".gitignore")) "drafts/\n")
    (process/shell {:dir (str root) :out :string :err :string} "git" "init" "-q")
    (is (= [".gitignore"] (paths)))
    (testing "a folder the file shows is listed by the next request, with no save in the editor"
      (spit file "{:files {:show [\"drafts\"]}}")
      (is (= [".gitignore" "drafts/post.md"] (paths))))
    (testing "a save in the editor applies to the next request too"
      (let [{{:file/keys [version]} :file} (ask :read-settings {})]
        (is (= :ok (:status (ask :save-settings {:text "{}" :version version}))))
        (is (= [".gitignore"] (paths)))))))

(deftest pages-are-counted
  (let [after (fn [& events] (reduce server/pages-after {:open #{} :closes 0} events))]
    (is (= {:open #{:a} :closes 0} (after [:open :a])))
    (is (= {:open #{} :closes 1} (after [:open :a] [:close :a])))
    (is (= {:open #{:b} :closes 0} (after [:open :a] [:open :b] [:close :a])))
    (is (= {:open #{} :closes 2} (after [:open :a] [:close :a] [:open :b] [:close :b])))))

(defn- short-wait-server
  "A server for a new temporary project that stops 200 ms after its last page closes."
  []
  (server/start! {:root          (str (fs/create-temp-dir))
                  :config-file   (str (fs/path (fs/create-temp-dir) "config.edn"))
                  :close-wait-ms 200}))

(deftest the-server-stops-when-its-last-page-closes
  (testing "the last page closing stops it after the wait"
    (let [srv (short-wait-server)]
      (try (ws/close! (:ws (connect srv)))
           (is (= :last-page-closed (deref (:stopping srv) 2000 :still-running)))
           (finally ((:stop srv))))))
  (testing "a page that opens in the wait, as on a reload, keeps it running"
    (let [srv (short-wait-server)]
      (try (ws/close! (:ws (connect srv)))
           (connect srv)
           (is (= :still-running (deref (:stopping srv) 600 :still-running)))
           (finally ((:stop srv))))))
  (testing "a second page keeps it running"
    (let [srv (short-wait-server)]
      (try (connect srv)
           (ws/close! (:ws (connect srv)))
           (is (= :still-running (deref (:stopping srv) 600 :still-running)))
           (finally ((:stop srv)))))))

(deftest a-file-at-its-known-version-comes-without-its-text
  (spit (str (fs/path (:root *srv*) "a.clj")) "(ns a)")
  (let [c (connect *srv*)
        v (get-in (ask c (p/request :read 1 {:paths ["a.clj"] :known {}})) [:files "a.clj" :file/version])]
    (is (= {"a.clj" {:file/version v}}
           (:files (ask c (p/request :read 2 {:paths ["a.clj"] :known {"a.clj" v}})))))
    (spit (str (fs/path (:root *srv*) "a.clj")) "(ns a) ;; changed")
    (is (= "(ns a) ;; changed"
           (get-in (ask c (p/request :read 3 {:paths ["a.clj"] :known {"a.clj" v}})) [:files "a.clj" :file/text])))))

(defn- spends
  "The spends recorded in the usage file `file`, one for each line."
  [file]
  (mapv edn/read-string (str/split-lines (slurp file))))

(def ^:private spent
  "A spend, as BareSpar hands it over when a call has ended."
  {:spend/at #inst "2026-12-16T10:42:07.000-00:00" :spend/assistant :coding :spend/role :review
   :spend/usage {:input 812 :output 2310}})

(deftest a-spend-is-recorded-next-to-the-settings-file
  (let [file (config/usage-file (str (fs/path (fs/create-temp-dir) "bareedit" "config.edn")))]
    (server/record-spend! file spent)
    (server/record-spend! file spent)
    (testing "in usage.edn, in a folder made for it, one line for each spend, read back as it was"
      (is (= "usage.edn" (str (fs/file-name file))))
      (is (= [spent spent] (spends file)))
      (is (inst? (:spend/at (first (spends file))))))))

(deftest spends-recorded-together-stay-whole
  ;; lines this long are written in pieces, which mix without the lock
  (let [file (str (fs/path (fs/create-temp-dir) "usage.edn"))
        long-spend (assoc spent :spend/model (apply str (repeat 100000 "x")))]
    (run! deref (doall (repeatedly 40 #(future (server/record-spend! file long-spend)))))
    (is (= (repeat 40 long-spend) (spends file)))))

(deftest a-spend-that-cannot-be-written-is-only-a-warning
  (let [file (str (fs/path (fs/create-temp-dir) "usage.edn"))]
    (fs/create-dirs file)
    (is (str/includes? (with-out-str (binding [*err* *out*] (server/record-spend! file spent)))
                       "Could not record a call's spend"))))
