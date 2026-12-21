(ns bare-edit.server
  "The HTTP and WebSocket server for one project, on `127.0.0.1` only.
  A WebSocket is accepted only from the editor's own page with the startup token, and no path
  in a request may lead outside the project."
  (:require [bare-edit.config :as config]
            [bare-edit.files :as files]
            [bare-edit.folders :as folders]
            [bare-edit.nrepl :as nrepl]
            [bare-edit.paths :as paths]
            [bare-edit.protocol :as p]
            [bare-edit.repl :as repl]
            [bare-edit.search :as search]
            [bare-edit.spar.privacy :as privacy]
            [bare-edit.spar.protocol :as sp]
            [bare-edit.spar.server :as spar]
            [bare-edit.spar.spend :as spend]
            [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [org.httpkit.server :as hk])
  (:import [java.security MessageDigest SecureRandom]))

;; ── Operations ──────────────────────────────────────────────────────────────

(defmulti handle
  "The reply to `req`, a well-formed request, dispatched on its `:op`.
  `ctx` holds the canonical project `:root` and the startup options. An operation of
  [[bare-edit.spar.protocol/ops]] goes to BareSpar, and any other without a method is
  answered `:unavailable`."
  (fn [_ctx req] (:op req)))

(defn- outside
  "The first of `rels` that is not a file path inside the project at `root`, or `nil`."
  [root rels]
  (first (remove #(paths/resolve-in root %) rels)))

(defn- getenv
  "The function that reads an environment variable for the server in `ctx`, `:getenv` in tests."
  [ctx]
  (or (:getenv ctx) #(System/getenv %)))

(defn- settings-now
  "The checked settings of the settings file named by `:config-file` in `ctx`, as it is now."
  [{:keys [config-file]}]
  (config/check (config/read-file config-file)))

(defmethod handle :config [ctx {:keys [id]}]
  (let [{:keys [config spar problems]} (settings-now ctx)]
    (p/reply id :ok {:config   config
                     :spar     (assoc spar :has-key (spar/key-ready? (getenv ctx) (get-in spar [:providers (:provider spar)])))
                     :problems (mapv config/problem-text problems)})))

(defn- settings-place
  "The folder and the name of the settings file `config-file`, as `[folder name]`."
  [config-file]
  [(str (fs/parent config-file)) (str (fs/file-name config-file))])

(defmethod handle :read-settings [{:keys [config-file]} {:keys [id]}]
  (p/reply id :ok {:file (if (fs/regular-file? config-file)
                           (apply files/read-file (settings-place config-file))
                           p/absent-file)}))

(defmethod handle :save-settings [{:keys [config-file]} {:keys [id text version]}]
  (let [[folder nm] (settings-place config-file)]
    (fs/create-dirs folder)
    (let [{:keys [conflict] new-version :version} (files/save! folder nm text version)]
      (if new-version
        (p/reply id :ok {:version new-version})
        (p/failure id :conflict (str "The settings file changed on disk since it was loaded."
                                     (when (= :absent conflict) " It no longer exists.")))))))

(defmethod handle :rename [{:keys [root]} {:keys [id from to version]}]
  (if-let [bad (outside root [from to])]
    (p/failure id :error (str "Not a file in this project: " bad))
    (let [{:keys [conflict exists] new-version :version} (files/rename! root from to version)]
      (cond
        new-version (p/reply id :ok {:version new-version})
        exists      (p/failure id :error (str to " already exists."))
        :else       (p/failure id :conflict (str from " changed on disk since it was loaded."
                                                 (when (= :absent conflict) " It no longer exists.")))))))

(defmethod handle :delete [{:keys [root]} {:keys [id path files known]}]
  (if-let [bad (outside root (into [path] files))]
    (p/failure id :error (str "Not a file or folder in this project: " bad))
    (let [{:keys [deleted absent linked unlisted conflict]} (files/delete! root path files known)]
      (cond
        deleted  (p/reply id :ok {})
        absent   (p/failure id :error (str "Nothing is at " path "."))
        linked   (p/failure id :error (str path " is a link, or its name differs in case from the one on disk."
                                           " Delete it outside the editor."))
        unlisted (p/failure id :error (str (if (= [path] unlisted)
                                                 (str "BareEdit does not show " path ".")
                                                 (str path " holds files BareEdit does not show, such as "
                                                      (first unlisted) "."))
                                               " Delete it outside the editor."))
        :else    (p/failure id :conflict (str conflict " changed on disk since it was loaded, or is gone."))))))

(defmethod handle :project [{:keys [root]} {:keys [id]}]
  (p/reply id :ok {:name (str (fs/file-name root))}))

(defn- shown
  "The rules of the folders git ignores that the checked settings `checked` show.
  They are named under `:files :show`."
  [checked]
  (folders/rules (:show (:files checked))))

(defmethod handle :paths [{:keys [root] :as ctx} {:keys [id]}]
  (p/reply id :ok (select-keys (files/listing root (shown (settings-now ctx))) [:paths :unreadable])))

(defmethod handle :read [{:keys [root]} {:keys [id known] rels :paths}]
  (if-let [bad (outside root rels)]
    (p/failure id :error (str "Not a file in this project: " bad))
    (p/reply id :ok {:files (into {} (for [rel rels]
                                       [rel (p/unless-known (get known rel) (files/read-file root rel))]))})))

(defmethod handle :save [{:keys [root]} {:keys [id path text version]}]
  (if (outside root [path])
    (p/failure id :error (str "Not a file in this project: " path))
    (let [{:keys [conflict] new-version :version} (files/save! root path text version)]
      (if new-version
        (p/reply id :ok {:version new-version})
        (p/failure id :conflict (str path " changed on disk since it was loaded."
                                     (when (= :absent conflict) " It no longer exists.")))))))

(defmethod handle :git/changes [{:keys [root] :as ctx} {:keys [id]}]
  (let [never-send (:never-send (:spar (settings-now ctx)))
        {:keys [unavailable] :as found} (files/changes root #(privacy/never-send never-send %))]
    (if unavailable
      (p/failure id :unavailable unavailable)
      (p/reply id :ok found))))

(defmethod handle :search [{:keys [root] :as ctx} {:keys [id query]}]
  (let [{:keys [problem] :as answer} (search/search query (files/texts root (shown (settings-now ctx))))]
    (if problem
      (p/failure id :error problem)
      (p/reply id :ok answer))))

;; ── The REPL ───────────────────────────────────────────────────────────────
;; A REPL operation answers later, through the connection's `:reply!`, so its method
;; returns nil. Each request in flight is known by its channel and id, because an id is
;; unique only within one page, and each channel has its own nREPL sessions.

(defn- repl-request!
  "Sends `msg` to the REPL session `kind` for the request `id` from the connection in `ctx`.
  The reply is `(->reply msgs)`, where `->reply` folds nREPL's messages, when the REPL is
  done. Returns `nil`, since the reply comes later."
  [{:keys [repl reply! channel]} kind id msg ->reply]
  (nrepl/request! repl {:channel channel :kind kind :request-id id} msg
                  (fn [{:keys [msgs failure] :as result}]
                    (reply! (if failure
                              (apply p/failure id (repl/failure-reply result))
                              (assoc (->reply msgs) :id id)))))
  nil)

(defn- evaluate
  "Evaluates the request `req` from the connection in `ctx` in the session of its file.
  `->msg` builds the nREPL message from the request and the session kind. An optional
  `:timeout`, in milliseconds, interrupts the evaluation when it runs longer."
  [{:keys [repl channel] :as ctx} {:keys [id path timeout] :as req} ->msg]
  (let [kind (p/kind-for path)]
    (cond
      (outside (:root ctx) [path]) (p/failure id :error (str "Not a file in this project: " path))
      (nil? kind)                  (p/failure id :error (str path " is not a Clojure or ClojureScript file."))
      :else                        (do (when (pos-int? timeout)
                                         (future (Thread/sleep (long timeout))
                                                 (nrepl/interrupt! repl channel id (fn [_] nil))))
                                       (repl-request! ctx kind id (->msg req kind) (get-in repl/kinds [kind :fold]))))))

(defmethod handle :eval      [ctx req] (evaluate ctx req repl/eval-message))
(defmethod handle :load-file [ctx req] (evaluate ctx req repl/load-file-message))

(defmethod handle :completions [ctx {:keys [id prefix ns]}]
  ;; the browser asks only for .clj and .cljc files; a .cljs file completes from its words
  (repl-request! ctx :clj id {"op" "completions" "prefix" prefix "ns" (or ns "user")} repl/fold-completions))

(defmethod handle :lookup [ctx {:keys [id path sym ns]}]
  (or (when (= :cljs (p/kind-for path))
        (p/failure id :unavailable "Docs are available for Clojure only."))
      (repl-request! ctx :clj id {"op" "lookup" "sym" sym "ns" (or ns "user")} repl/fold-lookup)))

(defmethod handle :dependencies [_ctx {:keys [id]}]
  (p/reply id :ok {:dependencies [{:dependency/path "src/fake/file.cljs"
                                    :dependency/ns "fake.file"
                                    :dependency/line 3
                                    :dependency/col 3}]}))

(defmethod handle :interrupt [{:keys [repl reply! channel]} {:keys [id] eval-id :eval}]
  ;; an evaluation that already finished is not in flight, and nothing happens
  (when-not (nrepl/interrupt! repl channel eval-id
                              (fn [{:keys [msgs failure] :as result}]
                                (reply! (if failure
                                          (apply p/failure id (repl/failure-reply result))
                                          (assoc (repl/fold-interrupt msgs (repl/interrupt-warning result))
                                                 :id id)))))
    (p/reply id :ok)))


;; ── BareSpar ───────────────────────────────────────────────────────────────
;; Every operation that bare-edit.spar.protocol/ops lists goes to BareSpar, see
;; bare-edit.spar.server.

(def ^:private spend-lock
  "The lock each spend is added to a usage file under.
  So the lines of calls that end together never mix."
  (Object.))

(defn record-spend!
  "Adds the spend `spend` to the end of the usage file `file`, as one line.
  The line is [[bare-edit.spar.spend/line]]. A write that fails prints a warning and throws
  nothing, since the call it records was already answered."
  [file spend]
  (try
    (locking spend-lock
      (fs/create-dirs (fs/parent file))
      (spit (str file) (spend/line spend) :append true))
    (catch Exception e
      (binding [*out* *err*]
        (println (str "Could not record a call's spend in " file ": " (ex-message e)))))))

(defn- spar-context
  "The context BareSpar answers the request from the connection in `ctx` with.
  See [[bare-edit.spar.server]]."
  [{:keys [root channel reply! config-file] :as ctx}]
  (let [checked (settings-now ctx)]
    {:page     channel
     :settings (:spar checked)
     :reply!   (fn [id status extra] (reply! (p/reply id status extra)))
     :event!   (fn [kind m] (reply! (p/event kind m)))
     :resolve  #(paths/resolve-in root %)
     :paths    #(:paths (files/listing root (shown checked)))
     :getenv   (getenv ctx)
     :record!  #(record-spend! (config/usage-file config-file) %)}))

(defmethod handle :default [ctx {:keys [id op] :as req}]
  ;; BareSpar answers through :reply!, so nothing is returned to answer with
  (if (contains? sp/ops op)
    (do (spar/handle (:spar ctx) (spar-context ctx) req) nil)
    (p/failure id :unavailable (str "Operation " op " is not available yet."))))

(defn respond
  "The reply to `text`, one incoming frame, or `nil` when there is nothing to answer now.
  A malformed request, or one that throws, is answered `:error`. A REPL operation answers
  later. `ctx` is passed on to [[handle]]."
  [ctx text]
  (let [msg (p/decode text)]
    (when (and (map? msg) (int? (:id msg)))
      (if-let [problems (p/request-problems msg)]
        (p/failure (:id msg) :error (str/join " " problems))
        (try (handle ctx msg)
             (catch Exception e
               (p/failure (:id msg) :error (str "Operation " (:op msg) " failed: "
                                                (or (ex-message e) (.getName (class e)))))))))))

;; ── Security ───────────────────────────────────────────────────────────────

(defn new-token
  "A new random token of 24 bytes, as hex, which the editor page must present."
  []
  (let [bytes (byte-array 24)]
    (.nextBytes (SecureRandom.) bytes)
    (apply str (map #(format "%02x" %) bytes))))

(defn- same-token?
  "Whether the strings `a` and `b` are equal, compared in constant time."
  [a b]
  (and (string? a) (string? b)
       (MessageDigest/isEqual (.getBytes ^String a "UTF-8") (.getBytes ^String b "UTF-8"))))

(defn- query-param
  "The value of the parameter `k` in the URL query string `query`, or `nil`."
  [query k]
  (some (fn [pair] (let [[pk v] (str/split pair #"=" 2)] (when (= pk k) v)))
        (some-> query (str/split #"&"))))

(defn allowed?
  "Whether the WebSocket request `req` may connect, given the server's `:port` and `:token`.
  It must come from the editor's own page and carry the startup token in its URL."
  [{:keys [port token]} {:keys [headers query-string]}]
  (and (= (get headers "origin") (str "http://127.0.0.1:" port))
       (same-token? token (query-param query-string "token"))))

;; ── HTTP ────────────────────────────────────────────────────────────────────

(def ^:private content-types
  "The content type of each file extension the page uses."
  {"html" "text/html; charset=utf-8" "js" "text/javascript" "css" "text/css"
   "map" "application/json" "svg" "image/svg+xml" "png" "image/png"})

(defn- attribute-text
  "The string `s` escaped to stand as an HTML attribute value between double quotes."
  [s]
  (str/escape s {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;" \' "&#39;"}))

(defn page-with-config
  "The page `html` with the look and feel `config` on its `html` element.
  It is `data-config`, `config` as EDN."
  [html config]
  (str/replace-first html "<html" (str "<html data-config=\"" (attribute-text (pr-str config)) "\"")))

(defn- static
  "The response for the file `uri` names under `public/` on the classpath, never cached, or `nil`."
  [uri]
  (let [path (subs uri 1)]
    (when-let [res (and (not (str/includes? path "..")) (io/resource (str "public/" path)))]
      {:status 200
       :headers {"Content-Type" (get content-types (last (str/split path #"\.")) "application/octet-stream")
                 "Cache-Control" "no-store"}
       :body (io/input-stream res)})))

(defn- page-response
  "The response for the page, `index.html` with the look and feel of the file `config-file`."
  [config-file]
  {:status 200
   :headers {"Content-Type" (get content-types "html") "Cache-Control" "no-store"}
   :body (page-with-config (slurp (io/resource "public/index.html"))
                           (:config (config/check (config/read-file config-file))))})

;; ── Pages ───────────────────────────────────────────────────────────────────

(defn pages-after
  "The `pages` value after the event `[kind ch]`, where `kind` is `:open` or `:close`.
  `ch` is the page's channel. `pages` is `{:open :closes}`: the open channels, and how many
  times the last one closed."
  [pages [kind ch]]
  (case kind
    :open  (update pages :open conj ch)
    :close (let [pages (update pages :open disj ch)]
             (cond-> pages (empty? (:open pages)) (update :closes inc)))))

(defn- page-closed!
  "Records that the page on the channel `ch` closed, in the `:pages` atom of `ctx`.
  After the last one, `:stopping` is delivered after `:close-wait-ms`, unless a page opened."
  [{:keys [pages close-wait-ms stopping]} ch]
  (let [{:keys [open closes]} (swap! pages pages-after [:close ch])]
    (when (empty? open)
      (future
        (Thread/sleep (long close-wait-ms))
        (let [now @pages]
          (when (and (empty? (:open now)) (= closes (:closes now)))
            (deliver stopping :last-page-closed)))))))

(defn- ws-handler
  "Accepts the WebSocket request `req` when [[allowed?]] by `ctx`, and answers each frame.
  When the connection closes, its work is dropped, see [[page-closed!]]."
  [ctx req]
  (if-not (allowed? ctx req)
    {:status 403 :body "Forbidden"}
    (hk/as-channel req
      {:on-open    (fn [ch] (swap! (:pages ctx) pages-after [:open ch]))
       :on-receive (fn [ch text]
                     (let [reply! #(hk/send! ch (p/encode %))]
                       (some-> (respond (assoc ctx :channel ch :reply! reply!) text) reply!)))
       :on-close   (fn [ch _status]
                     (nrepl/forget-channel! (:repl ctx) ch)
                     (spar/close! (:spar ctx) ch)
                     (page-closed! ctx ch))})))

(defn- app
  "The Ring handler for the server, which serves the WebSocket and the page's files.
  `ctx` is a promise of the context, delivered once the port is known."
  [ctx]
  (fn [{:keys [uri request-method] :as req}]
    (cond
      (= uri "/ws")              (ws-handler @ctx req)
      (= uri "/")                (page-response (:config-file @ctx))
      (= request-method :get)    (or (static uri) {:status 404 :body "Not found"})
      :else                      {:status 405 :body "Method not allowed"})))

;; ── Lifecycle ───────────────────────────────────────────────────────────────

(defn start!
  "Starts the server for the project at `:root` in `opts`, on `127.0.0.1` and a free port.
  `opts` may give `:build`, `:config-file`, `:close-wait-ms`, and for tests `:getenv`.
  Returns the context: `opts` with the canonical `:root`, `:port`, `:token`, `:repl`,
  `:spar`, `:url`, `:stop`, and the places `:pages`, an atom of the open pages, and
  `:stopping`, a promise delivered once the last page has closed."
  [{:keys [root] :as opts}]
  (let [ctx    (promise)
        server (hk/run-server (app ctx) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        port   (hk/server-port server)
        token  (new-token)
        root   (str (fs/canonicalize root))
        client (nrepl/client root (:build opts))]
    (deliver ctx (assoc opts :root root :port port :token token :repl client
                            :config-file (or (:config-file opts) config/default-file)
                            :close-wait-ms (or (:close-wait-ms opts) p/close-wait-ms)
                            :pages (atom {:open #{} :closes 0})
                            :spar (spar/start)
                            :stopping (promise)))
    (assoc @ctx
           :url (str "http://127.0.0.1:" port "/?token=" token)
           :stop #(do (hk/server-stop! server) (nrepl/close! client)))))
