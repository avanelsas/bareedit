(ns bare-edit.dev
  "Runs BareEdit on this clone with the server code reloaded as it changes.
  Run it with `bb dev`. The server, an nREPL server and a watcher share one process, so a
  saved `.clj` or `.cljc` file under the server and shared folders is reloaded into the
  running server, and the editor's own REPL evaluates in it too. A value captured when the
  server started, such as its routes or a `defonce`, keeps its old version until a restart."
  (:require [babashka.fs :as fs]
            [babashka.nrepl.server :as nrepl-server]
            [bare-edit.main :as main]
            [bare-edit.server :as server]
            [clojure.string :as str]))

(def watched
  "The folders whose Clojure files are reloaded when they change."
  ["src/server" "src/shared" "spar/src/server" "spar/src/shared"])

(def port-file
  "The file that names the port of the nREPL server the editor's REPL connects to."
  ".nrepl-port")

(def poll-ms
  "How often the watcher looks for changed files, in milliseconds."
  300)

(defn- clojure-files
  "The modification time of each `.clj` and `.cljc` file in [[watched]], by its path."
  []
  (into {} (for [dir watched
                 :when (fs/directory? dir)
                 f (fs/glob dir "**.{clj,cljc}")]
             [(str f) (fs/file-time->millis (fs/last-modified-time f))])))

(defn changed
  "The paths in `now` whose time differs from the one in `seen`, so new files count too.
  Both map a path to its modification time."
  [seen now]
  (for [[path t] now :when (not= t (get seen path))] path))

(defn ns-of
  "The namespace that the Clojure source `text` declares in its first form, or `nil`.
  The form is read as `:clj`, so metadata, comments and reader conditionals do not count."
  [text]
  (let [form (try (read {:read-cond :allow :features #{:clj} :eof nil}
                        (java.io.PushbackReader. (java.io.StringReader. text)))
                  (catch Exception _ nil))]
    (when (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
      (second form))))

(defn- reload!
  "Loads the file `path` into its namespace and prints what happened.
  A load that fails keeps the namespace and its vars, so the next good load still reaches
  the code that holds them, such as the running server."
  [path]
  (if-let [ns-sym (ns-of (slurp path))]
    (try (load-file path)
         (println "Reloaded" ns-sym)
         (catch Throwable e
           (println "Failed to reload" ns-sym "from" path)
           (println " " (ex-message e))))
    (println "No namespace found in" path)))

(defn- watch!
  "Reloads each file in [[watched]] that changes, every [[poll-ms]], until the process ends."
  []
  (future
    (loop [seen (clojure-files)]
      (Thread/sleep (long poll-ms))
      (let [now (clojure-files)]
        (run! reload! (changed seen now))
        (recur now)))))

(defn- listening?
  "Whether a server answers on `port` on this machine."
  [port]
  (try (with-open [_ (java.net.Socket. "127.0.0.1" (int port))] true)
       (catch Exception _ false)))

(defn- live-port
  "The port in [[port-file]] when a server answers on it, or `nil`.
  A file left behind by a process that ended names no live port."
  []
  (when (fs/exists? port-file)
    (let [port (parse-long (str/trim (slurp port-file)))]
      (when (and port (listening? port)) port))))

(defn- start-nrepl!
  "Starts an nREPL server in this process and writes its port to [[port-file]].
  Returns a function that stops it and removes the file, or `nil` when a live REPL already
  answers on the port in that file, since it then serves this folder."
  []
  (if-let [port (live-port)]
    (do (println "An nREPL answers on port" port "from" (str port-file ",")
                 "so the editor's REPL uses that one, not this process.")
        nil)
    (let [srv  (nrepl-server/start-server! {:host "127.0.0.1" :port 0 :quiet true})
          port (.getLocalPort ^java.net.ServerSocket (:socket srv))]
      (spit port-file (str port))
      (println "nREPL on port" port)
      (fn [] (nrepl-server/stop-server! srv) (fs/delete-if-exists port-file)))))

(defn -main
  "Starts BareEdit on this clone, an nREPL server and the watcher, and opens the page.
  `args` may hold `--no-open`. It runs until the last browser tab on it has closed."
  [& args]
  (let [stop-nrepl (start-nrepl!)
        {:keys [url stopping stop]} (server/start! {:root "."})]
    ;; a hook, so the port file goes on Ctrl-C as well as when the last tab closes
    (when stop-nrepl (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable stop-nrepl)))
    (watch!)
    (println "BareEdit for this clone, reloading" (str/join ", " watched))
    (println url)
    (when-not (some #{"--no-open"} args)
      (main/open-browser! url))
    @stopping
    (println "The browser tab closed, so BareEdit stopped.")
    (stop)
    (System/exit 0)))
