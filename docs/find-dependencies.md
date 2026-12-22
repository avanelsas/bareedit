# Find dependencies, mapped onto BareEdit

*Find dependencies* lists every caller of the function at the cursor, in source and test files, as clj-kondo resolves them. A first version, whose server answers with one made-up caller, was taken out before 0.15.0 (#153) and continues on the branch `find-dependencies`. This page maps the feature onto [the architecture](architecture.md): what that branch has, what changes, and what is new.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="assets/find_dependencies_darkmode.svg">
  <source media="(prefers-color-scheme: light)" srcset="assets/find_dependencies_lightmode.svg">
  <img alt="Find dependencies drawn over BareEdit's architecture, with the building blocks it leaves unchanged faded. In the browser, Shift-F12 runs the command, which asks a new editor/name-at for the defn at the cursor and sends a :dependencies request. On the server, handle :dependencies calls a new callers.clj, which reads deps.edn, runs clj-kondo and keeps the usages of a/f. The reply fills the state, the panel draws it per file, and clicking a caller opens its file at its line and column." src="assets/find_dependencies_lightmode.svg">
</picture>

Each building block of the architecture diagram keeps its place. Those the feature uses open up to show its parts, marked **done** (on the branch), **change** (exists, needs work) or **new**, and the rest are faded. The command decides, in the pure step, whether the cursor is on a `defn` head. If so it sends a request; otherwise it closes an open panel. The server does the slow, impure part: it reads `deps.edn`, runs clj-kondo once over the source and test paths, and keeps the usages of `a/f`. The reply becomes state, the panel draws it, and a click becomes an event that opens the file at the caller's line and column. The names `callers.clj` and `:open-caller` are suggestions.

## The data at each hop

The spec writes a caller with plain keys, `{:file :ns :line :col}`. In the code a caller is an entity, so its keys are qualified with `dependency`, as the branch already does. The shape is the same.

The request, from `editor/name-at`. The branch still sends `{:path :sym :ns}` for any symbol at the cursor.

```clojure
{:op :dependencies :id 42 :ns "a" :name "f"}
```

One usage, as clj-kondo's `:analysis :var-usages` gives it. Keep the usages whose `:to` is `a` and `:name` is `f`, and drop any without `:filename`.

```clojure
{:filename "src/b/core.clj" :from b.core :to a :name f :row 12 :col 3}
```

The reply. One `select-keys` and `rename-keys` pair turns a usage into a caller. `:missing`, a new optional key, names the folders not found, so the browser can show "Test folder not found".

```clojure
{:id 42 :status :ok
 :dependencies [{:dependency/path "src/b/core.clj" :dependency/ns "b.core"
                 :dependency/line 12 :dependency/col 3}
                {:dependency/path "src/c.clj"}]
 :missing #{:test}}
```

The state the panel draws. It is a value, kept as it came until the next run. The panel groups `found` by `:dependency/path` only when it draws it.

```clojure
{:dependencies {:dependencies/sym "a/f" :dependencies/found [...]}}
```

## The plan, by file

| # | Step | Files | Status |
|---|---|---|---|
| 1 | The command in the palette | `steps.cljs`, `commands`: "Find dependencies", Shift-F12 | done |
| 2 | Recognise the `defn` at the cursor | `editor.cljs`, a new `name-at` beside `symbol-at`, tested in `editor_test.cljs` | new |
| 3 | Stop, and close the panel, when it is not a `defn` head | `steps.cljs`, `run-command :find-dependencies`; today any symbol counts and nothing closes | change |
| 4 | Send `{:ns :name}` to the server | `protocol.cljc`, the `:dependencies` request keys; `steps.cljs`, `send` | change |
| 5 | Read the source and test paths | a new server namespace: `:paths` of `deps.edn` and `:extra-paths` of its `:test` alias, with defaults | new |
| 6 | Find the callers with clj-kondo | the same namespace: one run, then a pure filter and rename | new |
| 7 | Return the callers | `server.clj`, `handle :dependencies`, from a `future` through `:reply!` | change |
| 8 | The floating panel | `page.cljs`, `dependencies-view`, an `x-floating-panel` | done |
| 9 | Callers grouped per file, with placeholders | `page.cljs`, `dependencies-view`; "No callers.." when empty | change |
| 10 | A toast for each failure mode | `server.clj`, a failure or `:missing`; `steps.cljs`, `on-reply :dependencies` closes the panel on failure | change |
| 11 | Running it again replaces the list | `steps.cljs`, `on-reply` already replaces `:dependencies`; closing comes with step 3 | done |
| 12 | Click a caller to jump there | `page.cljs`, `:on-click`; `steps.cljs`, a new step; `open-at` and `[:goto]` learn a column | new |
| 13 | Close the panel | `steps.cljs`, `:close-dependencies` | done |
| 14 | Document it | `README.md`, `docs/usage.md`, and its `CHANGELOG.md` line | new |

## Where the spec and the code differ

- **How the server runs clj-kondo.** BareEdit runs clj-kondo only as a linter in development; the server does not use it yet. It can call the `clj-kondo` program on the PATH, which every user then has to install, or load it as a Babashka pod, which Babashka downloads once. Decide before step 6.
- **Plain keys or qualified keys.** The spec's caller is `{:file :ns :line :col}`; the project qualifies an entity's keys, and the branch uses `:dependency/path`, `/ns`, `/line` and `/col`. Keep the branch's keys: the spec's shape maps one to one.
- **`x-floating-pane` or `x-floating-panel`.** The spec names `x-floating-pane`; BareDOM's component, already used on the branch, is `x-floating-panel`. Read the spec's word as the panel.
- **The op's name.** Step 4 of the plan calls it `:find-dependencies`; that is the command's id, and the request's op is `:dependencies`. Keep both: one names the command, the other the question to the server.
- **A jump to a column.** The spec opens at line and column. `open-at`, `:buffer/goto` and the `[:goto line]` effect carry a line only. Give them an optional column, so Go to definition and search keep working with a line.
- **"File does not exist".** Opening a path that is gone sends a read, which the server answers as an absent file. The spec wants a toast and no tab. Check what the editor does with an absent file today before step 12.

## Pitfalls

- **clj-kondo's exit code is not failure.** It exits with 2 or 3 when the code it reads has warnings or errors, which is normal. The run has failed only when it cannot start, or returns no analysis.
- **It takes time.** A whole project can take seconds. Answer from a `future` through `:reply!`, as evaluation does, so the WebSocket keeps serving other requests meanwhile.
- **Paths stay in the project.** Paths in `deps.edn` can point anywhere, even `../other`. Pass on only those `paths/resolve-in` accepts, and report callers with project-relative paths.
- **The panel shows a value.** The list is not rebuilt when files change. A jump uses the listed line, even after edits above it, as the spec decides.
