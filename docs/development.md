# Developing BareEdit

How to build BareEdit from a clone and work on it. How to use it is in the [README](../README.md).

## Run from a clone

You need [Babashka](https://babashka.org), Java, the [Clojure CLI](https://clojure.org/guides/install_clojure) and Node with npm.

```sh
git clone https://github.com/avanelsas/bareedit.git
cd bareedit
npm ci
bb build
```

Then add an alias to `~/.zshrc` or `~/.bashrc`: `alias bareedit='bb --config /path/to/bareedit/bb.edn start'`.

## Tasks

| Task | Command |
|---|---|
| Server and shared tests (bb) | `bb test` |
| Browser and shared tests (Node) | `bb cljs-test` |
| Lint | `clj-kondo --lint src test spar dev github-pages-demo` |
| Check docstrings | `bb docstrings` |
| Check that BareSpar requires no editor namespace | `bb spar-boundary` |
| Print what the calls to a model spent, from `usage.edn` next to the settings file | `bb usage` |
| Write `docs/default-config.edn`, the text of a new settings file, after a default changes; `bb cljs-test` fails until it matches | `bb default-config` |
| Build the browser bundle | `bb build` |
| Build the jar, or install it in `~/.m2` | `bb jar`, `bb install` |
| Build the read-only demo for GitHub Pages into `target/github-pages-demo` | `bb github-pages-demo` |

## REPL

The server and the browser app run on different runtimes, so each needs its own REPL.

- **Server and shared code** (`src/server`, `src/shared`, and the same folders under `spar/src`) run on Babashka. Start its nREPL in the clone with `bb nrepl-server 0`. It picks a free port and writes it to `.nrepl-port`, where BareEdit finds it. It reads `bb.edn`, so `babashka.fs`, `babashka.process` and http-kit are there. A JVM nREPL started from `deps.edn` cannot load the server code, since that file is only for the browser build.
- **Server code that reloads itself**: `bb dev` starts the editor on the clone with an nREPL server in the same process, and reloads each `.clj` or `.cljc` file under `src/server`, `src/shared`, `spar/src/server` and `spar/src/shared` when it is saved. The editor's own REPL then evaluates in the running server. A value captured when the server started, such as its routes or a `defonce`, keeps its old version until a restart, and so does a `defmethod` that was deleted. When `.nrepl-port` already exists, the editor's REPL uses that one instead.
- **Browser code** (`src/app`, `src/shared`, and the same folders under `spar/src`) is ClojureScript. Run `npx shadow-cljs watch app`. It writes the bundle to `resources/public/js`, which `bb start` serves, so the editor started from the clone is the JavaScript runtime that connects, and reloads each change.

## Layout

How the pieces work together, and which files a new feature touches, is in [architecture.md](architecture.md).

- `src/server` holds the Babashka server.
- `src/app` holds the browser app.
- `src/shared` holds the protocol that both use.
- `test` holds the tests. `bb test` runs every `_test.clj` and `_test.cljc` file in the folders its task in `bb.edn` puts on the classpath, found by its name, except those `bare-edit.test-runner/browser-only` names, which test browser code and run in `bb cljs-test`.
- `spar` holds BareSpar, the four assistants and what they share: its code in `spar/src/app`, `spar/src/server` and `spar/src/shared`, its recipes, prompts and schemas in `spar/resources`, and its tests in `spar/test`. Each build reads the `spar` folder of its own source paths.
- `github-pages-demo` holds the read-only demo. It runs the browser app with a stand-in for the server, and it is not part of the editor.

## Releases

How to make a release is in [releasing.md](releasing.md).
