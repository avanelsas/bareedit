# How BareEdit is put together

Everything that happens is one loop. An event goes into a pure step, which returns the new state and its effects as data. The page is drawn from the state, and the effects run afterwards. To add a feature, name its event, write its step, and give any new effect a runner. If it needs the disk, a REPL or a model, add a request that the server answers.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="assets/architecture_darkmode.svg">
  <source media="(prefers-color-scheme: light)" srcset="assets/architecture_lightmode.svg">
  <img alt="BareEdit's architecture: in the browser, events go through app/dispatch! into the pure steps/step, which returns a new state and effects; page.cljs and render.cljs draw the state, run-effect! runs the effects and sends requests over the WebSocket to server.clj, which answers through files, nrepl and config. BareSpar has a pure step of its own in the browser, reached through spar_host.cljs, and a server half that calls a model API." src="assets/architecture_lightmode.svg">
</picture>

The browser holds one state value and changes it in one place, the pure `step`. Effects are data until `run-effect!` carries them out. `[:send req]` crosses the WebSocket, and `server.clj` answers by `:op`. The reply, and any event the server pushes, such as a model's streamed answer, comes back as `[:message text]` through `dispatch!`. BareSpar, in purple, is a second pure step that BareEdit calls through `spar_host.cljs`. Its effects become changes to the editor's state.

## Follow one save

Mod-S touches every layer once, so it is the trip to learn first.

1. `app.cljs`, `on-keydown`, matches the key against `keys/key-index`, built from `steps/commands`, and calls `dispatch!` with `[:command {:id :save}]`.
2. `steps.cljs`, `step :command`, calls `run-command :save`, and `save-buffer` returns, as data, the effect `[:send {:op :save :path :text :version}]`. The request waits in `:pending` under its id.
3. `app.cljs`, `run-effect! :send`, encodes it with `protocol/encode` and sends it on the WebSocket.
4. `server.clj`, `handle :save`, checks that the path stays in the project. Then `files/save!` writes only if the file still has the version the browser loaded. It replies `{:version new}`, or a `:conflict` failure.
5. The reply arrives as `[:message text]`. `step :message` finds the pending request by its id, and `on-reply :save` stores the new version on the buffer.
6. The state atom changed, so its watch draws `page.cljs`, `page`, again, and `render.cljs` patches only what differs, such as the tab's unsaved mark.

## Where a feature goes

Change the files in the order given. The last one is where the test goes.

| To add | Change, in order | Notes |
|---|---|---|
| A command with a shortcut | `steps/commands` → `defmethod run-command` in `steps.cljs` → `steps_test.cljs` | An entry `{:id :label :keys :group}` puts it on the key map and in the palette. A command that only changes the text in CodeMirror goes to `editor.cljs`, which `editor/command?` recognises. |
| A reaction to a click or a typed value | the control in `page.cljs` sends `[:my-event …]` → `defmethod step :my-event` in `steps.cljs` → `steps_test.cljs` | Controls carry their event as data, as `:on-click [:my-event x]`. A listener that needs part of the DOM event, such as its key or value, reads it in `handlers.cljs`. |
| A new part of the page | its state key in `steps.cljs` → a pure view function in `page.cljs` → CSS in `resources/public/index.html` → `page_test.cljs` | Use a BareDOM component first, and ask BareDOM for what it lacks. Overlays and slots keep fixed positions in `page`, so the editor is never rebuilt. |
| Something impure in the browser | `steps/effect-kinds` → the step returns `[:my-effect …]` → `defmethod run-effect!` in `app.cljs` | Focus, scrolling, timers and toasts are effects. `start!` logs an error for a kind with no method. Add the kind to `after-sync` when it must run after the editor shows the new buffer. |
| Something only the server can do | `protocol/ops` → `defmethod handle` in `server.clj`, with the work in `files.clj`, `nrepl.clj` or a new namespace → the step sends it → `defmethod on-reply` in `steps.cljs` → `server_test.clj` and `steps_test.cljs` | The op names its request and reply keys in one place, and the server refuses a request that does not match them. The GitHub Pages demo refuses any op its stand-in server has no `reply` for; add one only if the demo should do it. |
| A new setting | `rules` in `config.clj` → `default-text` in `settings.cljs` → `bb default-config` → `config_test.clj` | The server checks the file against the rules and sends the result with `:config`. `bb cljs-test` fails until `docs/default-config.edn` matches. |
| Pure logic both sides need | a `.cljc` namespace in `src/shared` → its `_test.cljc` | It runs in Babashka and the browser, and its tests run in `bb test` and `bb cljs-test`. Pure logic only the browser needs goes in `src/app`, such as `model.cljc`, and is tested by `bb cljs-test`. |
| Something an assistant does | `spar/steps.cljs` → `spar/pane.cljs` → `spar/protocol.cljc` and `spar/server.clj` → recipes, prompts and schemas in `spar/resources` → `spar/test` | BareSpar reaches the editor only through the view it is given and the effects it returns, which `spar_host.cljs` turns into editor changes. `bb spar-boundary` fails if a BareSpar file requires an editor namespace. |

## Rules that keep the shape

- **Only `step` changes the state.** Nothing else writes to the atom. A change to the state is an event.
- **Effects are data.** A step never calls the network, the DOM or a timer. It returns the effect, and `app.cljs` runs it.
- **The page is a function.** `page.cljs` reads the state and returns hiccup. It holds nothing between renders.
- **The protocol is shared.** A request or reply key is named once, in `protocol.cljc`, which both sides require.
- **BareSpar stays apart.** It sees a view value and returns effects, and never requires an editor namespace.
- **Entities have qualified keys,** such as `:buffer/path` or `:suggestion/at`. The state, events, effects and messages keep plain keys.

Each namespace's docstring says what it holds, and [development.md](development.md#layout) lists the folders.

[find-dependencies.md](find-dependencies.md) shows one feature on this map: Find dependencies, as it is being built.
