# Using BareEdit

The details behind the [README](../README.md).

## Keys

`Mod` is Cmd on macOS and Ctrl elsewhere. The command palette (`Mod-Shift-p` or `F1`) lists every command with its keys.

| Keys | Command |
|---|---|
| `Mod-Shift-p` or `F1` | Command palette: every command, with its keys |
| `Mod-p` | Go to file |
| `Mod-s` / `Mod-Alt-s` | Save / save all |
| `Mod-Shift-s` | Save and load the file into the REPL |
| `Mod-Enter` | Evaluate the form at the cursor |
| `Mod-Shift-Enter` | Evaluate the top-level form |
| `Mod-.` | Interrupt the evaluation |
| `F2` | Rename the file |
| `F12` | Go to the definition of the symbol at the cursor |
| `Mod-i` | Show the docs of the symbol at the cursor |
| `Mod-Alt-Enter` | Evaluate the file |
| `Alt-r` | Show or hide the results column |
| `Alt-w`, `Alt-[`, `Alt-]` | Close, previous and next tab |
| `Mod-f` | Find and replace in the file |
| `Mod-d` | Select the word at the cursor, then add its next occurrence |
| `Mod-Shift-f` | Find in the project |
| `F3` or `Mod-g`, `Shift-F3` or `Mod-Shift-g` | Next and previous match |
| `Ctrl-Space` | Show completions |

The keys for structural editing are in [Structural editing](#structural-editing).

## Evaluation

- **Evaluate form** (`Mod-Enter`) evaluates the selection, or else the form that ends at the cursor, or else the innermost form around it.
- **Evaluate top-level form** (`Mod-Shift-Enter`) evaluates the top-level form at the cursor. Inside a rich comment, `(comment ...)`, it evaluates the form inside the comment that holds the cursor, so the forms there run one by one. On the word `comment` it evaluates the whole comment.
- **Evaluate file** loads the text of the file, saved or not.
- **Save and load file** (`Mod-Shift-s`) saves a `.clj` or `.cljc` file and then loads it into the REPL, so the running code matches the file. It loads what was saved, and nothing when the save fails. A `.cljs` file needs only a save, since shadow-cljs reloads it.
- **Interrupt** (`Mod-.`) stops the newest evaluation that still runs. Without `-Djdk.attach.allowAttachSelf` on Java 20 and later, the session is freed but the code keeps running, and the editor says so.
- **Namespaces.** A form is evaluated in the namespace of its file's `ns` form, or in `user` when there is none (`cljs.user` in a `.cljs` file). An unloaded namespace gives a message in Clojure. In ClojureScript it is created empty, with no message.

## Results

Each evaluation gets an entry in the results column, newest first, with its output, its value and any error. Values are pretty-printed, and a long value is folded behind a button. A click on an entry's header goes to its code. In output and errors, a place in a project file, such as `core.clj:4` in `at demo.core/boom (core.clj:4)` or in a stack trace printed with `clojure.repl/pst`, is a link that opens the file at that line. A place outside the project, such as `Numbers.java:190`, stays text. **Clear results** and **Toggle results column** are in the palette.

## Completion, docs and definitions

In `.clj` and `.cljc` files, completions come from the REPL, with the kind and namespace of each, and **Show docs** shows the docs of the symbol at the cursor. Without a REPL, and in every other file, completion offers the words of the open file. `Ctrl-Space` shows completions on demand.

**Go to definition** (`F12`) opens the file where the symbol at the cursor is defined, at its line. It asks the REPL, so it works in `.clj` and `.cljc` files, for code that is loaded. A definition outside the project, such as in `clojure.core` or a library, is named in a message, since the editor opens project files only. So is a file that two project paths could be, such as `a/core.clj` under both `src` and `test`.

## ClojureScript

- `.cljs` files go to shadow-cljs, and `.cljc` files to the Clojure session.
- The editor uses the build whose watch runs. With several, start it with `--build`. Each browser tab keeps the build it started with.
- When no watch runs, no runtime is connected, or the watch stops, the result says so. The next evaluation reconnects.
- A ClojureScript evaluation cannot be interrupted, and docs are not available.
- Without a `.nrepl-port`, Clojure evaluations use shadow-cljs's own JVM.

## Several selections

**Select next occurrence** (`Mod-d`) selects the word at the cursor. Each press after adds the next occurrence of the selection as another selection, going round to the start of the file. Typing then changes them all at once. Escape keeps only one of them.

## Find

The find bar opens at the bottom of the editor, so it never covers the text. Selected text on one line becomes the query. `Mod-f` searches the open file and `Mod-Shift-f` the project. Pressing the other key switches, and keeps the query.

- **In the file**, every match is marked. Enter, the down arrow or `F3` selects the next, and Shift-Enter, the up arrow or `Shift-F3` the previous. The bar shows where you are, such as "3 of 14". The row below replaces the selected match, or every match at once. A regular expression's replacement can use `$1` for its first group.
- **In the project**, every file in the tree is searched as you type. The matches are grouped by file, with the query marked in each line. The arrow keys select a match and Enter opens it, or click one. `F3` and `Shift-F3` open the next and the previous. A click on a file's name folds its matches. The count is of lines, so a line with three matches counts once. The first 500 matching lines show. Opening the bar again searches again, and so does any change on disk that the editor sees, such as a save or a rename. Binary files, and files over 1 MB, are left out.
- **Match case**, **Whole word** and **Regular expression** change the query. A match never runs across lines. Escape closes the bar.
- The project search reads the files on disk, so unsaved changes are not searched.

## Files

- **The tree** lists the project's files. In a git repository, git decides which: the files `.gitignore` ignores are left out, except in the folders you name under `:files :show` in [Settings](#settings). Otherwise, and inside a shown folder, the editor skips the folders that tools generate, such as `.git`, `node_modules` and `target`. A folder that cannot be read is left out, and a warning names it.
- **New file** asks for a path, and the file is written at the first save. **Rename file** (`F2`) moves the open file. **Delete file or folder** asks for a path, starting from the open file, and lists what it deletes before you confirm. It is permanent, and it leaves alone a folder that holds files the tree does not show.
- **Changes on disk.** When the window gets focus, open files are checked. A file changed elsewhere reloads, or the editor asks whether to keep your changes or take the disk's.

## Languages

The file's extension decides how it is edited. Clojure files (`.clj`, `.cljs`, `.cljc`, `.edn`, `.bb`) get Clojure colours, indentation and structural editing. Markdown files (`.md`) get Markdown colours, and Enter continues a list. HTML (`.html`, `.htm`), CSS (`.css`), JSON (`.json`) and JavaScript (`.js`, `.mjs`, `.cjs`, `.jsx`) get their own colours and close their brackets, and HTML colours its `<style>` and `<script>` blocks as CSS and JavaScript. Any other file is plain text. The status bar names the language. Structural editing works in Clojure files only, and evaluation in `.clj`, `.cljc` and `.cljs` files.

## Structural editing

| Keys | Command |
|---|---|
| `Ctrl-Shift-0` / `Ctrl-Shift-9` | Slurp forward / backward |
| `Ctrl-Shift-]` / `Ctrl-Shift-[` | Barf forward / backward |
| `Alt-s` | Unwrap |
| `Ctrl-k` | Kill to end of form |
| `Alt-Up` / `Alt-Down` | Expand / shrink selection |
| `Mod-/` | Toggle comment |

**Reindent the current form** is in the palette. Enter and Tab indent the way clojure-mode does, following Tonsky's "Better Clojure Formatting".

## BareSpar: the assistants

BareSpar is BareEdit's sparring partner. It tests your work against the design principles of Clojure and pushes back, but it only proposes: you decide, and you make every change. It has four assistants that help you go from an idea to working code, each in a pane under the editor, where you chat with a model: one for an exploration, one for a spec, one for a plan, and one for the code. The first three each write a document with you. The coding assistant answers questions about your code. Each is started from the command palette, and one is open at a time: **Exit assistant** ends whichever is open, so run it before you start another.

**The principles.** Every assistant measures the work against the design principles of Clojure: Simplicity, Decomplecting, Values not places, Composition over inheritance, Transparency, Epochal time, and Data over functions over macros. Each call starts with them, with what each means and what to watch for at that stage: in an exploration, a spec, a plan or code. A point of a review names one of them, or a practice of the stage, such as Hammock in an exploration or Recipe in a plan, and a suggestion in the chat names the principle it serves, when one is at stake. Review whole document ends with each principle: `✓` it holds, `○` a concern, or `◇` bent on purpose. A concern keeps the document from done, as an open check does. To bend a principle, write the choice and its reason in the document's Decisions: the next review marks it `◇`, and it counts as done, since it is your decision. In code, a comment with the reason does the same, and the point is not raised again.

**The key.** The assistants call the API of the provider that the settings name, Anthropic by default, with your own key. BareEdit reads the key from the environment variable that the provider's entry names, `ANTHROPIC_API_KEY` by default, when it starts. Get a key from the provider, such as the Anthropic Console, set the variable in the shell you start `bareedit` from, then start it. A local server, such as Ollama, needs no key. See [Settings](#settings) for the providers. The key is never written to a file or sent to the browser. Without it, the commands are still there, and the pane says how to set it.

**Chatting.** Type in the box at the bottom of the pane. `Enter` sends, `Shift-Enter` starts a new line, `Esc` stops a reply, and `↑` in an empty box brings back your last message. A message typed while a reply runs waits until it ends. Messages that wait go as one turn, except `advice`, which is a turn of its own. A message that cannot be sent, such as when BareEdit is not connected, is put back in the box. With a message waiting, **Exit assistant** and `discard` keep the session open for it.

**Suggestions.** A change the model proposes is a suggestion. It shows in the pane with its number, and in the file in place: new text in a tinted block, old text struck through. Nothing is written until you accept. A suggestion whose text you edit, or whose file changes on disk, becomes stale, and is shown as such. A point of a review that has no edit marks a place and says something about it.

**What you can type.** These words mean something to the pane. Anything else you type goes to the model, so "yes, but shorter" is part of the chat. Numbers may also be written as `#4` or `4, 5`.

| Typed | What it does | Where |
|---|---|---|
| `yes`, `no` | answers the suggestion of the latest reply, and the chat goes on from there | every assistant |
| `yes 12 14`, `no 12` | answers those suggestions. `no` on a point of a review of code dismisses it. A blind spot takes `dismiss` or `talk` instead | every assistant |
| `yes all`, `no all` | answers the points of the latest review, exit check or skeleton | every assistant |
| `no stale` | rejects every suggestion that an edit has made stale | every assistant |
| `dismiss all`, `dismiss 4 5` | dismisses every open blind spot, or those, see Blind spots under [BareSpar](#barespar-the-assistants) | exploration, spec, plan |
| `talk 4`, `talk 4: your answer` | talks about blind spot 4, with your answer when you give one, and closes it | exploration, spec, plan |
| `pending` | lists the suggestions still open | every assistant |
| `read path`, `forget path`, `files` | lets the model read a file of the project too, stops it, lists them | every assistant |
| `request` | shows the last request exactly as it was sent | every assistant |
| `principles` | lists the design principles, with what to watch for at this stage, and its practices. **Show the design principles** in the palette does the same | every assistant |
| `discard` | after the question at exit, until you send a message: rejects what is open and exits, stopping a reply that runs | every assistant |
| `more`, `less` | a more specific or a more general answer, see [Levels](#writing-code-with-the-assistant) | coding |
| `callers` | sends up to five places that call the var you ask about with your next message | coding |
| `new` | starts a new thread | coding |
| `review`, `review file`, `review changes` | reviews the code you ask about, its file, or what changed since the last commit | coding |
| `review bugs`, `lenses` | reviews through one lens, lists the lenses | coding |
| `advice 3` | asks for help with point 3 of a review, in a new thread on its code | coding |
| `send` | shares your last failed evaluation | coding |

**What is sent.** Each assistant sends a fixed set of things with every message, listed in its section, and the files you named with `read`, and nothing else of the project. Each call is one snapshot: a file open in a tab is sent as it shows, unsaved edits included, and any other file as it is on disk. In a chat, the earlier messages are sent as they were, so the API can read them from its cache, and only a chat's messages are cached, since nothing else reads them back: a document or file the model has seen is sent as the same as its last copy, or as the changes to it when they are small. Files that match `:never-send` in [Settings](#settings), such as `.env`, `*.pem` or `id_rsa*`, are never sent, also not with `read`. A pattern matches the file's name in any letter case, and a file you name with `read` is checked by the file it leads to as well, so a symlink with another name does not carry it.

**Pace.** The model steps back every few replies. After four replies without one, the next is a reflection on where the document stands, or a choice of where to go next, so you can gather your thoughts and pick the direction. The model first sketches the whole document, then goes into detail where a wrong guess would cost the most: in an exploration, the problem, who has it and the alternatives come before the assumption that could sink the idea.

**The map** at the top of the pane shows each section of the document: `✓` filled, `○` empty, or `–` not needed. Write only "Not needed." in a section that does not apply, and the review counts it as done on purpose. After Review whole document, the map also shows how many of the readiness checks held then, such as `5/8 checks`.

**Blind spots.** **Find blind spots**, in the palette of the exploration, spec and plan assistants, names what the document never touches, such as concurrency or undo in a spec, or rollout in a plan. A blind spot is not a fault: you only need to know it is there. Each run names at most three, the ones that would cost most, under BLIND SPOTS, with what is missing and one question. Answer each:

- `dismiss 4`, or `dismiss all`: you know, and leave it. A line such as `- Concurrency: dismissed` goes into the document's Blind spots section, and later runs, in this session or another, skip that area.
- `talk 4`: it goes into the chat as your message, and is no longer open. The pane shows it as discussed, and one you dismissed as dismissed. Put your answer after a colon, such as `talk 4: one user at a time`, and it goes along. When it cannot be sent, the blind spot stays open and your line is back in the box.

Blind spots you have not answered come back first: a run with three still open sends nothing and says so, and a run with one open looks for two more. When nothing is left worth naming, the run says so. Every document ends with the Blind spots section. One without it gets it at its end on the first run, and the assistants' own edits never touch it.

**The bar** under the pane shows the document's path, when there is one, how many suggestions are open, and what the session cost so far, such as `48k in, 6k out · ~$0.41`. The `–` button folds the pane to its bar, and `+` brings it back.

**The usage file.** Each call to a model adds one line to `usage.edn`, next to the settings file, so `~/.config/bareedit/usage.edn` by default. The line is an EDN map of when the call was made, the assistant and the kind of call, the provider entry's name, the model asked for and the one that answered, the entry's options, the tokens of each kind, and how the reply ended. It holds no prompt, code or file name. A call that was stopped is recorded, since it still cost tokens, and one that failed before any reply is not. The file only grows. Delete it whenever you like: the next call starts a new one.

Run `bareedit --usage` to see what the file holds, or `bb usage` in a clone of BareEdit. It prints a line for each assistant, kind of call and model that answered: the calls, the input tokens, the share of them read from the cache, the output tokens and the cost. The cost is at the prices in the settings now, and a `+` marks a cost that leaves out tokens with no price. It also counts the pauses between the chat calls of each assistant: under 5 minutes, 5 minutes to an hour, and over an hour, which tell whether the 5-minute or the 1-hour cache pays. The calls of one assistant are counted as one chat, so the pauses are approximate.

## Exploring an idea

The exploration assistant helps you think an idea through before you build it. What you find goes into an exploration document, a Markdown file with fixed sections: the idea as first stated, the problem, who has it, assumptions, alternatives, unknowns, tensions, decisions, parked ideas and open questions. You lead. The model asks, restates and widens, one question at a time, and challenges the idea when you ask it to, for example with "challenge this".

**The commands**, in the command palette:

- **Start exploration assistant** opens the pane. When the open tab holds an exploration, it continues that one, and a note says so. The chat starts again from the document. Otherwise it asks for the path of a new one, `docs/exploration.md` by default, and writes it. To start a second exploration, open another tab first.
- **Suggest next step** asks the model where to go next, as if you typed it.
- **Review changes** reviews what changed since the last review, and **Review whole document** reviews all of it, ending with a checklist: each check holds (`✓`) or is open (`○`), then each principle, and the verdict follows from them. It is information for you. Nothing closes or blocks the document.
- **Find blind spots** names up to three areas the document never touches, see Blind spots under [BareSpar](#barespar-the-assistants).
- **Exit assistant** first asks what the chat found that the document lacks, then closes the pane. The chat is gone after that. Only the document stays.

**What is sent:** the document and the chat so far.

## Writing a spec

The spec assistant works as the exploration assistant does, with the same commands. Only the document differs. A spec has these sections: purpose, scope and non-goals, glossary, data, behaviour, failure modes, decisions, acceptance and open questions. The model first judges how big the change is, and sketches the sections that matter for it, drafting what you already said as suggestions. Then it goes into detail one question at a time. It asks for example values of the data before the behaviour, asks what a vague word means here, and suggests each choice for Decisions with its reason and the options rejected.

**The commands** are **Start spec assistant**, `docs/spec.md` by default, and **Exit assistant**, with Suggest next step, Review changes and Review whole document.

**From an exploration.** When the open tab holds an exploration as you run Start spec assistant, the new spec starts from it. A note says so, the model reads the exploration as if you typed `read`, and one call proposes what fills the spec from what the exploration settled: the purpose, the non-goals from parked ideas, failure modes from the unknowns, the decisions and the open questions. These come all at once, under SKELETON, and you answer them with `yes all`, `no all` or by number. When the tab holds neither a spec nor an exploration, the note says the spec starts empty, and the chat begins with the purpose.

If that first call fails or is stopped, ask in the chat, for example "fill the spec from the exploration". The model still reads it.

**Done** is your call. Review whole document checks that no section is empty, Behaviour has no vague words, each Glossary word has one meaning, Data has example values, each part of Behaviour has an Acceptance statement, each failure mode says what happens then, each decision has its reason and the options rejected, and each open question left is marked as an accepted risk.

**What is sent:** the spec and the chat so far.

## Writing a plan

The plan assistant helps you write a recipe for building from a spec: what you need, and the steps in the order you build them. You write the plan, and the assistant guides. It works as the spec assistant does, with the same commands. A plan has three sections: Goal, what you have when it is done; Ingredients, under three subheadings, Libraries, Code to reuse and New; and Steps. Each step is a list item: its number and a name that says what to do, in bold, its status in brackets, `open`, `doing` or `done`, then a line that says how to check it is done:

```markdown
- **2. Save a document** (open)
  Check: save, change the file outside, save again, and see the conflict.
```

A step written another way is not read as a step. The current step is the first one marked `doing`, else the first one marked `open`.

**How a session goes.** When the open tab holds a spec as you start, the assistant reads it and names the building blocks the feature needs, in the chat, without writing them into the plan. It asks which you build first. You choose the order; it may suggest another, with its reason, but never asks you for yours. Then it works out each step with you, in your order: its ingredients and how to check it. How to build a step is left for when you start it, with the coding assistant.

**The commands** are **Start plan assistant**, `docs/plan.md` by default, and **Exit assistant**, with Suggest next step, Review changes and Review whole document.

**Done** is your call. Review whole document checks that every Acceptance statement of the spec is covered by a step, the first step runs end to end, each step says how to check it is done, each step can be built and checked in a session, and every ingredient is used by a step.

**What is sent:** the plan and the chat so far.

## Writing code with the assistant

The coding assistant answers questions about the code you are writing. It has no document of its own. Run **Start coding assistant** to open the pane, and **Exit assistant** to close it.

**Where it looks.** The coding assistant reads the spec at `docs/spec.md` and the plan at `docs/plan.md`, and only there. A spec or a plan at another path is not seen.

**What you ask about** is the selection, or else the top-level form at the cursor. Each var gets its own thread, which you keep as long as you ask about it, also after editing it. Type `new` to start a new thread.

**Levels.** A thread starts at Direction and climbs only when you ask. Type `more` for a more specific answer and `less` for a more general one:

| Level | What an answer holds |
|---|---|
| Direction | questions, what to consider, which principle is at stake |
| Data | example values in EDN: what goes in, what comes out, what is invalid |
| Shape | the steps, which functions in which namespace, their names, signatures and docstrings |
| Code | the solution |

Only at Code does an answer hold an edit to your file.

**Experiments.** The model may propose a form to try. The pane says what it finds out, and `yes` opens a dialog with its whole code, and only Run runs it, in a scratch namespace. In Clojure each run has a namespace of its own, removed when it stops, so an experiment never sees what an earlier one defined. A ClojureScript REPL cannot remove a namespace, so there the runs about a file share one. Cancel, or Escape, leaves it pending, and `no` skips it. Its result goes with your next message. It runs in your REPL with your rights on this machine, so it can do anything your own code can. Read it before you run it: the warnings are a reading of the text, not a guarantee. They say when it may read or write a file, reach the network, read the environment, run a program, or evaluate code it builds. An experiment that names a file matching `:never-send` is refused, since its result would carry the file to the model. Below Code, an experiment that defines something is refused too, and a note says so. When one of your own evaluations fails, type `send` to share it.

**Review this** reviews the code you ask about, as `review` does. Its points mark places in the code and have no edit. See [What you can type](#barespar-the-assistants) for the other scopes and the lenses.

**What next** compares the plan with the code. It reads the spec's Acceptance section and an outline of the project: each namespace with its public functions and its tests. When the current step looks done, it proposes marking it `(done)` in the plan, which `yes` accepts with the plan open in a tab. If you edit that step before you answer, the proposal becomes stale. Then it names the next step and why. Without a plan, it says how to make one.

**What is sent:** the code you ask about and its file, the project's dependency files, the spec, the plan's current step, the signatures of the project functions the code uses, and the chat of the thread. A review also sends up to five places that call the var, and so does your next message after `callers`.

## Settings

Run **Open settings** from the command palette. It opens the settings file, `~/.config/bareedit/config.edn`, one for every project, with every setting and its default value as a comment. Saving applies it at once. A file you already have keeps its text when BareEdit gains a setting or changes a default: [default-config.edn](default-config.edn) holds the text a new file gets, so you can copy what you need from it.

- **`:preset`** is the colour theme: `default`, `ocean`, `forest`, `sunset`, `neo-brutalist`, `aurora`, `mono-ai` or `warm-mineral`. Each has light and dark colours, and the system setting picks between them.
- **`:ui-font-size`** scales the whole interface, keeping each part's size relative to the others. Without it, the browser's default is used, normally 16.
- **`:font-family`** is the font of the code, in the editor, the results column and the assistant's pane.
- **`:editor-font-size`** is the size of the code in the editor, in pixels, and of the text in the assistant's pane. It does not follow `:ui-font-size`. Earlier versions called it `:font-size`. That name still works, with a warning that asks you to rename it.
- **`:results-font-size`** is the size of the results column, in pixels, such as a smaller one to fit more on a line. Without it, the results take `:editor-font-size`.
- **`:ruler`** is the column of the guide line, from 40 to 200, or `false` for none. It is 80 by default. Long lines still wrap at the window's edge.
- **`:files`** holds `:show`, the folders git ignores whose files the file list, Find and the assistants show anyway, such as `["drafts"]`. A name or path matches wherever it is in the project, at whole folders, so `"drafts"` also shows `blog/drafts`. One that starts with `./` matches only at the root, so `"./drafts"` is only the `drafts` at the top. A `/` at the end changes nothing. Name the folder git ignores itself, not one inside it. Inside a shown folder, the folders tools generate are still skipped: `.git`, `node_modules`, `target`, `.cpcache`, `.shadow-cljs`, `.clj-kondo/.cache`, `.lsp/.cache` and `.calva/output-window`.
- **`:spar`** holds BareSpar's settings, for every assistant. `:providers` maps a name of your choice to a provider entry, and `:provider` names the entry the calls go to. Change `:provider` and save to switch the model from the next call. An entry holds:
  - `:adapter`, the way its API is spoken to. `:anthropic` is supported. The adapters for the Chat Completions API are experimental until they have been tried with real sessions: `:openai`, `:openrouter`, `:deepseek`, `:ollama`, `:lm-studio`, and `:openai-compatible` for any other server of that API, such as llama.cpp or vLLM, which needs its own `:url`. Their options are `:reasoning_effort` and `:temperature`, and a local server's talk limit is 30000 tokens unless the entry sets one. DeepSeek's efforts are `"none"`, `"low"`, `"high"` and `"max"`. Its API cannot hold a reply to a schema, so the schema goes in the prompt instead, and a reply of the wrong shape shows in the pane as one that could not be used. Run `deepseek-flash` with thinking off, at `"none"`: with thinking on, it often sends a blank reply. The example entry in a new settings file was tried on each kind of call, with `deepseek-v4-pro` for the chats, the skeleton and the reviews, and `deepseek-flash` for blind spots, the exit check and what next. For example, `"local" {:adapter :ollama :model "qwen3-coder:30b"}`, `"openai" {:adapter :openai :model "gpt-5" :key-env "OPENAI_API_KEY"}`, or `"deepseek" {:adapter :deepseek :model "deepseek-v4-pro" :key-env "DEEPSEEK_API_KEY"}`.
  - `:model`, the model to ask.
  - `:key-env`, the variable that holds your key. An entry without it sends no key.
  - `:options`, the adapter's own. For `:anthropic` they are `:effort`, `:cache-ttl`, and `:fallbacks`: a refusal is answered again by the API's default fallback model, unless it is `false`, as it must be for a model with no fallback, such as `"claude-haiku-5-5"`.
  - `:by-role`, a `:model` and options for one kind of call in every assistant, laid over the entry's own, such as `{:talk {:options {:effort "low"}}}`. The kinds are `:talk`, `:review`, `:review-changes`, `:exit-check`, `:skeleton`, `:blind-spots` and `:what-next`.
  - `:by-assistant`, the same for one assistant's kind of call, laid over `:by-role`, such as `{:coding {:talk {:model "claude-opus-5-5"}}}`. The most specific wins, so a `:model` or an `:effort` set in the entry covers only the kinds of call that neither map sets.

  The settings file says, for each kind of call, which model and effort it has by default and what a cheaper or a stronger choice did to it in tests. The defaults are the cheapest that held up: the exploration, spec and plan chats and the reviews on Opus 5.5, and the coding chat, the exit check, the skeleton, What next and blind spots on Sonnet 5.5. A kind of call on a model of its own costs no cache: only a chat's messages are cached, and a chat goes on with its own model. The `"anthropic"` entry has the prices of Opus 5.5, Sonnet 5.5 and Haiku 5.5; Haiku's are those of a prompt up to 100,000 tokens.
  - `:prices`, per model, for the cost line. A dated snapshot of the model, such as `gpt-5-2025-08-07` for `gpt-5`, is priced as the model.
  - `:url`, `:max-output`, `:talk-limit`, `:talk-drop` and `:diff-limit`, when you want them other than the adapter's. `:talk-limit` is the input tokens a chat may send before its oldest turns are left out: 100000, and 30000 for a local server. `:talk-drop` is the share of the earlier turns left out at once when it is reached, 0.5 by default, so the API rebuilds its cache less often. `:diff-limit` is the largest change to a document or file, as a share of its whole text, that a chat sends as the changes to the copy the model saw last. It is 0.5 by default, and 0 always sends the whole text, which may suit a small local model.

  The settings file also shows an example entry for OpenAI, commented out, tried on each kind of call but not measured for quality: the same choices on OpenAI's models, `gpt-6.3-astra` for the document chats and the reviews and `gpt-6.2-sol` for the rest. Its `:reasoning_effort` goes from `low` to `xhigh`.

  An entry named like a default one, such as `"anthropic"`, is laid over it, so you only set what differs. Its options, prices and options by kind of call are added to the default ones, down to each value: a price you set for one kind of token keeps the model's other default prices. `:never-send` holds the file patterns that are never sent. Since 0.8.0, settings under the old key `:assistant` are not read, and a warning asks you to rename it to `:spar`. Its old keys, such as `:model` and `:effort`, go into a provider entry. Each reply in the pane shows the model that answered, the call's options and where it went, and the cost line adds up each reply at its own prices.
- **`:syntax`** overrides the colours `:comment`, `:keyword`, `:string`, `:constant`, `:function`, `:type` and `:tag`, each a CSS colour, under `:light` and `:dark` apart.
- A wrong value, an unknown key or a wrong folder under `:show` is ignored, and a warning says so. The rest of the file still applies. After editing the file in another editor, switch back to the editor window: the settings are read again when the window gets focus.
