# Changelog

All notable changes to BareEdit are listed here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[Semantic Versioning](https://semver.org/spec/v2.0.0.html). Before 1.0, the settings file,
the command's options and the keys may still change.

## [Unreleased]

### Added

- **The results have their own font size.** `:results-font-size` in the settings file sets
  the results column's size in pixels. Without it, the results are as large as the code.

### Changed

- **`:font-size` is now `:editor-font-size`.** The name says which part it sets, next to
  `:ui-font-size` and `:results-font-size`. The old name still works, and a warning
  asks you to rename it in `config.edn`.
- **The code gets more room.** The editor starts at about 60% of the window instead of 48%,
  and the file list and the results column start narrower. Drag a divider to change a width.

## [0.16.0] - 2026-12-22

A review point links to its line, and BareSpar can use DeepSeek.

### Added

- **A review point names its line.** Each point of a review, and each suggested change to a
  file, shows the file and the line it is on, such as `src/app/core.clj:42`. The line
  follows your edits, and a click on it opens the file there.
- **DeepSeek as a provider.** A provider entry with `:adapter :deepseek` sends the
  assistants' calls to DeepSeek's API, with the key in the environment variable its
  `:key-env` names, such as `"deepseek" {:adapter :deepseek :model "deepseek-v4-pro"
  :key-env "DEEPSEEK_API_KEY"}`. Like the other Chat Completions providers it is
  experimental. DeepSeek cannot hold a reply to a schema, so the schema goes in the prompt,
  and a reply of the wrong shape shows in the pane as one that could not be used. Run
  `deepseek-flash` with thinking off, at the effort `"none"`, since with thinking on it
  often sends a blank reply. A new settings file shows a DeepSeek entry as an example,
  tried on each kind of call, and the default Claude entry too, to go back to after
  changing it.

## [0.15.0] - 2026-12-21

Open tabs come back after a page reload, and Tab and switching tabs leave a file as it was.

### Added

- **Open tabs come back after a reload.** Reloading the page opens the same files again, in
  the same order, with the same tab active. A file deleted in the meantime stays closed.
  Text that was not saved is not kept, so the browser still warns before a reload.
  Restarting BareEdit still starts with no tabs.

### Fixed

- **A file keeps its place when you switch tabs.** Going back to a file shows it scrolled
  where you left it, and a file opened for the first time starts at the top, instead of
  where the file before it was scrolled.
- **Tab no longer reformats the whole file.** In a Clojure file, Tab indents the line with
  the cursor, or the selected lines, and *Reindent the current form* changes only
  indentation. The spaces you wrote between words, such as aligned pairs, stay as they are.

## [0.14.0] - 2026-12-18

A file or a folder can be deleted, after a confirmation that names what goes, and many open
tabs stay on one line in a bar that scrolls.

### Added

- **Delete a file or folder.** *Delete file or folder* asks for a path, starting from the
  open file, then names every file that goes before you confirm. A folder holding files
  the tree does not show is left alone.

### Fixed

- **Many open files no longer squeeze the tabs.** The tabs stay on one line and the bar
  scrolls sideways, with the mouse wheel too, and keeps the active tab in view.

## [0.13.0] - 2026-12-18

A blind spot is answered in one line, with `dismiss` or `talk`, and what you answer, type
while a reply runs or accept together ends up in the session and the document as you meant it.

### Added

- **Answer a blind spot in one line.** `talk 4: your answer` sends blind spot 4 to the
  model together with your answer, and closes it.

### Changed

- **A blind spot is answered with `dismiss` or `talk` only.** `yes 4`, `no 4`, `yes all` and
  `no all` leave it open and say what to type. Before, yes dismissed it and no closed it
  without a trace, though a blind spot asks a question that yes or no could also answer.

### Fixed

- **Numbers may be written with a `#`, commas or a colon at the end.** `talk 4:`, `talk #4`
  and `dismiss 4, 5` went to the model as chat, so the blind spots stayed open. The same
  holds for the numbers after `yes`, `no` and `advice`.
- **A blind spot stays open when `talk` cannot send it.** It was closed before, though the
  model never saw it. The line you typed is now put back in the box.
- **A message that cannot be sent is put back in the box.** Without a connection, or with
  the document closed, the text was lost. The same holds for a message that waited for a
  reply to end.
- **A blind spot shows what became of it.** One you talked about shows "discussed", where it
  showed "rejected", and one you dismissed shows "dismissed", where it showed "accepted".
  An open one shows "(dismiss or talk)", the words that answer it.
- **A message that waits is not lost when the session ends.** Exit assistant and `discard`
  keep the session open for it, where they closed and dropped it. `discard` also stops a
  reply that runs, and still works after you answered a suggestion at the exit question.
- **Dismissing a blind spot writes its line under Blind spots.** When the section was gone,
  or another section came after it, the line went elsewhere and later runs named the area
  again. The section is put back when it is gone.
- **A section heading is found as Markdown reads it.** A heading with spaces after it, on the
  last line of the file, or with Windows line endings is found, and one inside a code block
  is not. A heading of level one ends a section. The Blind spots section no longer gets a
  second heading.
- **Suggestions accepted together write what accepting them one at a time would.** Two
  paragraphs could become one, list items could be split or joined wrongly, and the file
  could lose its last newline.
- **A number given twice answers once.** `yes 1 1` wrote the suggestion twice.
- **A blind spot you asked to talk about is discussed while your message waits.** `dismiss all`
  dismissed it too, and a second `talk` sent it twice.
- **`advice` waits for a running reply as a turn of its own**, about its point, also when the
  cursor has moved. Two at once went as one turn, about the first point's code. On a
  suggestion that is not a point, it says so, where it sent an empty request.
- **A point of a review of code that you dismissed says so when you answer it again.** It said
  "rejected".

## [0.12.0] - 2026-12-17

BareEdit keeps a record of what each call to a model spent, and `bareedit --usage` sums it up.

### Added

- **A record of what each call to a model spent.** Each call adds a line to `usage.edn`,
  next to the settings file: when it was made, the assistant and kind of call, the model
  asked for and the one that answered, the options, and the tokens of each kind. It holds
  no prompt, code or file name.
- **`bareedit --usage`, a summary of what the calls to a model spent.** It reads
  `usage.edn` and prints, for each assistant, kind of call and model, the calls, the
  tokens, the share read from the cache and the cost at the prices in the settings, and how
  long you paused between chat calls. In a clone of BareEdit, `bb usage` prints the same.

## [0.11.0] - 2026-12-16

The assistants work with OpenAI: the settings file shows an example entry for OpenAI's
models, every review works there, and the cost line counts OpenAI's cache writes.

### Added

- **An example entry for OpenAI in the settings file.** It makes the default choices on
  OpenAI's models, tried on each kind of call but not measured for quality: `gpt-6.3-astra`
  for the document chats and the reviews, and `gpt-6.2-sol` for the coding chat and the
  short checks, with their prices. It is commented out, so nothing changes until you
  copy it.

### Fixed

- **OpenAI's efforts and cache writes.** An OpenAI entry takes the `:reasoning_effort`
  values `none` and `xhigh`. The cost line counts the tokens OpenAI writes to its cache
  apart, at the entry's `:cache-write` price, instead of as plain input. The example entry
  has those prices.
- **An exploration review works with OpenAI.** One of its readiness checks held double
  quotes, which OpenAI refuses in a reply schema. It now reads "The alternatives include
  doing nothing, and the developer can say why not".

## [0.10.0] - 2026-12-15

The assistants name a document's blind spots, and cost much less for the same answers:
each kind of call has its own model and effort, the coding chat and the short checks answer
on Sonnet 5.5, a chat sends only what changed and keeps its cache, and the settings file
advises on cost against quality.

### Added

- **A model for one assistant's chat, and advice on cost in the settings.** A provider entry's
  `:by-assistant` sets a model and options for one assistant's kind of call, over `:by-role`,
  such as `{:coding {:talk {:model "claude-opus-5-5"}}}`. The settings file now says, for
  each kind of call, its default model and effort and what a cheaper or a stronger choice
  did to it in tests. A settings file you already have keeps its text:
  `docs/default-config.edn` holds the text of a new one, to copy from.
- **Find blind spots.** The exploration, spec and plan assistants name up to three areas
  the document never touches, the most costly first, such as concurrency in a spec or
  rollout in a plan. `dismiss` writes one down in the document's new Blind spots section,
  so it is not named again, and `talk` takes one into the chat. Blind spots left open come
  back first.
- **Options by kind of call.** A provider entry's `:by-role` sets options for one kind of
  call, laid over the entry's own, such as a lower `:effort` for the exit check:
  `{:exit-check {:options {:effort "low"}}}`. Each reply shows the options its call went with.
  The default Anthropic entry sends a chat, a spec's skeleton and What next at medium effort,
  and the exit check at low, so they cost less and answer sooner. Reviews stay at high.
  An `:effort` already set in `:options` no longer reaches these four kinds of call: set
  theirs under `:by-role`.
- **A model by kind of call.** `:by-role` may also set a `:model`, such as Sonnet 5.5 for
  the exit check. The reply line and the cost line follow the model each call went to, and
  a chat still sends back its earlier reasoning when the talk has a model of its own. The
  Anthropic entry's new option `:fallbacks false` is for a model with no fallback on
  refusal, such as Haiku 5.5, and the entry has the prices of Sonnet 5.5 and Haiku 5.5.
  The default Anthropic entry sends the exit check, a spec's skeleton, What next and blind
  spots to Sonnet 5.5, at half the price or less. The reviews stay on Opus 5.5.
  A `:model` already set in the entry no longer reaches these four kinds of call: set
  theirs under `:by-role`.

### Changed

- **The coding chat answers on Sonnet 5.5.** It costs about a third of Opus 5.5, with
  replies as good in a test. The exploration, spec and plan chats stay on Opus 5.5.
- **A coding chat costs less when it moves into Code and back.** Its replies have one shape
  at every level, so the API keeps its cache. An edit a reply gives below Code is refused
  with a note, and its code is not shown.
- **A chat costs fewer tokens.** The earlier messages of a chat are sent as they were,
  so the API reads them from its cache. A document or file the model has already seen is
  sent as the same as its last copy, or as the changes to it when they are small. The new
  `:diff-limit` of a provider entry sets how small, as a share of the whole text: 0.5 by
  default, and 0 to always send the whole text.
- **Calls other than a chat cost less.** Only a chat writes its messages to the API's
  cache, since only the chat's next message reads them back. The exit check, a skeleton,
  What next, blind spots and the reviews cache only their instructions, and send the rest
  at the plain input price instead of the higher price of a cache write.
- **A long chat costs less.** When a chat reaches its limit, half of its earlier turns
  are left out at once instead of a quarter, so the API rebuilds its cache half as often.
  The new `:talk-drop` of a provider entry sets the share.

### Fixed

- **A refused experiment is noted once.** An experiment refused below Code was noted twice,
  as it arrived and again when the reply ended.
- **What next checks a step as the plan now writes it**: its name and its check, and the
  spec's Acceptance statements it makes true. It still asked for what a step delivers and
  which statements it covers, which a step no longer lists.
- **An exploration review gives its verdicts plainly.** It no longer gets the talk's
  "never to judge" without saying that the review is where it judges.

## [0.9.5] - 2026-12-14

A plan is a recipe: Goal, Ingredients and Steps, written by you, opened with the
building blocks of the spec.

### Changed

- **A plan is a recipe.** It has a Goal, Ingredients under Libraries, Code to reuse and
  New, and Steps, each a name that says what to do and a line that says how to check it.
  Risks, Decisions, Parked and Open questions are gone. A plan started from a spec opens
  with the building blocks the feature needs, in the chat, and asks which you build first.
  You write the plan: the assistant no longer proposes it, and never asks you to justify
  a choice.

## [0.9.4] - 2026-12-14

The assistants sketch the whole document before the detail, step back every few replies,
and show a map of the document.

### Changed

- **The assistants step back from the detail.** After four replies without one, the next
  reply reflects on where the whole document stands, or offers where to go next. Each
  document assistant first sketches the whole, then goes deep where a wrong guess costs
  most.
- **A map of the document at the top of the pane.** It shows each section as filled, empty
  or not needed, and how many readiness checks held at the last review. A section that
  holds only "Not needed." counts as done on purpose.

## [0.9.3] - 2026-12-10

Assistant calls cost less, one command exits any assistant, and Escape no longer breaks
a session.

### Changed

- **Assistant calls cost less as a session grows.** Each call sends the document, the files
  and the pending suggestions once, with the newest message. Earlier messages keep what
  was said, and no longer carry a copy of them as they were then.
- **One Exit assistant command.** It ends whichever assistant is open. It replaces the four
  commands that each ended one assistant and refused when another one was open.
- **`callers` in the coding chat includes calls from the same namespace.** It used to send
  only the places in other namespaces.

### Fixed

- **An assistant call stopped with Escape no longer breaks the session.** When the call
  was stopped before the model wrote, each later call failed with a 400 error until the
  assistant was started again.

## [0.9.2] - 2026-12-09

Start can continue any Markdown file as an exploration, a spec or a plan.

### Changed

- **Any Markdown file can be continued as an exploration, a spec or a plan.** When the open
  file does not have the sections of the document an assistant writes, Start no longer
  only offers a new one: its dialog can also continue the open file as it is.

## [0.9.1] - 2026-12-09

Markdown and text files get the browser's spelling check.

### Added

- **Spelling check in Markdown and text files.** The browser underlines words it does not
  know, and a right click shows its suggestions. Code files are not checked.

## [0.9.0] - 2026-12-04

BareSpar's coding chat can send the callers of the code you ask about, and each Clojure
experiment runs in a namespace of its own.

### Added

- **`callers` in the coding chat.** It sends up to five places that call the var you ask
  about with your next message, as a review does.

### Changed

- **Each experiment runs in a namespace of its own.** In Clojure, a run gets a new scratch
  namespace, removed when the run has stopped, so it never sees what an earlier experiment
  defined. In ClojureScript, whose REPL cannot remove a namespace, the runs about a file
  still share one.

## [0.8.0] - 2026-12-04

BareSpar's documents are Markdown, and its settings are read only from `:spar`.

### Changed

- **A BareSpar document is Markdown.** The dialog that names a new exploration, spec or
  plan asks for a path that ends with `.md`, and says the file must be Markdown for any
  other.

### Removed

- **`:assistant` is no longer read as BareSpar's settings.** A settings file that still
  has it gets a warning to rename the key to `:spar`, and its old keys, such as `:model`
  and `:effort`, go into a provider entry under `:providers`.

## [0.7.0] - 2026-12-02

The assistants are BareSpar now, with their own folder, settings key and name, and they can
speak to other models than Anthropic's, through the Chat Completions API, as an experiment.

### Added

- **Other models, experimental.** A provider entry can use the Chat Completions API, which
  OpenAI, OpenRouter, Ollama, LM Studio and other servers serve: `:adapter` is `:openai`,
  `:openrouter`, `:ollama`, `:lm-studio`, or `:openai-compatible` with its own `:url`. The
  reply keeps to the same strict schema. These adapters are experimental until they have
  been tried in real sessions.

### Changed

- **BareSpar's settings are under `:spar`, and name providers.** BareSpar is the name of the
  assistants. Its settings move from `:assistant` to `:spar`, which holds `:providers`, a
  map of named entries, each with its `:adapter`, `:model`, `:key-env`, `:options` and
  `:prices`, and `:provider`, the entry in use. Changing `:provider` switches the model
  from the next call. Until 0.8.0, `:assistant` is still read, with a warning to rename it,
  and so are its old keys, such as `:model` and `:effort`, as the entry `"anthropic"`, with
  a warning to move them.
- **Each reply shows who answered.** The pane shows the model that answered, the call's
  options and where the call went, and the cost line adds up each reply at the prices of
  its own call. It says when the cost is partial.
- **A call keeps the settings it was made with.** When the settings change before the call
  is sent, it is refused, the settings are read again, and the pane says to try again.

### Fixed

- **A busy service says why.** When the API answers that it is busy and says why, such as an
  account with no credit left, the pane shows its reason after the usual sentence.
- **A dated snapshot of a model has its prices.** A reply from a snapshot, such as
  `gpt-5-2025-08-07` for `gpt-5`, is priced as the model it was asked for, so the cost line
  counts it.

## [0.6.1] - 2026-12-01

Experiments now run only after their whole code is shown in a dialog, and they and never-send
guard better against secrets leaving the machine. A reply that could not be used is no longer
sent to the model again.

### Security

- **An experiment runs only after its code is shown.** `yes` opens a dialog with the whole
  code, its warnings and the rights it runs with, and only Run runs it. A bare `yes` no longer
  goes to the model as well.
- **Experiments are guarded better.** The pane now also warns when an experiment may read a
  file, reach the network, read the environment or evaluate code it builds, and says that
  its result goes to the model. An experiment that names a file matching `:never-send` is
  refused.
- **Never-send holds for the file that is read.** Its patterns ignore letter case, so `.ENV`
  is caught, and a file named with `read` is checked by the file it leads to, so a symlink
  with another name does not carry it.
- **More files are never sent by default:** SSH keys, keystores, `.netrc`, `.npmrc`,
  `.pgpass` and KeePass files.

### Fixed

- **A reply that could not be used is not sent to the model again.** Before, later calls
  sent it back as the model's own answer. The pane now says that the reply could not be
  used and what happens next, with why folded under Show why. Its tokens still count in the
  cost line.

## [0.6.0] - 2026-11-30

Every assistant now measures the work against the design principles of Clojure: they open every
call, label every suggestion and review point, and are scored when a document is reviewed whole.
BareEdit also shows folders git ignores when the settings name them, applies settings edited
elsewhere on focus, and gains keys for Show docs, Evaluate file and Toggle results column.

### Added

- **The design principles of Clojure come first in every assistant.** Each call starts with
  Simplicity, Decomplecting, Values not places, Composition over inheritance, Transparency,
  Epochal time, and Data over functions over macros, with what to watch for at that stage.
  A point of a review names one of them or a practice of the stage, with the same names in
  every assistant.
- **Suggestions name their principle, and reviews score the principles.** A suggestion in
  the chat shows the principle it serves. Review whole document ends with each principle:
  it holds, it is a concern, or it is bent on purpose, with the reason from the document's
  Decisions. A concern keeps the document from done, and a principle bent on purpose does
  not.
- **Show the design principles.** Type `principles` in an assistant's pane, or run Show the
  design principles from the palette, to see the seven with what to watch for at that
  stage, worded as every call to the model is.
- **Keys for three commands:** Show docs (`Mod-i`), Evaluate file (`Mod-Alt-Enter`) and
  Toggle results column (`Alt-r`).
- **Folders git ignores can be shown.** Name them under `:files :show` in the settings file,
  such as `"drafts"`, and the file tree, Find and the assistants list their files. A folder
  named there matches at any depth, or only at the root when it starts with `./`. Outside a
  git repository, the tree now also skips `.clj-kondo/.cache`, `.lsp/.cache` and
  `.calva/output-window`.

### Changed

- **Settings edited in another editor apply when the window gets focus,** without reloading
  the page.

## [0.5.0] - 2026-11-30

BareEdit gains four assistants that work with Claude, to explore an idea, write its spec, plan
the steps and write the code. It also saves and loads a file, selects the next occurrence,
and connects again after a lost connection.

### Added

- **Exploration assistant.** Explore an idea for a new project with Claude, in a pane under
  the editor. Start exploration assistant writes an exploration document, or continues the
  one in the open tab, and the chat fills it: each suggestion shows in the document and is
  answered by typing yes or no. Suggest next step, Review changes and Review whole document
  help along the way, and Exit exploration assistant first checks what the chat found that
  the document lacks. It needs an Anthropic API key in `ANTHROPIC_API_KEY`, and the pane's
  bar shows what the session cost.
- **Spec assistant.** Write a spec with Claude, in the same pane and the same way as an
  exploration. Start spec assistant writes a spec document with its sections, or continues
  the one in the open tab. Started with an exploration in the open tab, it reads the
  exploration and proposes what fills the spec from it. Review whole document ends with a
  checklist and a verdict, for a spec and an exploration alike.
- **Plan assistant.** Turn a spec into the steps to build it, in the same pane and the same
  way as a spec. Each step has a number, a name and a status, and says what it delivers,
  what it covers and how to check it is done. Started with a spec in the open tab, it
  proposes the plan from it.
- **Coding assistant.** Ask Claude about the code you write, in the same pane. A question is
  about the selection or the form at the cursor, and goes with its file, the spec, the
  plan's current step and the signatures of the project functions it uses. Answers start
  general and get more specific when you type `more`, and only at the Code level hold an
  edit to your file. Claude may propose an experiment, which `yes` runs in a scratch
  namespace. Review this and `review changes` review code through a lens, and `send` shares
  a failed evaluation. What next proposes marking the plan's current step done, and names
  the next one. Files that match `:never-send` in the settings are never sent.
- **Save and load file** (`Mod-Shift-s`). It saves a `.clj` or `.cljc` file and loads it into
  the REPL.
- **Select next occurrence** (`Mod-d`). Each press adds the next occurrence of the
  selection as another selection, so typing changes them all.

### Fixed

- **A lost connection is tried again.** After the computer sleeps, the page connects to
  bareedit again by itself, and the status bar shows `reconnecting` meanwhile. Before, the
  page stayed disconnected and bareedit stopped.

## [0.4.0] - 2026-11-23

BareEdit goes to a definition with `F12`, links the places in errors to their files, and
evaluates the forms of a rich comment one by one.

### Added

- **Rich comment forms.** Inside `(comment ...)`, Evaluate top-level form evaluates the
  form that holds the cursor, not the whole comment.
- **Links in the results column.** In output and errors, a place in a project file, such as
  `core.clj:4` in an error or a stack trace, opens the file at that line.
- **Go to definition** (`F12`). It opens the file where the symbol at the cursor is
  defined, at its line, from the REPL's answer. A definition outside the project is named
  in a message.

## [0.3.0] - 2026-11-22

BareEdit finds in the whole project, in a find bar of its own, and has a read-only demo on
GitHub Pages.

### Added

- **A read-only demo on GitHub Pages.** It shows BareEdit with its own code. It cannot
  save or evaluate.
- **Find in the project** (`Mod-Shift-f`). The matches show in the find bar, grouped by
  file, and Enter or a click opens one. `F3` and `Shift-F3` go to the next and previous
  match.

### Changed

- **The find bar** is BareEdit's own, at the bottom of the editor. It uses the interface's
  font size, and it searches the file or the project.
- **BareDOM 4.22.0.** A click on the words next to a find option toggles it, through
  BareDOM's own checkbox label.

## [0.2.0] - 2026-11-20

BareEdit installs from Clojars with bbin, and the file tree is faster in large folders.

### Added

- **Install with bbin.** `bbin install com.github.avanelsas/bareedit --mvn/version 0.2.0`
  adds the `bareedit` command. Building from a clone is no longer needed.

### Changed

- **BareDOM 4.21.1.** Selecting a file in the tree is faster in a large folder. The command
  palette scales with the interface size, and its scrollbar is dark in dark mode.

## [0.1.0] - 2026-11-19

The first release.

### Added

- **Project.** `bareedit` opens the folder it runs in, or the folder it is given, in the
  browser. The editor reaches only that folder, and stops a few seconds after its last
  browser tab closes.
- **Files.** A file tree in the order other editors use, Go to file, new file, rename,
  save and save all. Files changed on disk reload, or the editor asks before it replaces
  your changes. A folder that cannot be read is left out, and a warning names it.
- **Command palette.** Every command, in groups, with its keys.
- **Clojure evaluation** through the project's own nREPL: the form at the cursor, the
  top-level form or the whole file, with interrupt. Results show next to the code, with
  output, values and errors.
- **ClojureScript evaluation** through shadow-cljs, with `--build` to pick a build.
- **Completion** from the REPL in Clojure files, and from the words of the file
  elsewhere. Docs for the symbol at the cursor.
- **Structural editing** in Clojure files: slurp, barf, unwrap, kill to end of form,
  expand and shrink selection, toggle comment and reindent.
- **Languages.** Clojure, Markdown, HTML, CSS, JSON and JavaScript each get their own
  colours. Any other file is plain text.
- **Settings** in `~/.config/bareedit/config.edn`, opened from the palette with Open
  settings: a BareDOM theme for light and dark mode, the interface size, the code font
  and size, code colours, and a guide line at column 80. A save applies them at once.
- **Command line.** `--help`, `--version`, `--no-open` and `--build`. An unknown option
  stops with a message.

[Unreleased]: https://github.com/avanelsas/bareedit/compare/v0.16.0...HEAD
[0.16.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.16.0
[0.15.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.15.0
[0.14.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.14.0
[0.13.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.13.0
[0.12.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.12.0
[0.11.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.11.0
[0.10.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.10.0
[0.9.5]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.5
[0.9.4]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.4
[0.9.3]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.3
[0.9.2]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.2
[0.9.1]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.1
[0.9.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.9.0
[0.8.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.8.0
[0.7.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.7.0
[0.6.1]: https://github.com/avanelsas/bareedit/releases/tag/v0.6.1
[0.6.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.6.0
[0.5.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.5.0
[0.4.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.4.0
[0.3.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.3.0
[0.2.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.2.0
[0.1.0]: https://github.com/avanelsas/bareedit/releases/tag/v0.1.0
