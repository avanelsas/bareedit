<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bareedit_darkmode.svg">
    <source media="(prefers-color-scheme: light)" srcset="docs/assets/bareedit_lightmode.svg">
    <img alt="BareEdit" src="docs/assets/bareedit_lightmode.svg" width="280">
  </picture>
</p>

A small, local, browser-based editor for Clojure and ClojureScript, with a file tree, a command palette, structural editing and evaluation through your project's own REPL. It also edits Markdown, HTML, CSS, JSON and JavaScript, and any other file as plain text.

![BareEdit with a Clojure file open and two results](docs/assets/screenshot.jpg)

**Status:** early and in daily use, tested on macOS. It runs on your machine only, for one user. Changes are listed in [CHANGELOG.md](CHANGELOG.md).

**Read-Only Demo**: [Github Pages](https://avanelsas.github.io/bareedit/)

## Requirements

- [Babashka](https://babashka.org), [bbin](https://github.com/babashka/bbin) and Java. Babashka uses Java to fetch the editor from Clojars the first time it runs.
- To evaluate code: an nREPL in your project for Clojure, or shadow-cljs for ClojureScript.
- For the assistants: an API key from Anthropic, or another provider, or a local model server such as Ollama.

## Install

```sh
bbin install com.github.avanelsas/bareedit --mvn/version 0.16.0
```

This adds the `bareedit` command. To upgrade, run it again with the new version. To remove it, run `bbin uninstall bareedit`.

## Start

```sh
cd my-project
bareedit                 # opens the editor for this folder
bareedit ../other        # or for another folder
bareedit --build app     # when several shadow-cljs builds run
bareedit --usage         # what the calls to a model spent
bareedit --help          # the options, and --version for the version
```

The editor opens in your browser and reaches only that folder. Closing the browser tab stops it half a minute later. A reload keeps it running, and so does a page that reconnects after the computer slept.

## Keys

`Mod` is Cmd on macOS and Ctrl elsewhere. `Mod-Shift-p` or `F1` opens the command palette, which lists every command with its keys. The default keys are in [docs/usage.md](docs/usage.md#keys).

## Connect a REPL

**Clojure.** Start an nREPL in the project folder, before or after the editor. BareEdit finds it through `.nrepl-port` and reconnects when it restarts.

```sh
clojure -Sdeps '{:deps {nrepl/nrepl {:mvn/version "1.7.0"}}}' \
  -J-Djdk.attach.allowAttachSelf -M -m nrepl.cmdline
```

The `-J` flag lets Interrupt stop running code on Java 20 and later.

**ClojureScript.** Start a shadow-cljs watch and open your app, so a JavaScript runtime connects:

```sh
npx shadow-cljs watch app
```

Code is evaluated in its file's namespace. When that namespace is not loaded yet, run **Evaluate file** from the palette first. More on evaluation, completion and ClojureScript is in [docs/usage.md](docs/usage.md).

## Assistants

BareSpar is BareEdit's sparring partner. It tests your work against the design principles of Clojure, and it only proposes: you decide, and you make every change. Its four assistants help you go from an idea to working code, in a pane under the editor where you chat with a model:

- **Exploration** explores an idea for a new project, in `docs/exploration.md`.
- **Spec** writes the spec, in `docs/spec.md`, and can start from the exploration.
- **Plan** turns the spec into the steps to build it, in `docs/plan.md`.
- **Coding** answers questions about your code, reviews it, and says what to do next in the plan.

Start and end each one from the command palette. A change the model proposes shows in the file as a suggestion, and nothing is written until you type `yes`.

The assistants use Anthropic's API by default, with your own key. Set it in `ANTHROPIC_API_KEY` in the shell you start `bareedit` from. OpenAI, OpenRouter, DeepSeek, Ollama, LM Studio and any server of the Chat Completions API work too, and are experimental. The key is never written to a file or sent to the browser. The pane shows what each session costs.

How to use them, what you can type and what is sent are in [docs/usage.md](docs/usage.md#barespar-the-assistants).

## Settings

Run **Open settings** from the command palette. It opens `~/.config/bareedit/config.edn`, which lists every setting with its default as a comment. Saving applies it at once. A file you already have keeps its text; [docs/default-config.edn](docs/default-config.edn) holds the text of a new one, to copy from. What each setting does is in [docs/usage.md](docs/usage.md#settings).

## Development

To build BareEdit from a clone or work on it, see [docs/development.md](docs/development.md).

## License

MIT, see [LICENSE](LICENSE). The dependencies keep their own licenses: CodeMirror, Lezer and BareDOM are MIT, `@nextjournal/lezer-clojure` is ISC, clojure-mode is EPL-2.0, ClojureScript and shadow-cljs are EPL-1.0, and the Google Closure Library is Apache-2.0.
