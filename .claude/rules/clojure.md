---
paths:
  - "**/*.clj"
  - "**/*.cljs"
  - "**/*.cljc"
---

## Clojure design

Write and review Clojure by Rich Hickey's principles: simple over easy, decomplect, values not places, epochal time, data > functions > macros, a pure core with effects as data at the edge.

House rules on top of those:

- **Derive.** Compute what the facts already hold. Store a value only when it cannot be derived, such as why something happened.
- **Qualified keys** for domain entities, such as `:order/id`. Plumbing keeps plain keys: app state, events, effects, protocol envelopes, user settings and library keys.
- **One key table per boundary.** Outside data comes in, and goes out, through one `select-keys` and `set/rename-keys` pair.
- **One name per question.** A lookup or expression written twice gets a name in the namespace that owns the data.
- **Follow every value on a key rename.** A missed key reads `nil` silently, past grep and the linter.

Reviewing Clojure code: read `.claude/clojure-review.md` first.
