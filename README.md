# hive-olympus

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-olympus.svg)](https://clojars.org/io.github.hive-agi/hive-olympus)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-olympus)](https://cljdoc.org/d/io.github.hive-agi/hive-olympus/CURRENT)
[![release](https://github.com/hive-agi/hive-olympus/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/hive-olympus/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

```clojure
io.github.hive-agi/hive-olympus {:mvn/version "RELEASE"}
```

Pin the version from the Clojars badge.

Olympus for every vessel. One vessel-agnostic core (`hive.olympus`) owns the
agent grid; every harness (dsh, Vim, VS Code, Emacs) shows it through a
manifest-only brick.

## The model

```
roster port (0-arity fn -> [Agent])
  -> hive-olympus.layout    canonical grid: 1, 1x2, 2x2 (one blank), then tabs of 4
  -> hive-olympus.model     GridModel: tabs, cells, focus, status counts
  -> hive-olympus.view      one :ui/show-panel per tab ("olympus/tab-N"), standard doc blocks
  -> presenter seat         per presenter: only the delta since its last successful delivery
  -> harness brick          host vessel's :vessel/dispatch! or :vessel/target
```

Layout, model and view are pure and schema-contracted (`hive-olympus.schema`).
Each tab is a panel, so a vessel's own panel switcher is the tab switcher. The
default roster is the live hive swarm (lings at depth 1), resolved lazily with
no compile-time dependency on the host; inject `:olympus/roster-fn` to replace it.

### Hooks of `hive.olympus`

`:olympus/register-presenter!` `(fn [id target])`, `:olympus/unregister-presenter!`
`(fn [id])`, `:olympus/state`, `:olympus/model`, `:olympus/panels`,
`:olympus/presenters`, `:olympus/refresh!`, `:olympus/focus!` `(fn [agent-id])`,
`:olympus/next-tab!`, `:olympus/prev-tab!`, `:olympus/follow!` `(fn [agent-id])`,
`:olympus/unfollow!`, `:olympus/say!` `(fn [{:agent-id :text :from}])`. A target is `(fn [ops])`; a throw
marks that presenter degraded and it is retried on the next refresh.

`:olympus/register-lens!` `(fn [id lens])`, `:olympus/unregister-lens!` `(fn [id])`,
`:olympus/lenses` (id -> `:idle`, `:ok`, `:empty` or `:error`). A lens is
`(fn [Agent] -> Doc | nil)`.

## Asking instead of watching: the `olympus` tool

The grid is always painted; the tool is how a caller *asks*.

| command | answers |
|---|---|
| `agents` | every agent with status, route, task and last activity (`status=working\|idle\|blocked\|error` narrows) |
| `activity` | one agent's recent log, newest first: what that subagent has actually been doing |
| `transcript` | what one subagent actually exchanged with its model, turn by turn, tool calls included |
| `search` | ranks one agent's transcript against a natural-language query |
| `watch` | zooms the panels into one agent **and** answers its activity, in one call |
| `unwatch` | closes the zoom, and the transcript with it |
| `close-transcript` | closes the transcript panel on its own |
| `follow` | paints one agent's loop live in `olympus/flow` as it runs |
| `unfollow` | stops following and closes `olympus/flow` |
| `next-tab` / `prev-tab` | moves the grid |
| `refresh` | re-polls the roster now |
| `panels` | what the vessel is currently showing |

`agent` takes an id, a name, or any unique substring of either; an ambiguous
needle refuses and lists the ids rather than guessing. The tool moves the
observer's own viewport and nothing else — it can neither steer nor stop an
agent. Its viewport operations are the same map the hooks are built from, so
the two surfaces cannot drift.

The one write is a second tool, so least privilege stays expressible: a
harness that mounts only `olympus` cannot speak.

| tool | command | does |
|---|---|---|
| `olympus-say` | `say` (`agent`, `message`) | queues `message` for the agent's running loop, marked as from a human; answers `{:sent? true}` or `{:sent? false :reason ...}` |

## Watching the loop live and speaking to it

`transcript` is pulled: asked once, painted once. `follow` is pushed. hive-agent
publishes every fact of a running loop through `hive-agent.flow` (turn started,
model asked, model answered with its text and the tools it chose, each tool
call with its redacted arguments, each result, each incoming message, the
outcome), and `hive-olympus.flow/live-flow-port` subscribes to it, resolved at
call time exactly like the transcript store: no compile-time dependency, and an
`{:error ...}` answer, painted in the panel, while hive-agent is absent. Inject
`:olympus/flow-port` (`{:subscribe! :unsubscribe! :recent :say!}`) to replace it.

`follow` seeds `olympus/flow` from the agent's recent ring, so a loop joined
mid-run is not empty, then appends what the loop pushes. The panel reads top to
bottom, newest at the bottom: a heading per turn, the model's text, each tool
call as fields with its result under it (a failed call in warning tone), each
incoming message with its origin (human, coordinator), the outcome last. One
agent is followed at a time; focusing another agent while following moves the
follow with it. The list is bounded (`:olympus/flow-max-events`, default 200)
and says how many events it dropped. A burst of loop facts is one repaint
(`:olympus/flow-debounce-ms`, default 250), and the repaint renders the panels
without re-polling the roster; the presenter delta sends only the panels that
changed.

`olympus-say` resolves the agent like every other command, follows it so the
reply is on screen, calls the port's `say!`, and paints the message at once,
marked as waiting for the loop until the loop's own `:message-in` replaces it.
A refusal (unknown agent, not running, blank message, hive-agent absent) is
answered and painted. The message is queued and injected at the loop's next
turn boundary; it grants nothing and answers no pending question.

Hooks: `:olympus/follow!` `(fn [agent-id])`, `:olympus/unfollow!` `(fn [])`,
`:olympus/say!` `(fn [{:agent-id :text :from}])`.

## Reading the exchanges: the transcript port

`activity` answers the hivemind shouts an agent broadcast. `transcript` answers
what it actually said: every turn of the conversation with its model, the tool
names each turn called, and the cost, newest turn first.

hive-agent already persists this per agent and indexes it for vector search, so
this library owns no store. `hive-olympus.transcript/live-transcript-port`
resolves that store lazily at call time, exactly as the roster resolves the
swarm, and answers `{:error ...}` rather than throwing while hive-agent is
absent. Inject `:olympus/transcript-port` to replace it.

A transcript store is partitioned as `<root>/<project-id>/<agent-id>`, so the
tool passes the project the roster's Agent carries. That is what lets an
observer read a ling **after** it has finished: the store is reopened from disk
when the live registry no longer holds one.

`transcript` and `search` also paint `olympus/transcript`, a panel like any
other, so the answer is on screen in Emacs, Vim, Neovim, VS Code or tmux as well
as in the tool result. An error is painted too: asking a question and seeing
nothing is the worst possible answer.

## Zooming in: the focus panel and lenses

Focusing an agent (`:olympus/focus!`) opens one more panel, `olympus/focus`: the
agent's cell, then its **recent activity** (the last 20 shouts, newest first and
aged, e.g. `<1m ago  turn 13: tool_calls=["bash"]`), then one section per
registered lens, each lens's document under its own heading. A grid cell shows
only the latest line; the log is what the zoom is for, and it survives the agent
leaving the swarm for the linger window. A lens answering nil is silent; a lens that throws or answers an
invalid document is shown as failed and marks core degraded, without touching the
other lenses. Clearing focus closes the panel. No new vessel primitive: the zoom is
a `:ui/show-panel` like every tab, so every harness already shows it.

A lens brick is a manifest too. It names a source addon and a lens fn over that
source's hooks, and `hive-olympus.lens-brick` registers the lens on core:

```clojure
{:addon/id "hive.carto-flow.olympus"
 :addon/type :native
 :addon/init-ns "hive-olympus.lens-brick"
 :addon/init-fn "addon-ctor"
 :addon/config {:olympus/lens-source "hive.carto-flow"
                :olympus/lens-fn "hive-carto-flow.lens/olympus-lens"
                :olympus/lens-id "carto-flow"}
 :addon/dependencies #{"hive.olympus" "hive.carto-flow"}
 :addon/capabilities #{:olympus-lens :health-reporting}}
```

The lens fn is `(fn [source-hooks agent] -> Doc | nil)`; it is resolved at mount (a
fn that does not resolve fails the mount) and reads the source's current hooks at
every observation. `hive-carto-flow-olympus` is the first lens: the Carto operations
the focused agent ran, grouped by codebase.

## A harness brick is a manifest

```clojure
{:addon/id "hive.olympus.deepseek"
 :addon/type :native
 :addon/init-ns "hive-olympus.harness"
 :addon/init-fn "addon-ctor"
 :addon/config {:olympus/host "hive.deepseek"}
 :addon/dependencies #{"hive.olympus" "hive.deepseek"}
 :addon/capabilities #{:olympus-presenter :health-reporting}
 :addon/trust-class :foss}
```

At each delivery the brick picks the first route that resolves:

1. `:olympus/target-resolver` (a qualified symbol, `(fn [config] -> hive-vessel Target)`),
   lowered through hive-vessel's standard registry. For hosts with no vessel hooks;
   the built-in `hive-olympus.harness/eval-port-target` covers an eval-port host
   from config alone (`:olympus/eval-fn`, `:olympus/dialect`).
2. The host's `:vessel/dispatch!` hook.
3. The host's `:vessel/target` hook, lowered through hive-vessel's standard registry.

The core loads hive-vessel lazily and does not depend on it. A host that exposes a
vessel hook already has hive-vessel on the classpath. A host reached through
`:olympus/target-resolver` may not (hive.emacs does not), so that brick must declare
`io.github.hive-agi/hive-vessel` in its own deps.edn, or it mounts with no route.

| Brick | Host hooks | Route |
|---|---|---|
| hive-olympus-deepseek | `:vessel/dispatch!` + `:vessel/target` | host dispatch |
| hive-olympus-vim | `:vessel/dispatch!` + `:vessel/target` | host dispatch |
| hive-olympus-vscode | `:vessel/target` | host target |
| hive-olympus-emacs | none | `eval-port-target` over `hive-emacs.client/eval-elisp!` |
| hive-olympus-universe | `:vessel/target` | host target, `:text` onto the canvas |

## Develop

```
clojure -M:test                  # cold suite
clojure -M:dev                   # REPL classpath (dev/ + test/)
```

## Releases

Every push to `main` that changes `src/`, `resources/`, `test/`, `deps.edn`,
`version.edn` or the workflow runs the suite. When it passes, CI bumps the
patch version, regenerates `CHANGELOG.md`, tags `vX.Y.Z` and deploys to
Clojars through [hive-build](https://github.com/hive-agi/hive-build). A red
suite mints nothing. CI owns `VERSION`: do not bump it by hand.

```
clojure -T:build install         # jar into ~/.m2, no network
clojure -T:build changelog       # what the next release notes will say
```

MIT licensed.

<!-- addon-links:start -->
## Connected addons

These addons build on it:

- [hive-dirge](https://github.com/hive-agi/hive-dirge): Hive side of the dirge integration: portable IAddons that dirge loads under clojurust (cljrs), plus the hive.dirge.host vessel target. Clojure/cljc, MIT.
- [hive-olympus-deepseek](https://github.com/hive-agi/hive-olympus-deepseek): Olympus in the DeepSeek Harness: a manifest-only hive-olympus harness brick over hive.deepseek
- [hive-olympus-emacs](https://github.com/hive-agi/hive-olympus-emacs): Olympus in Emacs: a manifest-only hive-olympus harness brick, elisp through hive.emacs's eval port
- [hive-olympus-universe](https://github.com/hive-agi/hive-olympus-universe): Olympus on the hive-universe canvas: a manifest-only hive-olympus harness brick, one utterance per tab
- [hive-olympus-vim](https://github.com/hive-agi/hive-olympus-vim): Olympus in Vim: a manifest-only hive-olympus harness brick over hive.vim
- [hive-olympus-vscode](https://github.com/hive-agi/hive-olympus-vscode): Olympus in VS Code: a manifest-only hive-olympus harness brick over hive.vscode's vessel target
- [hive-repl-olympus](https://github.com/hive-agi/hive-repl-olympus): hive-repl lens for Olympus: an agent's REPL sessions, JVMs and recent evals when it is focused

The [whole graph](https://github.com/hive-agi/.github/blob/main/skills/hive-addons/references/graph.md) shows how all hive addons connect.
<!-- addon-links:end -->
