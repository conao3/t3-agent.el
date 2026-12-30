# AGENTS.md

`t3-agent.el` is an Emacs Lisp package: an Emacs frontend for T3 Code (`pingdotgg/t3code`) that follows and drives agent threads through `t3wire` (`conao3/rust-t3wire`, 0.2.0 or newer).

## Layout

- `t3-agent.el`: the package header and the autoloaded commands (`t3-agent`, `t3-agent-project-threads`, `t3-agent-new-thread`, `t3-agent-insert-context`, `t3-agent-send-region`).
- `t3-agent-core.el`: the only `defgroup`, the options and faces, servers, tokens, the `t3wire` runners (single calls and NDJSON streams), the server configuration, file name mapping, the shared project and thread lists, and the thread status.
- `t3-agent-timeline.el`: turns the lines of `t3wire thread follow-events` into a timeline and draws it with foldable work, Markdown, buttons and request cards. It also shows the diff of a file change (`t3-agent-diff-mode`). It runs no commands itself; buttons call `t3-agent-timeline-action-function`.
- `t3-agent-list.el`: the thread list `*t3 threads*`.
- `t3-agent-thread.el`: the thread buffer `*t3: <title>*`: following, answering requests, stopping runs, and visiting files, diffs and subagent threads.
- `t3-agent-compose.el`: the composer for new threads and follow-ups, its payloads, and references to files.
- `test/t3-agent-tests.el`: tests written with cort. The test file does not provide a feature, as MELPA requires.
- `test/fake-t3wire`, `test/fake-t3`: stand-ins that serve files from `T3_AGENT_FAKE_DIR` and record their arguments, tokens, standard input and T3 environment variables there. `fake-t3` also stands in for `ssh`.
- `test/fixtures/v0.1.17/`: made-up lines and records in the shapes that T3 Code 0.1.17 sends through `t3wire`. Fixtures of another server version go into a directory of their own.
- `Keg`: package recipe and development dependencies for keg.
- `Makefile`: the deps (vow from GitHub), build, lint, test, version-check, and check targets.
- `flake.nix`: the development shell (Emacs, GNU Make, jq, keg, elsmith), `nix run` (Emacs with the package and vow loaded), and `nix fmt`.
- `.github/workflows/ci.yml`: runs `make lint test` on every Emacs version in the matrix, and `make version-check` and `nix build` with Nix.
- `.github/workflows/release.yml`: on manual dispatch, bumps the `;; Version:` header of `t3-agent.el` and the version in `flake.nix`. Do not change these by hand.

`t3-agent-core.el` requires no other module. The list, thread and compose modules call each other through `declare-function`, and `t3-agent.el` loads them all.

## Verification

Run the checks inside the development shell:

```sh
nix develop --command make check
```

`make check` runs `keg lint` (package-lint, byte-compile with warnings as errors, checkdoc), the cort tests, and `make version-check`, which reports uses of functions and macros newer than the Emacs version in `Package-Requires` and violations of the elsmith `*-convention` rules. CI runs the same checks. The tests never reach a T3 Code server.

## Conventions

### T3 Code

- Every read and write goes through `t3wire`. The `t3` command is used only for `t3 auth session list`, `issue` and `revoke`, on this machine or over SSH.
- The shapes of records follow `packages/contracts/src/orchestrationV2.ts` of T3 Code v0.1.17. Rows of the shell stream have no `runtime` or `latestRun`; `t3-agent--thread-runtime` and `t3-agent--thread-latest-run` derive them as the web client does.
- `t3wire` prints a failure as an `error` line on standard output. Use `t3-agent--call`, which keeps its `Code`. Only `unauthorized` renews a token, once, and only for a token that t3-agent issued.
- Pass payloads, answers and feedback through standard input (`file:///dev/stdin`), never as arguments or temporary files. Tokens go through `--token file://` from `$XDG_STATE_HOME/t3-agent/tokens` (directory 0700, files 0600).
- An operate token is issued when a command that you give first writes, never for reading. `t3-agent--visit` with AUTO marks a thread as read only with an operate token that exists, and neither issues nor renews one.
- `t3wire` reads a server that it finds itself with a session of its own. A server with `:server-url` gets a read token from t3-agent, on this machine or over SSH.
- Commands run without `T3_SERVER_URL` and `T3_TOKEN`, so that only `t3-agent-servers` chooses the server and token.
- `visitedAt` is not before the end of the run and the last change of the thread, because the server's clock can be ahead. Send `opened` only when a thread buffer is opened.
- New threads take `settings.defaultRuntimeMode` of the server configuration, and `full-access` without it.
- Pass paths from the server through `t3-agent--resolve-path` or `t3-agent--local-path` before any file operation. They refuse TRAMP syntax; only `:ssh-host` names a remote host.
- Keep one command id for all tries of the same command, so that the server runs it once.
- Write an empty JSON array as `[]` and false as `:false`; `nil` becomes `{}`.
- A snapshot collects in a staging area between `reset` and `synchronized`, and then replaces what is shown.

### Emacs Lisp

- Prefix every symbol with `t3-agent-`; private symbols use `t3-agent--`.
- Faces only inherit from standard faces: a `defface` has `:inherit` and no other attribute.
- `C-c` with a letter and `F5` to `F9` belong to the user. The composer binds only `C-c C-<letter>`.
- Asynchronous calls use vow. Only commands that need a list before they can ask wait, with `vow-wait`.
- Drawing a timeline changes only the text that differs, so that point and the scroll position stay. Fold with symbols in a list as the `invisible` property, never with ellipsis entries in `buffer-invisibility-spec`.
- Build header lines with `t3-agent--fit-header`, which cuts fields to the window width and escapes `%`, and key hints with `t3-agent--key-hint`. Elsewhere in a header line, escape `%` with `t3-agent--escape-percent`.
- Rendered Markdown depends only on the text and on what `t3-agent-timeline--item-inputs` lists, because blocks with the same inputs are not drawn again. Look up anything else, such as whether a linked thread exists, when a button is pressed.
- Code blocks run only the major modes of `t3-agent-timeline--code-modes`, without their hooks and as untrusted content. Never make a function name from the text of a message.
- Do not write U+00B7, U+30FB, U+2014, U+00B6 or U+00A7 anywhere; marks and separators in the buffers are ASCII.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release at the time the package is created.
- When a workflow or a `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
