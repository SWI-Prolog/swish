# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

SWISH is a web-based SWI-Prolog environment: a Prolog HTTP server (pengines,
sandboxing, storage) plus a client-side JavaScript application. It tracks the
SWI-Prolog *development* version closely; newer library features are often
assumed.

## Running and building

- Run for development: `swipl run.pl [--port=Port] [--public]` → http://localhost:3050/
  (interactive toplevel; `?- make.` reloads changed Prolog sources).
- Run as service: `./daemon.pl --help` (also handles HTTPS).
- No build step is needed to run from source. JavaScript deps: `yarn && make src`
  (or `make yarn-zip`). Packs (git submodules under `pack/`): `make packs`
  (controlled by `PACKS` in `Makefile`).
- Minified assets: `make min` (needs r.js, clean-css, uglify-js); `make clean`
  removes them. `lib/page.pl` serves `web/js/swish-min.js` / `web/css/swish-min.css`
  when present, otherwise full sources; `?- debug(nominified).` forces sources.
  After changing JS, the stale minified build will be served unless removed/rebuilt.

## Tests

Tests are plunit files in `test/` and are run from Prolog, from inside `test/`
(they use relative paths such as `diff/f0.txt` and `'../lib/...'`):

    cd test && swipl -g test_patch -t halt test_patch.pl

A single unit/test: `run_tests(patch)` or `run_tests(patch:simple)`.
There is no comprehensive test suite; most verification is done by running the
server. `lib/replay.pl` replays pengine sessions from an extended HTTP log
(see `config-available/logging.pl`) against a running server for debugging
crashes/leaks (`run_replay.pl`, `stress/`).

## Architecture

- **Entry points:** `run.pl`/`daemon.pl` → `server.pl` (HTTP server) → `swish.pl`
  (module `swish_app`: loads `lib/*`, declares the `swish` pengine application,
  then loads configuration).
- **Configuration:** every `*.pl` in `config-enabled/` is loaded alphabetically
  at startup. `config-available/` holds templates to symlink/copy there (auth,
  redis, email, R, logging, rlimit, …; see `config-available/README.md`).
  `config-enabled/` is local deployment state, not something to edit casually.
  File search paths (`data`, `config_enabled`, `config`, `swish_web`, `js`, …)
  are set up in `lib/paths.pl`; local dirs take precedence over the source tree.
- **Client config:** `lib/config.pl` serves `swish_config.json` built from
  multifile `swish_config:config/2`; the JS (`web/js/config.js`) uses it for
  HTTP locations instead of hard-coded paths so SWISH can be rebased/embedded.
- **Pages:** `lib/page.pl` generates the main page (and fragments for embedding
  in other SWI-Prolog web apps); `web/swish.html` is a static alternative.
- **Execution:** queries run as pengines in the `swish` application, sandboxed
  unless the user is authorized (`lib/authenticate.pl`, `lib/pep.pl` policy
  enforcement, `lib/plugin/` login/auth plugins). Output rendering of answers is
  pluggable: `lib/render.pl` + renderers in `lib/render/` (`:- use_rendering(...)`).
- **Storage:** `lib/storage.pl` stores programs/notebooks in a git-like
  content-addressed store `lib/gitty.pl` with backends `gitty_driver_files.pl`
  (default, under `data/`) and `gitty_driver_bdb.pl`. Chat, search, avatars,
  profiles, notifications build on this.
- **Clustering:** optional Redis (`lib/swish_redis.pl`, `config-available/redis_*.pl`)
  shares gitty data, chat and pengine events between multiple SWISH nodes.
- **Client:** `web/js/` — jQuery plugins loaded with RequireJS (`swish.js` builds
  the page; `runner.js`/`answer.js` drive pengines; `editor.js` wraps CodeMirror
  with Prolog modes in `web/js/codemirror`; `notebook.js` for `.swinb`).
  See `web/js/README.md`. CSS in `web/css/`; third-party JS in `web/node_modules`
  (patched via `web/patches`, `make -C web patch`).
- **Profiles/examples:** `profiles/` provides the initial program/notebook
  templates offered on "new"; `examples/` holds the bundled examples.

## Conventions

- Prolog modules carry the BSD-2 license header and PlDoc comments (`%!`,
  `/** <module> */`); follow the existing style (tabs/4-space mix as in the file).
- Commit messages use SWI-Prolog style prefixes (`FIXED:`, `ENHANCED:`,
  `ADDED:`, `SECURITY:`) only for changes that affect SWISH users;
  other commits have a plain short description.
