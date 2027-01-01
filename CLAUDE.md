# ReversiHaskell

## Overview

ReversiHaskell serves a browser Reversi game. The Haskell server applies the game rules, chooses CPU moves, and returns drawing events to the shared page.

## Requirements

Use GHC 9.12.4 and cabal 3.14 or later. The system needs the libgmp and zlib development files.

## Commands

- `cabal update` updates the package index.
- `PORT=8080 cabal run exe:server` starts the server from the repository root. `PORT` defaults to 80.
- `cabal test all` runs `domain-test`, `adapter-test`, `web-test`, and `recorded-test`. The recorded test replays 102 recorded games and takes about 20 seconds.
- `.claude/receipt-check.sh` builds with `-Werror` and runs all tests. Add `quick` to skip the tests.
- `scripts/coverage.sh` runs the four test programs and requires at least 80% expression coverage. It uses GHC 9.12.4 or Docker.
- `scripts/shared-page.sh check` checks the shared page copy.
- `scripts/smoke-image.sh reversihaskell` checks a built Docker image.

## Architecture

`src/domain/` contains the board, rules, CPU, and game state. `src/usecase/` runs game operations. `src/adapter/` translates requests and builds replies. `src/web/` serves HTTP routes, assets, sessions, and cookies. `app/` starts the server; the HTTP listener is in `src/web/`. These are libraries within one Cabal package, and the package dependencies enforce the direction between layers.

The session store is in memory. After a restart, a game can be restored from the browser's game cookie. The store expires sessions after 24 hours and holds at most 10,000 entries.

A `ByteString` character literal keeps only the low 8 bits of each character. Encode Japanese text with `Data.Text.Encoding.encodeUtf8`.

Replies, cookies, and a new game must be evaluated while the game's `MVar` and the CPU-search semaphore are held. Otherwise Haskell laziness can move the CPU search into Warp after the locks have been released.

The number, order, and bounds of `Picker` calls are part of the recorded behavior contract. Preserve them when changing game or CPU logic.

Changing `reversihaskell.cabal` makes Docker rebuild the dependency layer of the image. The server runtime options `-maxN4 -A2m -qg` keep it within 512 MB.

## Shared hooks

The files in `.claude/hooks/shared-hooks.manifest` are exact copies from repo-standards, at the commit in `scripts/shared-hooks.conf`. CI fails when a copy differs. Change them in repo-standards, then run `scripts/shared-hooks.sh sync <SHA>` here with a commit of its `main`. Run `scripts/hooks-test.sh` after changing `.claude/` or `.agents/`.

## Testing

Run the relevant Cabal test suite after changing its code. The full suite command is `cabal test all`; `recorded-test` replays the 102 recorded games. Test expression coverage must stay at least 80%.

## Core principles

- Preserve the recorded behavior, including `Picker` calls and byte-for-byte replies and cookies.
- Keep dependencies flowing from `web` and `adapter` through `usecase` to `domain`.
- Keep the shared page copy in sync with its recorded version; make page changes in the shared page source and use the provided check script here.
- Keep server work that depends on a game's state inside the game's `MVar` and the search semaphore.

## Git workflow

`develop` is the default branch and the target for pull requests. A push to `master` deploys production and creates a GitHub Release. Pushes, pull requests, and merges require an explicit instruction in the current session.

The API Docs workflow builds Haddock for each public library with `scripts/api-docs.sh` and publishes it at https://yuta-yoshinaga.github.io/reversihaskell/. `scripts/audit.sh` checks `cabal.project.freeze` with osv-scanner; update its `sha256` value by hand when Renovate updates `version`. `scripts/library-watch.sh` reports newer Hackage versions because Renovate cannot track them. Run `.claude/hooks/audit.test.sh` and `.claude/hooks/library-watch.test.sh` with the hook test suite. The `land-pr` skill checks PR CI and review comments; `mutation-proof` checks a focused Haskell test against a temporary source mutation; `vacuous-test-hunter` reviews tests for missed behavior.

The Verify Deploy workflow checks production after pushes to `master` and daily. Render deploys `master` using the root Dockerfile. The service is `reversihaskell`, its health check is `/`, and its Build Filter is `Dockerfile, .dockerignore, reversihaskell.cabal, cabal.project, cabal.project.freeze, src/**, app/**, public/**`. Render reads `render.yaml` from `develop`. When adding a file used by the image, add it to this list and to Render's Build Filter. When changing Render's Build Filter, update `scripts/verify-deploy.sh` to keep its site file list in sync.

`/version` returns the commit that is running.

## Commit message format

Use Conventional Commits: `<type>[optional scope]: <description>`. Use a short, lowercase, imperative description without a period. Common types are `feat`, `fix`, `refactor`, `perf`, `docs`, `test`, `ci`, and `chore`.
