# Local development

## Prerequisites

- [Nix](https://nixos.org/download) with flakes enabled.
- Optionally, [direnv](https://direnv.net/) — the repository has an `.envrc`
  that loads the dev shell automatically.

## Enter the development shell

```console
nix develop
```

Keep this shell open while working and run every command inside it. The shell
provides the Haskell toolchain (GHC, Cabal, fourmolu, HLS), the Elm toolchain
(`elm`, `elm-format`, `elm-test`), Node.js, `just`, `hledger`, and `python3`.

With direnv, run `direnv allow` once instead and the shell loads on entry.

## Run the example

Start the backend and frontend together:

```console
just dev
```

Then open <http://localhost:2345>.

- The frontend is a Vite dev server on port **2345** with a strict port. It
  proxies `/api` to the backend.
- The backend listens on `127.0.0.1:8080`.
- `just dev` uses [`hedger.example.yaml`](../hedger.example.yaml) and the
  synthetic journal at
  [`examples/india-us-portfolio-2023-2025.journal`](../examples/india-us-portfolio-2023-2025.journal).
  All data shown is synthetic.

To run the two halves in separate terminals instead:

```console
just dev-backend
just dev-frontend   # in another terminal
```

### Point the backend at a real journal

Supply your own configuration and journal through the environment:

```console
export HEDGER_CONFIG=/path/to/hedger.yaml
just dev-backend-real
```

The server reads a version-3 catalog with `--config`; journal paths,
per-ledger settings paths, and listener settings are defined in that file.
See [backend.md](backend.md) for every configuration option.

### Run a performance-sized journal

The repository ships generated 5,000- and 50,000-transaction journals for
performance work:

```console
just dev-backend-perf 5000
just dev-backend-perf 50000
```

These build an optimized backend (`-O2`) against the chosen fixture.

## README screenshots

The feature screenshots in [`docs/images/readme/`](images/readme/) are
generated from the example journal. Start the app with `just dev`, then run:

```console
just screenshots
```

The capture script drives Chrome through the DevTools protocol, captures the
same states in light and dark mode, and writes them to `light/` and `dark/`
subdirectories. It expects Chrome or Chromium; set `CHROME=/path/to/chrome` if
it cannot find one. Use `HEDGER_URL` to capture from a different frontend
address, or pass `--only=name[,name]` and `--theme=light|dark` after `just
screenshots` for a partial refresh.

## Backend tasks

Run from the repository root (or use the underlying commands in `backend/`):

```console
just build-backend          # cabal build --offline all
just test-backend           # cabal test --offline all
just coverage-backend       # coverage report, opens HTML
just format-backend         # fourmolu in place
just check-backend          # format, line length, cabal check, tests, journal check
```

Or directly:

```console
cd backend && cabal build --offline all
cd backend && cabal test --offline all
cd backend && cabal bench all
cd backend && cabal run hedger-server -- --config ../hedger.example.yaml
```

Cabal reuses `backend/dist-newstyle`, so narrow commands stay incremental. See
[performance.md](performance.md) for the benchmark suite.

`backend/default.nix` is generated from `backend/hedger-backend.cabal` by
`cabal2nix`. After changing dependencies, run `just update-backend-nix` and
commit the result. `just check-backend` verifies the file is current.

## Frontend tasks

```console
just build-frontend          # vite production build
just test-frontend           # elm-test + Node runtime-config/service-worker tests
just format-frontend         # elm-format in place
just check-frontend          # UI boundary, format, line length, elm-review, build, tests
```

Or directly:

```console
cd frontend-web && npm run dev      # Vite dev server
cd frontend-web && npm run build    # production build
cd frontend-web && npm test         # elm-test + Node runtime-config/service-worker tests
cd frontend-web && npm run test:sw  # Node runtime-config/service-worker tests only
cd frontend-web && npm run review   # elm-review
cd frontend-web && npm run format   # elm-format
```

## Checks and formatting

```console
just format        # format all Haskell, Elm, and Nix sources
just check         # backend checks + frontend checks
just check-nix     # evaluate the NixOS module checks
```

`just check` is the repository-mandated gate before handing work back. During
iteration, prefer the narrower `just check-backend`, `just check-frontend`,
`just check-nix`, or an even more specific recipe.

`nix flake check` runs the same checks in clean Nix derivations, including the
NixOS module evaluation check under `checks.<system>.nixos-modules`. Because
every source edit changes their input hash, it is not incremental; reserve it
for final Nix/CI verification, especially when Nix configuration changed. Use
`just check-nix` or `nix build path:.#checks.$(nix eval --raw --impure --expr
builtins.currentSystem).nixos-modules` for a lightweight targeted run.

Backend line length is 100 characters (`just check-backend-line-length`); frontend
Elm source is also checked at 100 characters, with `Main.elm` and
`TransactionsTest.elm` excluded.
