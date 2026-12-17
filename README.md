# UFlu

An interactive outbreak-control game for teaching epidemic dynamics.
Students play a stochastic epidemic simulation in their browser (Shinylive,
with an Rcpp simulator compiled to WebAssembly); the instructor's Shiny
master app collects the class's results and shows how decisions and chance
shaped the outcomes.

**Status: prototype in progress (Phase 5 of 7: instructor app).** See `PLAN.md` and `UFlu-Specification.md`.

| Folder | What it is |
|---|---|
| `uflusim/` | R package: Rcpp epidemic simulators (built to WebAssembly by r-universe) |
| `client/` | Shinylive student app (published to GitHub Pages) |
| `master/` | Shiny instructor app (runs on the instructor's laptop; see `master/README.md`) |
| `relay-worker/` | Cloudflare Worker: class codes and result relay |
| `scenarios/` | Scenario files (see `scenarios/README.md`) |
| `shared/` | Nickname word list, used by the student app and the relay |
| `tools/` | Build and run scripts |

Licence: GPL-3.0-or-later (code). Illustrations: see `CREDITS.md`.

## Development

```sh
# Student app, natively (fast to iterate; uses the scenarios/ folder directly)
UFLU_RELAY_URL=https://uflu-relay.monkeymyshkin.workers.dev Rscript -e 'shiny::runApp("client")'
#   add ?session=CODE to the URL to play in an open class

# Student app as students get it (Shinylive), served locally
UFLU_RELAY_URL=... Rscript tools/build_client.R && python3 -m http.server -d site 8765 --bind 127.0.0.1

# Instructor app (needs master/.Renviron; see master/README.md)
cd master && Rscript -e 'shiny::runApp(launch.browser = TRUE)'

Rscript tools/validate_scenarios.R     # check every scenario
Rscript -e 'testthat::test_dir("master/tests/testthat")'   # master app tests
```

Pushing to `main` publishes the student app to GitHub Pages. The deploy waits for r-universe to publish the matching `uflusim` WebAssembly build first.
