# UFlu

An interactive outbreak-control game for teaching epidemic dynamics.
Students play a stochastic epidemic simulation in their browser (Shinylive,
with an Rcpp simulator compiled to WebAssembly); the instructor's Shiny
master app collects the class's results and shows how decisions and chance
shaped the outcomes.

**Status: Phase 0 (de-risking spike).** See `PLAN.md` and `UFlu-Specification.md`.

| Folder | What it is |
|---|---|
| `uflusim/` | R package: Rcpp epidemic simulators (built to WebAssembly by r-universe) |
| `client/` | Shinylive student app (published to GitHub Pages) |
| `master/` | Shiny instructor app (runs on the instructor's laptop) |
| `relay-worker/` | Cloudflare Worker: class codes and result relay |
| `tools/` | Build and run scripts |

Licence: GPL-3.0-or-later (code). Illustrations: see `CREDITS.md`.
