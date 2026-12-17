# UFlu master app (instructor)

The instructor's side of UFlu. It runs as ordinary Shiny on your laptop, opens
class sessions on the relay, shows students how to join, and collects their
results as they finish.

## Setup (once)

1. Install the packages:
   ```r
   install.packages(c("shiny", "bslib", "httr2", "DBI", "RSQLite", "qrcode", "jsonlite", "callr", "DT"))
   install.packages("uflusim", repos = c("https://monkeymyshkin.r-universe.dev", "https://cloud.r-project.org"))
   ```
   Use the same `uflusim` version as the student app (see the version under
   the app's start screen). Games from a different version are flagged.
2. Copy `.Renviron.example` to `master/.Renviron` and fill in the relay
   address and your instructor token. **Never commit `.Renviron`.**

## Running a class

```sh
cd master && Rscript -e 'shiny::runApp(launch.browser = TRUE)'
```

| Tab | Use it to |
|---|---|
| **Join** | Pick the scenario and press **Start a new class**. Project this screen: students scan the QR code, type the 6-character code at monkeymyshkin.github.io/UFlu, or open the link (use **Copy student link** to paste it into Moodle or Teams). The counters show how many have joined and how many results are in. Expand the card (bottom-right icon) for full screen. |
| **Class** | Deaths against cost for every game, with the exemplar strategies behind; everyone's epidemic curves; who did what, when; the spread of outcomes; and a table (CSV download). Click a point, row or table line to select a student: they're highlighted in every view. |
| **Call on someone** | Filter by a choice (e.g. "started Lockdown by week 6", "lifted then re-imposed") or an outcome (most deaths, best trade-offs, hospitals overwhelmed, nearest the point you clicked), then **Pick a student**. Their anonymous nickname appears large, with their game. Students already called are skipped until everyone matching has been called. |
| **Chance** | The exemplar strategies (from the scenario's `exemplars.yaml`) each replayed 500 times: fan charts, outcome spreads and how often the outbreak died out by chance, next to your class. Runs in the background when a class opens (about 15 s; cached afterwards). |
| **Replay** | Check a game (the seed and choices reproduce the reported results exactly), then **How much was luck?** replays the same choices 500 times with different luck. |
| **Sessions** | Earlier classes on this laptop: view, reopen, close, or delete (from the laptop and the relay). **Create a demo class** adds simulated students for rehearsing. |

- **Close class** (Join tab) stops further results. Closing the browser tab does
  *not* close the class, and if the app is restarted it resumes the open class.
- **If the relay is unreachable**, students still finish their game and get a
  results code (`UFLU1.…`). Paste it into **Paste a student's results code**.
- Results are kept in `master/data/results.db` (not in git). The relay deletes
  everything after 7 days.
- No rankings or leaderboard anywhere: tables are in arrival order.

## Checks on arrival

Each result is checked before it's stored. Malformed results are rejected (and
counted); doubtful ones are kept with a ⚠ note in the table: played on another
scenario file or `uflusim` version, a replay that doesn't reproduce the
reported results, a result for another class, or a pasted practice game. The
same game arriving twice (relay retry and pasted code) is stored once.

## Tests

```sh
Rscript -e 'testthat::test_dir("master/tests/testthat")'   # from the repo root
```
