# Writing a UFlu scenario

Each scenario is a folder here with three things:

| File | Who sees it | What it holds |
|---|---|---|
| `scenario.yaml` | **Students** (shipped to their browsers) | The outbreak, interventions, events, costs and all the text |
| `exemplars.yaml` | Instructor only (**never** shipped) | Fixed strategies the master app replays many times |
| `img/` | Students | Illustrations: WebP, about 800 px (`Rscript tools/compress_images.R`) |

Check your work with `Rscript tools/validate_scenarios.R` from the repo root. It lists **every** problem at once, with its location, e.g. `interventions[2].effect.target: must be a list of groups drawn from: low, high`.

`prototype/` is a complete, commented example. Start by copying it.

## `scenario.yaml` at a glance

```yaml
schema_version: 1
id: my-scenario            # lower case, digits and hyphens
version: 0.1.0             # bump when you change it: results record the version and a hash
title: "..."
logo: img/logo.webp
intro: { image: img/..., alt: "...", text: "..." }

simulator: seir2_erlang    # the model; see uflusim::simulators()
population: { N: 145700, groups: [low, high], prop: [0.8, 0.2] }
parameters:                # passed to uflusim::seir2_params()
  R0: 1.5                  # or beta0, or a 2x2 beta matrix
  latent_mean: 2           # days
  latent_shape: 2          # whole number
  infectious_mean: 3
  infectious_shape: 2
  rel_susceptibility: [1, 1]
  ifr: [0.0001, 0.01]      # chance an infection is fatal, per group
initial: { infectious: [3, 0] }        # optional exposed: [.., ..]
time: { reporting_interval_days: 7, horizon_intervals: 26, end_on_extinction: true }
surveillance:              # what students see (all optional)
  case_definition: recovery            # infection | onset | recovery
  reporting_fraction: 1.0              # share of cases that get reported
  reporting_delay_intervals: 0
interventions: [...]       # on/off measures students choose each interval
events: [...]              # things that happen to them
outcomes: { costs: { per_case: 500, per_death: 2000000 }, case_cost_basis: true_cases }
news: [...]                # the ticker
end_screens: { good: img/..., good_alt: ..., good_title: ..., good_text: ..., bad: ..., bad_alt: ..., bad_title: ..., bad_text: ..., good_when: "total_cost < 1e9" }
credits: { images: "..." }
```

### Interventions

```yaml
- id: lockdown                       # lower case, digits, underscores
  label: "Lockdown"
  image: img/lockdown.webp
  alt: "Describe the picture for screen readers"
  tooltip: "Shown on hover or tap"
  effect: { type: sus_multiplier, target: [low, high], value: 0.15 }   # 85% less transmission
  cost_per_day: 3500000
  news_on: "..."                     # optional ticker text when switched on/off
  news_off: "..."
```

Effects on the same group multiply: school closure (0.75) plus lockdown (0.15) gives 0.1125.

### Events

```yaml
- id: hospital_overload
  type: threshold            # threshold | random | scheduled
  condition: "prevalence > 100"
  reversible: true           # switches off again when the condition stops holding
  effect: { type: mortality_multiplier, target: [low, high], value: 10 }
  on:  { image: ..., alt: ..., title: "...", text: "..." }   # pop-up when it starts
  off: { image: ..., alt: ..., title: "...", text: "..." }   # pop-up when it ends (optional)
```

`random` events take `probability` (per interval, plus an optional `condition`); `scheduled` events take `at_interval`. Both can have `duration_intervals` and `repeat: true`.

## Conditions

Used by events, news items, `good_when` and exemplar rules. A condition compares a variable with a number, combined with `&` (and), `|` (or), `!` (not) and brackets:

```
reported_cases > 200 & week >= 4
active.lockdown == 1 & growth < -0.1
total_cost < 1_000_000_000
```

| Variable | Meaning |
|---|---|
| `week`, `interval` | reporting interval just finished |
| `reported_cases`, `true_cases` | new cases in that interval |
| `prevalence` | people infectious right now (true value; students don't see it) |
| `deaths`, `new_deaths` | cumulative, and in that interval |
| `total_cases`, `total_cost` | cumulative |
| `growth` | relative change in reported cases (0.2 = up 20%) |
| `active.<id>` | 1 if that intervention is on |

Conditions are parsed, never run as R code. A comparison with a missing value (e.g. `growth` in week 1) is false.

## Text

Text can include `{placeholders}`: `{week}`, `{reported_cases}`, `{true_cases}`, `{prevalence}`, `{deaths}`, `{new_deaths}`, `{total_cases}`, `{total_cost}` (shown as £1.2bn), `{growth_pct}` (size of the change; write "up" or "down" yourself) and `{horizon}`. Text supports basic Markdown (`**bold**`, paragraphs).

News items are checked in order and the first whose `when` holds is shown, so finish with `when: "TRUE"`.

## YAML notes

- Only `true` and `false` are yes/no values. `on`, `off`, `yes`, `no` and `N` are ordinary text, so `on:` and `N:` work as keys.
- Quote text containing `:` or `#`, and quote week ranges: `["3-10"]`.
- Keys reserved for later versions (`min_duration_intervals`, `switch_cost`) are rejected for now.

## `exemplars.yaml`

```yaml
scenario: uflu-cambridge     # must match the scenario's id
replicates: 500
exemplars:
  - id: early_lockdown
    label: "Lock down early, weeks 3-10"
    schedule:
      lockdown: ["3-10"]           # weeks: "3-10", 12, "1-4, 8"
  - id: reactive
    label: "Lock down at 200 cases a week; lift below 50"
    rules:
      - intervention: lockdown
        on: "reported_cases > 200"  # checked at the start of each week on last week's data
        off: "reported_cases < 50"
```

Each intervention is controlled by a schedule or a rule, not both. Anything not mentioned stays off.
