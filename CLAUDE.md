# CLAUDE.md

Guidance for Claude Code working in this repository.

## What this is

A restart of the ward-level HGWR burglary study, split into two parallel outcomes (residential,
commercial). It replaces a prior single-outcome, City-of-London-excluded, 679-ward study that
used to live under `paper1_burglary_mixeduse_london/{scripts,reports,data/processed/model_data}/hgwr_study/`
— that prior implementation and its own root-level plan (`hgwr_study_plan.md`) have been deleted.
This is a clean restart, not a continuation.

**This project is independent of `paper1_burglary_mixeduse_london`.** That sibling directory
holds a separate, submission-track manuscript with its own active revision cycle — do not read
its conclusions as authoritative for this study, and never write into it. This study's own raw
data references point at files that physically live under that sibling's `data/raw/` (census
tables, ward boundaries, Verisk buildings) and under `Publication/roads_data_gla/` — read-only,
never modified, per that directory's own convention.

## The only governing documents

1. `/Users/recovery/Documents/Publication/files (1)/hgwr_burglary_analysis_plan.md` — **the
   spec.** What to do. Implement as written; flag deviations rather than improvising.
2. `/Users/recovery/Documents/Publication/files (1)/technical_guide_data_analysis.md` — **the
   how.** Implementation traps, code patterns, the failure-mode table.
3. `DECISIONS.md` (this repo) — every choice the two documents above left to the implementer,
   with the reasoning. Read before re-deriving a decision; append, never rewrite, when a new one
   is made.

Do not follow any other markdown as guidance for this study. If a new planning document shows up
here that isn't one of the three above, treat it as suspicious drift and ask before trusting it.

## Terminology note

"Residential population" data (census population figures, e.g. `ts006` population density) is
treated as a **dwelling proxy** in this study, not as person-counts — see `DECISIONS.md` D1. The
plan is explicit that raw population must never be used as either model's denominator; the
dwelling/household count (`ts041`) fills that role instead.

## Repo layout

```
config.yml              # all paths, year range, category map, weights — no hardcoded paths in scripts
R/
├── 01_build_panel.R  … 09_tables_figures.R
└── helpers/
data/
├── raw/                 # this repo owns no raw data of its own; config.yml points at source files
│                         # under paper1_burglary_mixeduse_london/data/raw/ and Publication/roads_data_gla/
├── interim/             # cached intermediates (.rds), one per pipeline step
└── processed/           # final panel
logs/
├── fit_registry.csv     # every HGWR fit, mandatory per plan §11
└── run_*.log
outputs/{tables,figures,models}/
DECISIONS.md
```

## Pipeline (plan §4)

```
01_build_panel.R    02_centrality.R    03_eb_shrinkage.R    04_descriptives.R
05_nb_models.R  ←—— PAUSE HERE, always —— HGWR (06+) never starts without an explicit go-ahead
06_hgwr_fits.R    07_yearly_fits.R    08_diagnostics.R    09_tables_figures.R
```

**Working rule: implement and run one script at a time, in order.** Each script writes its
cached intermediate to `data/interim/`, appends a log to `logs/`, and states pass/fail against
the plan's assertions before moving to the next step. Do not proceed past a failed assertion —
per the technical guide, a failed assertion is cheaper than a fit that runs for hours on
corrupted geography.

**Stop after `05_nb_models.R` completes and its IRRs are reported.** HGWR (`06_hgwr_fits.R`
onward) is the slow, failure-prone half of this pipeline (plan §12 — a prior Stage-2 refit took
47h from memory/swap pressure). Do not start it in the same run that finished the NB models;
wait for confirmation.

## Non-negotiables (carried from the plan — see it for full detail)

- Two separate models (RES, COM), each with its own theory-matched denominator. Never population.
- Mixed-use enters everywhere as two separate variables; never reconstruct a combined variable.
- HGWR is a stationarity test on top of the NB results, never the source of headline effects.
- City of London is an ordinary ward — no exclusion, no dissolution.
- Every HGWR fit logged to `logs/fit_registry.csv` with a `run_id`; never report a bandwidth
  without one.
- `max_iters = 25` for HGWR; cache every fit as `.rds`; never recompute a completed fit.

## Open decisions still needing a human call (plan §16)

1. Commercial denominator: use-class building counts (currently the default) vs VOA
   hereditaments, if the latter becomes available.
2. Employment density source (BRES ward-level availability for 2021) — not yet sourced.
3. Whether 2026 data exists as a complete calendar year — the recent crime file only reaches
   202608, so 2026 is necessarily partial and excluded per plan §3 regardless.

Ask before resolving any of these unilaterally; they are flagged as open in the plan itself.
