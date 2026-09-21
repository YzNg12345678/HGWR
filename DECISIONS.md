# hgwr_burglary_study decision log

One entry per decision the guidebook left to the implementer. Reason always included.

- **D1 — Residential exposure source.** No Census 2021 "household spaces (occupied + vacant)"
  table is present locally; only `ts041-number-of-households.csv` ("Number of Households",
  occupied households only) is available at ward level. Per instruction, "residential
  population" data in this study is treated as the dwelling proxy: `ts041` is used as
  `dwellings` in `offset(log(dwellings))` for the RES model, consistent with how the prior
  (now-deleted) `hgwr_study` sub-project already used it for the same role. Caveat carried into
  the methods section: this undercounts vacant dwellings, which the guidebook's own rationale
  (`plan.md` §4, "a vacant dwelling is still a burglary target") flags as a real limitation, not
  a cosmetic one.
- **D2 — Burglary category mapping.** Verified empirically against both MPS LSOA files
  (historical: 202008-202407; recent: 202409-202608) rather than assumed. `DOMESTIC BURGLARY`
  (active 202008-202307, ~3-4k/month) hands over cleanly to the split `RES BURGLARY OF A HOME` +
  `RES BURGLARY OF UNCONNECTED BUILDING` from 202304-202305 onward (one-month transition blip in
  202304 where both partially appear; totals before/after the handover are comparable magnitude,
  confirming relabelling, not a rate change). `BURGLARY - RESIDENTIAL` appears twice total across
  6 years (202406, 202508) — noise, mapped to RES on label semantics. `BURGLARY BUSINESS AND
  COMMUNITY` is stable throughout, no transition. Full mapping lives in `config.yml
  category_map`. This matches the technical guide's explicit warning (§3) to verify labels
  before trusting them — confirmed a real step-change exists and is now excluded from entering
  the model as a spurious trend.
- **D3 — Centrality road-class field.** Used `road_network`'s `routehierarchy` field (10 distinct
  values: Motorway, A Road [+ A Road Primary], B Road, Minor Road, Local Road, Secondary/Local
  Access Road variants) rather than the coarser `roadclassification` field (7 values, mostly
  "Unclassified"/"Not Classified"), since `routehierarchy` separates major-route from
  local-access streets more finely — the exact distinction `centrality_weighted` and
  `centrality_local` need. Weights in `config.yml centrality.road_class_weights`.
- **D5 — City of London: one unit, not 25 civic wards (flagged deviation from plan wording).**
  The plan states City of London should be "an ordinary ward — no exclusion, no dissolution."
  Empirically, every 2021 Census ward-level product (TS041, TS044, and — by the same NOMIS
  ward-geography list — every other ward table used here) publishes City of London as **one**
  combined row keyed `E09000001`; the 25 individual civic wards (Aldersgate, Cripplegate,
  Portsoken, etc.) are not a selectable ward-level geography anywhere in the products checked.
  This is a structural absence, not a suppression-by-population-size issue I could route around.
  Per explicit user confirmation, City of London is modelled as one unit (`E09000001`). **J =
  680** (679 ordinary London wards + this one unit) — matching what the deleted prior study had
  already independently landed on for the same underlying reason, not a coincidence.
  `config.geography.ward_count = 680`. The `ldn_wards_2022.gpkg` boundary file's 25 individual
  City ward polygons must be unioned into one `E09000001` geometry (centroid computed after
  union) before any ward-level join.
- **D6 — Deprivation source.** No local deprivation data existed. Fetched IMD2019 File 7 (LSOA11,
  all domains, scores/ranks/deciles + mid-2015 population denominators) directly from
  `assets.publishing.service.gov.uk` (the official gov.uk statistical release), and the ONS
  Geoportal's "LSOA(2011) to LSOA(2021) to LAD(2022) Exact Fit Lookup (V3)" to bridge LSOA11 →
  LSOA21 → WD22 ward (chaining onto the LSOA21→ward lookup already in use for crime). Ward-level
  `deprivation` = population-weighted mean of the IMD2019 overall score across constituent
  LSOA11s (weight = each LSOA11's mid-2015 population from the IMD file itself; where an LSOA11
  split into multiple LSOA21 children, the parent's score and population are shared identically
  across children rather than fractionally split, since IMD doesn't publish a finer breakdown).
  Files: `data/raw/fetched/imd2019_file7_lsoa.csv`, `data/raw/fetched/lsoa11_lsoa21_lad22_lookup.csv`.
- **D7 — Employment density: resident-based proxy, not BRES.** True workplace-based employment
  (BRES) is unusable at the geography this study needs: ward-level BRES doesn't exist as a
  product at all, and LSOA-level BRES employee counts are suppressed for 4,659 of 4,835 London
  LSOAs (96%) under disclosure control — confirmed empirically by direct Nomis API query, not a
  fetch failure. Borough-level BRES is clean but would need floorspace-based areal interpolation
  down to wards. Per explicit user choice, `employment_density` instead uses `ts066` (resident
  economic activity, already local): employed residents (`Economically active (excluding
  full-time students): In employment` + `Economically active and a full-time student: In
  employment`) divided by ward area (km²). Carried into the methods write-up as a genuine
  construct-validity downgrade — this measures where people who work *live*, not where the jobs
  physically are, which is the wrong direction for a footprint/footfall guardianship mechanism in
  the COM model. Flagged, not hidden.
- **D8 — pct_flats source.** The local `ts044` backup (`data3_backup_659wards/`) had a
  structural gap (all City of London + all Tower Hamlets wards absent, not random suppression).
  Fetched a fresh TS044 (Accommodation type) bulk extract directly from Nomis's Census 2021 bulk
  download (`census2021-ts044-extra.zip`, the "extra geographies" bundle covering 2022 wards).
  Confirmed against the pinned 704-ward boundary file: covers 679/704 (only City of London's 25
  civic wards absent, consistent with D5 — resolved by modelling City as one unit, at which point
  coverage is complete: the fresh file does carry a single `E09000001` row). File:
  `data/raw/fetched/ts044_accommodation_ward.csv`. `pct_flats` = `In a purpose-built block of
  flats or tenement` ÷ `Total: All households` × 100.
- **D9 — Mixed-use variable construction.** The plan requires two separate mixed-use variables
  everywhere but doesn't spell out their construction from Verisk's `use` field. Following the
  plan's own §2 note that "dwelling-containing mixed-use buildings appear in *both*
  denominators": `pct_mixed_dwelling` = share of buildings in use-classes 12 (retail with
  office/residential above) or 23 (residential with retail on ground floor) — the two classes
  with a residential component; `pct_mixed_nondwelling` = share in 22 (office with retail on
  ground floor) or 50 (general commercial mixed use) — no residential component. Both as % of
  all buildings in the ward.
- **D10 — 2024 excluded (mid-series data gap).** `202408` (August 2024) is absent from both
  crime files (historical ends `202407`, recent starts `202409`) — a genuine one-month gap, not
  a trailing-partial-year issue like 2026. Per explicit user decision, 2024 is excluded from the
  panel entirely rather than kept at 11/12 months. Study years: **2021, 2022, 2023, 2025**
  (`config.years.include`). 2026 remains excluded as trailing-partial per plan §3 regardless.
- **D12 — City of London crime counts are a known jurisdictional undercount, not a
  finding.** After panel assembly, `E09000001` shows `res_count = 0` in every study year and
  `com_count` of 0-2/year. Verified against the raw MPS file directly: City of London LSOAs
  appear with only ~20 nonzero category-months total across the entire recent-file window,
  almost all zero. This matches expectation, not a join bug: the City of London is policed by
  the **City of London Police**, a force separate from the Metropolitan Police (MPS) that covers
  the other 32 boroughs. This MPS dataset was never going to capture most of the City's actual
  crime, since it isn't the responsible force there. City of London Police publish their own
  open crime data separately (not fetched here — out of scope unless asked for). Carry this
  forward explicitly: City of London's near-zero counts in this panel reflect a data-source
  jurisdiction gap, not a genuine low-crime estimate, and any HGWR local-coefficient surface at
  that location should be read with this caveat attached. Worth a sensitivity check
  (with/without City of London) at the robustness-matrix stage (plan sec13).
- **D13 — Centrality: distance-capped betweenness (computational necessity, flagged
  deviation).** The technical guide's §5 code (`centrality_edge_betweenness(weights = weight)`)
  implies unrestricted betweenness. Empirically infeasible at this network's size: London + 5km
  buffer clips to 616,116 edges/534,772 nodes; lossless topology simplification (merging
  degree-2 pass-through nodes, `sfnetworks::to_spatial_smooth`, does not change betweenness
  values) reduces this to 429,977 edges/348,633 nodes — still far too large for exact
  betweenness (Brandes' algorithm is O(VE)). Benchmarked directly: a 2000m shortest-path search
  radius runs in ~1 second; a 10km radius alone exceeded 2 minutes and was killed before
  completing; unrestricted (equivalent to an infinite radius) would be far worse still — likely
  many hours to days, in the same failure class the plan's own §12 warns about for HGWR's
  Stage-2 refit, just hitting a different pipeline step than anticipated. Per explicit user
  decision, all three centrality variants (`centrality_raw`, `centrality_weighted`,
  `centrality_local`) use a **2000m shortest-path cutoff** (`config.centrality.betweenness_cutoff_m`).
  This is not purely a computational workaround: radius-restricted betweenness/integration is
  the standard convention in the space-syntax literature the plan itself cites (Hillier's
  R=3, R=800m etc. local-radius measures) — a local-movement-scale reading is at least as
  theoretically defensible as an unbounded citywide one for a journey-to-crime mechanism.
  Documented as a deviation from the guide's literal formula, not a silent substitution.
- **D14 — Ambiguous road class after smoothing.** `to_spatial_smooth`'s merging of degree-2
  pass-through nodes sometimes bridges two original edges with different `routehierarchy` values
  (e.g. a Local Road transitioning to a Minor Road at a non-junction point); the merged edge's
  class becomes ambiguous, reported as `NA` (105,082 of 429,977 edges, 24.4%). These get a
  default "Minor Road" class weight (0.4) for `centrality_weighted`'s aggregation rather than
  being dropped — they still carry real length/connectivity, just uncertain class, and a
  mid-range default is a reasonable, disclosed approximation for a small per-edge weighting
  factor, not a structural decision worth pausing the pipeline over.
- **D15 — hgwrr 0.6.2 API specifics (technical guide's own warning realised).** The installed
  `hgwrr` 0.6.2's `hgwr()` kernel argument accepts `"bisquared"`, not `"bisquare"` as both the
  plan and technical guide spell it — confirmed via the package's own Rd docs
  (`kernel = c("gaussian", "bisquared")`). Using the actual installed API per the guide's own
  principle ("where this plan and existing code disagree on a convention, follow the code").
  Also confirmed empirically (not assumed): `(1 + year_c | ward)` — the plan's literal SLR
  syntax with an explicit intercept term — is accepted directly by this version (tested against
  the package's own `mulsam.test` example data before touching real data), so no workaround is
  needed here despite the deleted prior study's own DECISIONS.md having needed one against
  whatever version it ran.
  **GLSW F-test + bootstrap:** rather than hand-rolling the technical guide's §11 manual
  ward-resampling bootstrap code, this uses the package's own native, purpose-built tools:
  `hgwr(..., f_test = TRUE)` returns `$f_test` (F value/df1/df2/p-value per GLSW term, including
  Intercept), and `spatial_hetero_test(fit, round = 199)` runs the package's own bootstrap test of
  spatial heterogeneity in the fitted GLSW coefficients. This satisfies the plan's sec8 intent
  (independent F-test + bootstrap, concordance rule) using validated package internals instead of
  a slower, more error-prone reimplementation — confirmed via benchmarking this is also the fast
  Stage-1 path the plan's sec12 describes (~23s per CV-bandwidth fit, ~2.8s/bootstrap round, so
  ~10 min per model at 199 rounds), not the 47h Stage-2 refit trap.
  **Coordinate/group alignment** (technical guide sec9's central warning) verified empirically
  against real data before any real fit was trusted: `fit$groups` after fitting was confirmed
  `identical()` to `levels(factor(panel$ward_code))`, validating the guide's own
  arrange-then-slice-match coords construction pattern works correctly on this installed version.
- **D16 — hgwr() must be called at top level, not inside a wrapper function.**
  `spatial_hetero_test()` re-derives the model formula from the fitted object's stored call.
  Wrapping `hgwr(formula = ..., data = ..., ...)` inside a helper function whose own parameters
  are named `formula`/`data` corrupts that stored call once the wrapper returns (its local
  `formula`/`data` promises no longer resolve correctly) -- confirmed empirically: the initial
  06_hgwr_fits.R draft used a `run_hgwr(formula, data, ...)` wrapper and failed inside
  `spatial_hetero_test` with `Error in x$formula : object of type 'closure' is not subsettable`;
  removing the wrapper (calling `hgwr()` directly at the script's top level, matching how the
  package's own examples call it) fixed it with no other change. `06_hgwr_fits.R` calls `hgwr()`
  inline for both RES and COM rather than through a shared helper.
- **D17 — hgwrr's `$f_test` and bootstrap `$pv` shapes (two more undocumented traps).**
  `fit$f_test` is a list with **one element per GLSW term**, each a 4-vector
  `c(F, df1, df2, p)` — not, as the Rd docs' phrasing could be misread, one vector per
  statistic across all terms. First implementation got this backwards (`fit$f_test[[1]]` taken
  as "all F-values") and silently produced a garbled table (each term's row showed a mix of its
  own F/df1/df2/p values scattered across the wrong columns) that still ran without error.
  Caught by re-deriving the table from a fresh `str()` of a real fitted object rather than
  trusting the first version's output. Fix: `do.call(rbind, fit$f_test)` then take columns.
  Separately, `spatial_hetero_test()`'s returned `$pv` (p-values) is an **unnamed** vector, while
  its `$t0` is named and `$vars` holds the term names in matching order — `boot$pv[terms]`
  (name-indexing) silently returns all-`NA` with no warning; the fix is
  `boot$pv[match(terms, boot$vars)]`. Both caught before being reported as results; the actual
  corrected numbers appear in `outputs/tables/hgwr_glsw_results.csv`.
- **D4 — Standalone location.** New study lives entirely under
  `Publication/hgwr_burglary_study/`, independent of `paper1_burglary_mixeduse_london` (which
  keeps its manuscript, revision cycle, and other docs untouched). Raw data files are referenced
  in place via `config.yml` paths (census tables, ward boundaries, Verisk buildings, OS NGD road
  network already live under `paper1_burglary_mixeduse_london/data/raw/` and
  `Publication/roads_data_gla/`) rather than copied, per `data/raw/` being "never modified" for
  the source repo.
