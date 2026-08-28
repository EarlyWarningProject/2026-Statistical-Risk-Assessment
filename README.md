# 2026 Statistical Risk Assessment

Early Warning Project (EWP), Simon-Skjodt Center for the Prevention of Genocide,
United States Holocaust Memorial Museum.

This repository produces the **2026–27 Statistical Risk Assessment**: for each of
168 countries, the estimated probability that a new mass killing begins in 2026
or 2027, based on data observed through 2025.

---

## Quick start

**Working directory matters.** Every script uses paths relative to the *parent*
of this repository, e.g. `read.csv("2026-Statistical-Risk-Assessment/3.Modeling/...")`.
Run everything from the directory that *contains* this repo:

```bash
cd /path/to/parent-of-repo
Rscript 2026-Statistical-Risk-Assessment/3.Modeling/model_27Aug2026.R
```

Stages 1 and 2 must be run before stage 3 if you are rebuilding from source data.
If you only want to reproduce the model from the prepared predictor file, run
stage 3 alone.

R 4.5.x. Packages: `dplyr`, `purrr`, `data.table`, `glmnet`, `ggplot2`, `pROC`,
`readxl`, `haven`, `zoo`, `tidyr`, `glue`, `vdemdata`, `WDI`, `httr`.

---

## What the model is

- **Outcome:** `mk_onset_1or2` — a new mass killing episode begins in either of the
  two years following the observation year. Includes both state-led and
  non-state-led episodes (132 and 28 of the 160 coded events respectively); the
  `includesnonstate` predictor flags the latter.
- **Estimator:** elastic-net logistic regression, `cv.glmnet(alpha = 0.5,
  family = "binomial")`, coefficients and predictions taken at `lambda.min`.
  `set.seed(90035)` is set inside `elogit.fit()` before each fit.
- **Predictors:** 39 (see `predictornames.fullest` in the modeling script).
- **Training set:** all country-years with `year <= 2023` and complete predictors
  (9,140 rows, 214 positives). 2023 is the most recent year whose two-year outcome
  window (2024–2025) is fully observed.
- **Test set:** the 168 country-years at `year == 2025`.

### Year bookkeeping — the thing most likely to go wrong

Because the outcome looks two years forward, three different cutoffs all shift
each cycle and must stay in sync:

| quantity | 2026 cycle | rule |
|---|---|---|
| last observed onset year | 2025 | as coded in the master event list |
| main model training cutoff | `year <= 2023` | last onset year − 2 |
| main model test/forecast year | `year == 2025` | last observed data year |
| first FOOS forecast origin | 1992 | first scored onset year − 2 |
| last FOOS forecast origin | 2024 | last scored onset year − 1 |
| last origin with valid *own* recall | 2023 | last onset year − 2 |
| scored onset years | 1994–2025 | `min(origin)+2` … `max(origin)+1` |

`mk_onset_1` and `mk_onset_2` are properly `NA` past the observable horizon, but
**`mk_onset_1or2` is not** — it is silently `0` there. Which of those you select
decides whether `complete.cases()` protects you:

- **Training** selections include `outcomenames` (which contain `mk_onset_1` and
  `mk_onset_2`), so unobservable rows *are* dropped. Setting the training cutoff
  to `year <= 2024` drops all 168 of the 2024 rows rather than training on
  fabricated zeros. Real safety net.
- The **test** selection inside `traintestyear()` takes only `mk_onset_1or2`, so
  it is *not* protected — all 168 rows survive with a fabricated outcome. This is
  why the origin-anchored recall from `getrecalls()` has to be capped explicitly
  (see the FOOS section): nothing else will catch it.

The 2025 script hard-coded `seq(1991, 2021)` for the FOOS series when the correct
endpoint for that cycle was 2020; that was corrected in the 13 Aug 2026 run, and
the origin range was reworked again on 26 Aug — see the FOOS section and the
changelog.

---

## Pipeline

### 1. `1.Buildcountryyears_and_mk_data/`

Builds the country-year grid and codes the mass-killing outcome variables.

- **Script:** `build_countryears_mkevents_2026.R`
- **Inputs:** `EWP mass killing events master list_2026.xlsx`
  (sheets: `mk_events`, ` Gleditsch ind states`), `countrynamesheet_complete.csv`
- **Outputs:** `basedata2026_13aug2026.{rds,csv}`
- Produces `mk_onset`, `mk_onset_count`, `mk_ongoing`, `mk_ongoing_count`,
  `mk_ever`, and the country-year grid (1934–2025).

The event list is supplied by USHMM each summer. Onset/ending changes adopted in
this cycle:

| change | country | year | type |
|---|---|---|---|
| onset | Mali | 2022 | state-led |
| onset | Sudan | 2023 | non-state-led (two RSF events → one country-year onset) |
| onset | Syria | 2025 | state-led |
| ending | Iraq | 2023 | non-state-led (last ongoing year 2023) |

Convention: an event's `endyear` is the **last year the episode was ongoing**.

### 2. `2.Make-new-base-data/`

Merges external predictors onto the country-year grid, transforms them, and fills
missingness.

- **Script:** `Adding-in-new-data-2026.Rmd`
- **Helpers:** `helper scripts/format_vdem.R` (**contains a hard-coded year that
  must be updated each cycle**), `helper scripts/cowtopitf2018.R`
- **Outputs:** `2025-alldata-2026-08-13.csv` (everything),
  `prepared2025predictors-2026-08-13.csv` (model variables, 1960+)

Most chunks are `eval = FALSE` and write cached artifacts into `input/`. Re-running
the notebook top to bottom will *not* refresh the external sources unless you flip
those chunks on.

#### Data sources and vintages used this cycle

| source | variables | vintage | notes |
|---|---|---|---|
| V-Dem (`vdemdata` pkg) | 15 political/civil-society vars | through **2025** | live; `input/vdem.Rdata` is the cached extract |
| V-Dem v11.1 (zip in `input/`) | legacy variables | 1934–2020 | historical only, not a stale copy of the above |
| World Bank WDI | popsize, gdp pc growth | through 2025 | API pull; needs `set_config(timeout(300))` |
| Maddison Project 2023 | gdp pc growth backfill | 2023 release | no new release |
| UN WPP | infant mortality | 2024 Revision | no new release |
| UCDP Battle-Related Deaths | battledeaths | **v26.1** (was v25.1) | dyadic version |
| Powell & Thyne | coup attempts | through 2025 | **the URL scrape stopped working in 2026**; now read from `input/pt_20260708.xlsx` |
| EPR / GROWup | discrimpop | **through 2020** | carried forward; all 168 countries flat 2020–2025 |
| HIEF (Draznova) | efindex | **through 2013** | carried forward (166 of 168 flat 2013–2025); where HIEF never covered a country, the static Alesina et al. 2003 `elf.ethnic` |
| OHCHR | ios.iccpr1 | 2026 check, no new ratifications | last change: Morocco 2022 |
| internal spreadsheets | region dummies | static | `reg.afr` is the omitted reference category |

### 3. `3.Modeling/`

- **Script:** `model_27Aug2026.R` (current). `model_26Aug2026.R` (FOOS fix, ROC
  and catchplot restored) and `model_13Aug2026.R` (original) are kept for
  comparison; see the changelog.
- **Input:** `prepared2025predictors-2026-08-13.csv`
- **Outputs** (suffixed with `savenameaffix`, currently `27Aug2026`):

| file | contents |
|---|---|
| `final_forecasts_data_*.csv` | headline deliverable: risk + rank for 2026–27, 2026-only, and the prior-cycle 2025–26 forecast, joined to all predictor values |
| `forecasts*.csv` | trimmed forecast table |
| `coefficients_*.csv` | elastic-net coefficients and odds ratios at `lambda.min` |
| `reg_model_dropouts_*.csv` | regularization-path drop-out order (variable importance proxy) |
| `main_full_cv_glmnet_object_*.rds` | fitted `cv.glmnet` object |
| `FOOSforecasts_*.csv` | forward-out-of-sample country-year forecasts, 1994–2025 |
| `catchplot_*.pdf` | empirical CDF of risk among countries that had onsets |
| `distplotFOOS_maxrisk2_*.pdf` | distribution of would-be forecast risk |

The script contains a deliberate `STOPHEREERROR` sentinel. Everything above it is
the production run; everything below (report averages, model comparisons) is meant
to be run interactively.

#### Forward-out-of-sample (FOOS) evaluation

A **forecast origin** *o* uses predictors observed in year *o*, trains on
country-years `<= o-2`, and outputs P(onset in *o+1* or *o+2*).

Turned around: each onset year *Y* is covered by exactly **two** origins —
*Y−1* (window Y, Y+1) and *Y−2* (window Y−1, Y). Origin *Y−3* covers Y−2 and Y−1
and does not reach Y. A country with an onset in *Y* counts as **caught** if
either covering forecast ranked it in the top 30
(`minrank2 = pmin(rank_prev, rank_two_years_prior)`).

Two different statistics come out of this loop, and they have **different data
requirements** — conflating them is what went wrong in the 13 Aug run:

| statistic | needs | last valid origin |
|---|---|---|
| **onset-anchored** recall (what we report) | `mk_onset` in year Y, plus ranks at origins Y−1, Y−2 | 2024 |
| **origin-anchored** recall (`recalldata_all`) | the origin's *own* full two-year window | 2023 |

The second is strictly tighter. Generate forecasts through origin 2024; cap
`recalldata_all` at 2023. An assertion now fails the run if any scored onset is
missing one of its two covering forecasts.

Headline accuracy this cycle: **recall@30 = 0.73 pooled** (30/41 onsets),
**0.79 averaging by year**; recall@10 = 0.32, recall@20 = 0.54. Eleven misses.

### 4. `4.Interpretation/`

Explains *why* each country sits where it does, by setting one predictor at a
time to its mean (or mode, for variables with ≤3 distinct values) and recording
how the predicted risk moves.

- **Document:** `interpretshifts_2026.Rmd` — knit from inside `4.Interpretation`
- **Sourced:** `scripts/master_plot_code.R`, `scripts/helpers.R`
- **Reads:** `../3.Modeling/main_full_cv_glmnet_object_<affix>.rds` and
  `final_forecasts_data_<affix>.csv`. Set `savenameaffix` in the setup chunk;
  a `stopifnot(file.exists(...))` fails fast if it is stale.
- **Outputs:** `interpretshifts_<date>.html`, `meanshifts_<date>.rds`,
  `bigshiftvariables_<date>.csv` (top 5 movers per country), `new_prediction_data_2.csv`

`scripts/master_map_code.R` and `scripts/generate_predictions.R` are **not part of
the pipeline** — neither is sourced. The map code depends on `maptools`, `rgeos`
and `rgdal`, all retired from CRAN in October 2023, so it will not run; reviving
those maps means rewriting against `sf`/`terra`. `generate_predictions.R` refers
to columns (`sftgcode`) the current stage-2 output no longer produces. Both carry
a header saying so.

The Shiny app (`shiny-2025/`, deployed by Vincent Bauer) lives outside the repo,
in the Dropbox archive.

---

## Annual update checklist

1. Get the updated mass killing event list from USHMM; record onsets/endings in the
   header comment of `build_countryears_mkevents_2026.R`.
2. Bump the "assume it lasted until YYYY" year and the `use_end_year` guards in
   stage 1 (four places).
3. Update the hard-coded year inside `helper scripts/format_vdem.R`.
4. Set `update_years` at the top of the stage-2 notebook.
5. Refresh external sources; note any version bumps in the table above.
6. Check whether the Powell & Thyne URL works again, or download a fresh sheet.
7. Update the three year cutoffs in stage 3 (training, test, FOOS) per the table
   in *Year bookkeeping*.
8. Set `savenameaffix`.
9. Run the missingness check at the end of stage 2 — it should show zero missing
   predictors in the new data year.
10. Set `savenameaffix` in the `4.Interpretation` setup chunk to match stage 3,
    knit `interpretshifts_<year>.Rmd`, and sanity-check the top-30 movers before
    release.

---

## Known issues

### Summary: what was found, and whether it changed any number

Everything below was verified by running it, not by reading. The short version:
**the published 2026-27 forecast never moved.** Only the accuracy statistics did,
and only because of the FOOS origin range.

| # | Issue | Stage | Fixed | Did it change a published number? |
|---|---|---|---|---|
| 1 | FOOS origin range one year short at each end | 3 | 26 Aug | **Yes** — 12 → 11 misses; recall@30 .7073 → .7317 pooled, .7467 → .7867 by year. Forecast table unchanged |
| 2 | ROC curve PDF not written | 3 | 26 Aug | No — missing output, now restored |
| 3 | `catchplot` styling regressed | 3 | 26 Aug | No — annotation was colliding with the panel border |
| 4 | `4.Interpretation` absent from the repo | 4 | 26 Aug | No — missing stage, now ported |
| 5 | `predictornames[-1]` silently dropped `widetargeting` | 4 | 27 Aug | No — `widetargeting`'s coefficient is 0 this year, so its shift is 0 everywhere. Would have mattered in a year where it is non-zero |
| 6 | Party-ban / region coherence guards always `FALSE` | 4 | 27 Aug | No — latent. All eight dummies have mode 0, so the guard was redundant given current data |
| 7 | Stale name `mk_ongoing_count_log` (missing `2`) | 4 | 27 Aug | No — the branches never fired; the correctly-named branch in the main loop did |
| 8 | `bigshiftvariables_*.csv` sign inverted | 4 | 27 Aug | **Yes, in a deliverable** — risk-raising factors were exported negative, disagreeing with `meanshifts_*.rds`. No code consumer, so safe to flip |
| 9 | Party-ban dummies had no reference category | 3 | 27 Aug | No — refit is bit-identical; the penalty was already zeroing `partyban.new.2`. Buys robustness, not a different answer |
| 17 | Backfill from future values | 2 | assessed | No — 2 country-years out of 9,631, one year deep, value 0, no onsets |
| 10 | V-Dem version not pinned; V-Dem restates back-history | 2 | open | **Not this year's forecast** — but it materially moved *last* year's baseline for Bangladesh (rank 18 → 8 on the same forecast year) |

Items 10–16 are open; see below. **Items 10 (V-Dem restatement) and 16 (`discrimpop`) are the ones to watch.**

### ⚠️ The standing concern: `discrimpop`

`discrimpop` carries **the largest coefficient in the model** — 1.01, odds ratio
2.75, well ahead of the next largest (`even_civilrights`, −0.83). Its source, the
EPR / GROWup dataset, has **not published past 2020**, so every country's value is
carried forward from its 2020 reading: **all 168 countries are flat across
2020–2025**, six years. Only two countries changed value between 2019 and 2020, so
in practice the series has been static since 2019. (Countries still differ from
each other — 37 distinct values in 2025, range 0–0.5 — it is the *time* dimension
that is dead.)

This is not currently distorting anything much — `discrimpop` is near-static within
country (mean within-country SD 0.033; zero within-country variation for 105 of 173
countries), so carrying it forward is a mild assumption. But the gap widens by a
year every cycle while the variable keeps doing the most work of any predictor in
the model. Two things follow:

- If EPR resumes publication, refreshing it should be a priority, and we should
  look at how much the forecasts move when it updates.
- If it does not, we should decide deliberately whether a five-plus-year-old
  measure of discriminated population should keep the largest coefficient in a
  forecast presented as current — or whether to down-weight it, substitute a
  live source, or say so explicitly in the public methodology.

Worth raising with USHMM rather than letting it drift.

### Resolved

1. ~~Syria 2025 reported as a miss.~~ FOOS origin range reworked (26 Aug). 12 → 11
   misses. Forecast outputs unchanged.
2. ~~ROC curve PDF no longer produced.~~ Restored, labelled with the AUC.
3. ~~`catchplot` styling regressed.~~ Axis padding and title/axis sizing restored.
4. ~~`4.Interpretation` missing.~~ Ported; see stage 4 above.
5. ~~`predictornames[-1]` drops a real predictor.~~ **Fixed 27 Aug.** The line was
   commented "drop the intercept", but the intercept had already been removed in
   the setup chunk; the second `[-1]` silently dropped **`widetargeting`**.
   Note this was *not* a disguised reference-category fix: `widetargeting` and
   `narrowtargeting` are **not** complements. They are two dummies of a
   three-level factor — no ongoing mass killing (8,222 country-years, both 0),
   ongoing with narrow targeting (313), ongoing with wide targeting (1,096) —
   whose reference level is already omitted. Nothing needed dropping. They are
   never both 1, and both are 0 whenever `mk_ongoing_count_log2 == 0`.
   `widetargeting` is now in the analysis; it still does not appear in
   `bigshiftvariables` this year, but for a legitimate reason — elastic net zeroed
   its coefficient, so its shift is exactly 0 for every country. 19 of the 39
   predictors are in that position.
6. ~~Party-ban and region coherence guards never fire.~~ **Fixed 27 Aug.**
   `colnames(newx)[predictornames[i]]` indexed an unnamed character vector *by
   name*, yielding `NA`, so the condition was always `FALSE`. Now
   `predictornames[i] %in% c(...)`. **This was latent, not active:** the guard sets
   `iter_mu[j] <- 0` and `iter_mu` is already `rep(mode, n)` with mode `0` for all
   eight dummies, so fixing it changes nothing numerically today. It would have
   mattered in any year where one of those modes came out 1.
   Related: the same "tied variables" problem is handled three different ways in
   that loop — correctly for `mk_ongoing_count_log2` → targeting flags, latently
   broken for party ban and region, and **not at all** in the reverse direction
   (shifting `widetargeting` leaves `mk_ongoing_count_log2` untouched, implying a
   country with an ongoing mass killing and no targeting type). Worth unifying.
7. ~~Stale variable name `mk_ongoing_count_log`.~~ **Fixed 27 Aug** in both places
   (mode-vs-mean prespecification, and the `shift_change` title logic).
8. ~~`bigshiftvariables_*.csv` sign convention inverted.~~ **Fixed 27 Aug.** The
   `-1 *` has been removed, so positive now means "raises risk", matching both the
   inline comment and `meanshifts_*.rds`. The two exports previously disagreed:
   the rds kept the raw convention and the csv was flipped. Safe to change — the
   Shiny app reads the **rds**, not the csv; `bigshiftvariables` has no code
   consumer, only human readers. Verified: Sudan `coup.try.5yr` now +0.07652,
   matching the rds exactly.
9. ~~Party-ban dummies have no reference category.~~ **Fixed 27 Aug in
   `model_27Aug2026.R`** by dropping `partyban.new.2` from `predictornames.fullest`.
   `partyban.new.0 + .1 + .2 = 1` for all 9,631 country-years, so all three plus
   the intercept were perfectly collinear. Category 2 is the largest (117 of 168
   countries in the forecast year) and is now the omitted reference by fiat rather
   than by the penalty's choice.
   **Impact: none.** The penalty had already been zeroing `partyban.new.2` exactly,
   so the refit is bit-identical — same coefficients, same risks, same ranks, same
   top-30 membership, same FOOS headline (11 misses, .7317 / .7867). Only 154 of
   5,215 FOOS country-years shift rank at all, and just three onsets (Russia 1995
   18→24, Nepal 1995 66→68, Afghanistan 1996 1→2), none crossing the top-30 line.
   The change buys robustness, not a different answer.

### Open — reproducibility

10. **We do not pin the V-Dem version.** Stage 2 calls `data(vdem)` from the
    `vdemdata` package, which serves whatever release is current at run time, and
    nothing in the repo records which release was used. V-Dem also **restates its
    back-history** with each release, so this is not merely a labelling gap —
    re-running an old script against a newer package does not reproduce the old
    numbers.

    Scale of the restatement this cycle, comparing the 2025 and 2026 prepared
    predictor files across the 9,463 overlapping country-years (1960–2024):
    **100% of country-years in every decade** had at least one revised source
    predictor, averaging 2.3–3.5 variables each. It is concentrated in
    `ses_power_dist` (9,208 cells), `freediscussion` (8,173) and `gdppcgrowth`
    (4,049). Most of it is small — median change under 2% of a standard deviation
    — and two of those three carry a zero coefficient this year. But binary V-Dem
    variables occasionally flip category, and those are not small: `even_civilrights`
    flipped for four countries, and it carries the second-largest coefficient in
    the model (−0.834, odds ×2.30).

    The clearest case is **Bangladesh**. Its 2024 `even_civilrights` was `1` in
    last cycle's data and `0` in this cycle's — matching `0` for 2018–2023 and `0`
    for 2025, so the old value now looks like a one-year anomaly V-Dem has
    withdrawn. Re-running the *same* forecast year (2024-origin) with current data
    moves Bangladesh from the published 3.77% / rank 18 to 6.83% / rank 8. Its
    apparent rise into this cycle's top ten is therefore almost entirely the
    baseline moving, not Bangladesh moving: within the current vintage
    `even_civilrights` did not change for Bangladesh between 2024 and 2025 at all.

    Two consequences worth holding onto:
    - Year-over-year comparisons — of country ranks *and* of accuracy statistics —
      are never quite apples-to-apples, because the training data is restated too.
    - The same exposure applies to the **current** forecast and we cannot yet see
      it. Everything above compares 2024, the only year present in both vintages.
      This cycle's forecast runs off 2025 values, which have no prior vintage to
      check against. If V-Dem restates 2025 next spring the way it restated 2024,
      we will only find out then.

    Minimum fix: record the `vdemdata` package version and the V-Dem release number
    in the repo each cycle. Better: pin the version. Worth doing before next cycle:
    check historically how often V-Dem's most recent year gets revised in the
    following release — if the newest year is systematically the least stable, that
    is a quantifiable reason to discount movement in it.

### Open — hygiene

11. **Dead line:** `colnames(elastic.model$beta) <- colnames(predictornames.fullest)`
    assigns `NULL` (`colnames()` of a character vector).
12. **`View(finalresults)`** is in the production path and fails non-interactively.
13. **Duplicate-ccode check disabled** in stage 1 — better as `stopifnot()` than a
    commented-out `View()`.
14. **Repo hygiene:** no `.Rproj` (2025 had one); ~108 MB of cached inputs
    committed; `FOOSforecasts_14Aug2026.gsheet` is a Google Drive shortcut stub
    that should not be tracked.
15. **Five country-years have an ongoing mass killing but neither targeting flag
    set.** Minor data quirk in the stage-1 event coding; worth a look.

### Assessed — data currency and lookahead

16. **`discrimpop` frozen since 2020, `efindex` since 2013.** See the standing
    concern above — `discrimpop` has the largest coefficient in the model and its
    source has not published in five years. `efindex` (HIEF, last release 2013) is
    the same shape of problem but with a much smaller coefficient; it is carried
    forward and, where HIEF never covered a country at all, replaced with the
    static Alesina et al. 2003 `elf.ethnic`.
17. **Backfill from future values — characterized, and immaterial.** Only two of
    the twelve fill operations in stage 2 use `fromLast = TRUE`:

    | variable | source coverage | backfilled country-years | detail |
    |---|---|---|---|
    | `efindex` | HIEF, 1945–2013 | **0** | every country's HIEF coverage starts at or before its first year in our data; the `fromLast` call is a no-op. 1,860 rows are carried *forward* (post-2013) and 430 use the Alesina `elf.ethnic` static substitute |
    | `discrimpop` | EPR, 1946–2020 | **2** | Croatia 1991 and Slovenia 1991, each filled from 1992 — a one-year gap, value 0 in both cases, neither an onset year. Both are Yugoslav-dissolution entry-year artifacts. 840 rows are carried *forward* (post-2020) |

    So the lookahead footprint is 2 country-years out of 9,631, one year deep,
    zero-valued, in non-onset years. Every other fill is carry-forward, which uses
    only past information and is fine. No effect on the FOOS numbers.

## Changelog

**2026 cycle, 27 Aug — later additions**
- Recorded the V-Dem restatement problem as known issue 10: we do not pin the
  V-Dem version, and V-Dem restates its back-history, so old scripts do not
  reproduce old numbers. Includes the Bangladesh worked example.

**2026 cycle, 27 Aug (`model_27Aug2026.R`, `interpretshifts_2026.Rmd`)**
- Dropped `partyban.new.2` so the party-ban dummies have an explicit omitted
  reference. Bit-identical refit — see known issue 9.
- Stage 4 fixes: restored `widetargeting` to the shift analysis (issue 5),
  corrected the party-ban/region guards (6), fixed the stale
  `mk_ongoing_count_log` name (7), and removed the sign inversion in
  `bigshiftvariables_*.csv` so positive now means "raises risk" (8).
- Characterized the stage-2 backfill: 2 lookahead country-years in total (16).

**2026 cycle, 26 Aug (`model_26Aug2026.R`)**
- Ported `4.Interpretation` from the 2025 cycle: `rootdir` derived instead of
  hard-coded to one machine, model artifacts read from `../3.Modeling` instead of
  duplicated, years updated, unused `library()` calls trimmed (`reshape` was also
  masking `dplyr::rename`), and the two non-pipeline scripts marked as such.
- Restored the ROC curve PDF, now labelled with the AUC (0.824).
- Restored the `catchplot` axis padding and title/axis sizing.
- FOOS origin range now derived from the **onset years we want to score** rather
  than the reverse. Origins run 1992–2024 (was 1993–2023), so the first and last
  scored years get both covering forecasts like every year in between. The
  evaluation window is `min(origin)+2 … max(origin)+1` (was `+1 … +2`, one year
  too wide at each end).
- `recalldata_all` now carries an `origin` column and is capped at the last
  origin whose own two-year window is observed.
- Added an assertion that no scored onset is missing a covering forecast.
- Effect: 12 → 11 misses; recall@30 .7073 → .7317 pooled, .7467 → .7867 by year.
  Only Syria 2025 changes classification. Forecast outputs unchanged.
- Note the early end was never a data constraint: origin 1992 needs training data
  only through 1990, and the data begin in 1960. The series started at 1993
  because the loop was written that way.

**2026 cycle, 13 Aug (`model_13Aug2026.R`)**
- FOOS training series derived from the last observed onset year instead of
  hard-coded; corrects an off-by-one in the 2025 cycle. Correct as far as it
  went, but see 26 Aug above: removing the invalid origin also removed the
  accidental coverage it was providing at the final evaluation year.
- Fixed `paste(data_mk[, "mk_ethnic_flag"], ...)` → `"mk_ethnicflag"` in stage 1
  (the old code referenced a column that did not exist).
- Fixed the prior-year forecast column names, which had mismatched suffixes in
  2025 (`rank.2025and2026.from2025` held the from-2024 ranks).
- Rounding now applied only to forecast columns, not to every numeric column.
- UCDP v25.1 → v26.1; Powell & Thyne switched from URL scrape to local spreadsheet.
- `fwrite` → `write.csv` for the drop-out table.

**2025 cycle** (recorded here because the note was dropped from the stage-2
notebook): `repress_civilsoc` recoding changed from `1` if the V-Dem ordinal is 0,
to `1` if the V-Dem ordinal is 0, 1, **or 2**.
