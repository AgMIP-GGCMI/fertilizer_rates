# christoph_fert_scripts

R scripts that prepare gridded nitrogen-fertilizer application rates for the agriculture sector of the [Inter-Sectoral Impacts Model Intercomparison Project (ISIMIP)](https://www.isimip.org/), for two rounds: ISIMIP3b (group III) and ISIMIP4a/4b (groups I and II). The repository also builds the [NPKGRIDS gap-filled 0.5° N fertilizer product for AgMIP-GGCMI phase 4](#npkgrids-gap-filled-05-n-fertilizer-product-ggcmi-phase-4), which is the gap-filled NPKGRIDS baseline that ISIMIP4 is meant to switch to (see [Known limitations](#known-limitations)).

## What this does

Each round has its own entry script. Both produce per-crop, half-degree (0.5°), annual N-fertilizer application-rate NetCDF files for the same 15 GGCMI crops (`swh`, `wwh`, `mai`, `ri1`, `ri2`, `soy`, `mil`, `sor`, `pea`, `sgb`, `cas`, `rap`, `sun`, `nut`, `sgc`). For each crop, both combine:

- a **spatial baseline** (base map) of application rates in one base year, aggregated up to 0.5°, and
- a **temporal time series** at 0.5° from ISIMIP's socioeconomic inputs, indexed by the crop's functional type (`c3ann`, `c4ann`, `c3nfx`, `c3per`, `c4per`).

The rounds differ in their inputs, base year, and runs:

| | ISIMIP3b (group III) | ISIMIP4a/4b (groups I and II) |
| --- | --- | --- |
| Entry script | `fertilizer_scaling_isimip3b.R` | `fertilizer_scaling_isimip4.R` |
| Settings file | [fertilizer_scaling_isimip3b_settings.R](fertilizer_scaling_isimip3b_settings.R) | [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R) |
| Spatial baseline | Mueller et al. year-2000 sub-national application rates at 5 arc-minutes, aggregated to 0.5° by an unweighted mean | NPKGRIDS v1.08 2020 N application rates at 0.05°, aggregated to 0.5° by a mean weighted by CROPGRIDS v1.08 harvested area (see [ISIMIP4](#isimip4-groups-i-and-ii)) |
| Time series | ISIMIP3b `n-fertilizer-5crops` files (variables `fertl_c3ann` etc. in the histsoc file, `c3ann_fertl` etc. in the future files) | ISIMIP4a or ISIMIP4b `n-fertilizer-5crops` 30arcmin files (variables `c3ann_fertl` etc.) |
| Base year | 2000 | 2020 |
| Runs | `histsoc` (1850–2014) and futures, each SSP × IAM × GCM combination (2015–2100) | `4a-histsoc` (1850–2025), `4b-histsoc` (1850–2021), `4b-ssp1vlsoc-noadapt`, and `4b-ssp3hsoc-noadapt` (2022–2100) |
| Production sweep (SLURM) | `submit_fertilizer_scaling_isimip3b.jcf`, 465 tasks | `submit_fertilizer_scaling_isimip4.jcf`, 60 tasks |

### Scaling

The scaling method used in production is **lambda**, applied per grid cell, with Y the round's base year:

`scaled[t] = base_rate × [1 + (timeseries[t] − timeseries[Y]) / base_rate × (base_rate / timeseries[Y])^λ]`

With λ = 1 this reduces to the relative-change method below. Where the timeseries baseline is lower than the spatial baseline, λ = √(timeseries[Y] / base_rate) < 1, which dampens how strongly timeseries changes are amplified. In addition:

- results are clamped to 0–500 kg ha⁻¹ yr⁻¹;
- cells with a zero spatial baseline take the raw timeseries;
- cells whose base-year timeseries value is below 1 kg ha⁻¹ yr⁻¹ instead take `base_rate × timeseries[t] / timeseries[y*]`, where y* is the first year of the anchor series (below) in which the timeseries reaches 1. If the series never reaches 1, the cell takes the raw timeseries;
- **ISIMIP4 only:** years whose timeseries value is finite but below that 1 kg ha⁻¹ yr⁻¹ — this crop type had no industrial fertilizer yet — are set to 0; years whose timeseries is below its base-year value are additionally capped at the multiplicative estimate `base_rate × timeseries[t] / timeseries[Y]`. The cap is needed because for λ < 1 the anomaly cannot reach zero: it floors at the residual `base_rate × [1 − (base_rate / timeseries[Y])^(λ − 1)]` > 0 (≈18% of the base rate at a base/TS[Y] ratio of 2, more as the ratio grows), which shows pre-Haber-Bosch fertilization across whole regions where a modern detailed base map runs several times above the nationally allocated base-year series (1850 Russia or Australia). The cap equals the lambda result at `timeseries[Y]`, so the regimes join continuously, and years at or above the base-year level keep the lambda damping unchanged (series overshoots such as the late-Soviet peak, and all futures). ISIMIP3b has neither adjustment: its base map and timeseries[Y] are calibrated to each other (ratio ≈1, λ ≈1), so pre-industrial years already scale to ≈0 there;
- cells with no spatial baseline, and cells with a nonzero spatial baseline but no base-year timeseries value, are NA, and so is any cell in a year where its timeseries is NA.

Where timeseries[Y] and the anchor series come from depends on the round:

- **ISIMIP3b:** timeseries[2000] comes from the histsoc file, for the futures too. The anchor series is the run's own series (1850–2014 for histsoc, 2015–2100 for futures), so for histsoc y* can fall before 2000.
- **ISIMIP4:** every run, the 4a run included, takes timeseries[2020] and the anchor series (1850–2021) from the ISIMIP4b histsoc file. All ISIMIP4 runs therefore share one set of per-cell parameters (λ, timeseries[2020], y*); only timeseries[t] comes from the run's own series.

ISIMIP3b outputs go to a `lambda/` directory in its output tree; ISIMIP4, running a single method, writes directly into the scenario directories (see [ISIMIP4 outputs](#isimip4-outputs)).

An alternative **relative-change** method, `scaled[t] = base_rate × (timeseries[t] / timeseries[Y])`, is also implemented. It preserves the spatial pattern and applies the temporal trend as a multiplicative factor, writing to a parallel `relative/` directory; cells with a zero spatial baseline stay NA. It is not run in production, but can be enabled for comparison through `scaling_methods` for ISIMIP3b (see [Running one job](#running-one-job)) or `isimip4_scaling_methods` for ISIMIP4 (see [Running one ISIMIP4 job](#running-one-isimip4-job)). Each run also writes a diagnostics PDF per enabled method and, when both methods are enabled, a relative-vs-lambda comparison PDF.

## Usage

### Requirements

R with the packages `ncdf4`, `fields`, `abind`, `MASS`, and `testthat` (developed with R 4.5).

The repo's `.Rprofile` activates renv, which hides your usual R library whenever R starts in the repo root. So install the versions pinned in `renv.lock` once, from the repo root:

```bash
Rscript -e 'renv::restore()'
```

The lockfile also covers the dev and test tools (covr, lintr, DT, shiny, diffviewer, and their dependencies), and some locked versions are archived CRAN releases that need a source build (e.g. `fields` needs gfortran). If you only run the scripts, restore just what they load:

```bash
Rscript -e 'renv::restore(packages = c("ncdf4", "fields", "maps", "jsonlite", "abind", "MASS", "testthat"))'
```

Alternatively, use the devcontainer described in [DEVELOPMENT.md](DEVELOPMENT.md), which provides the packages (restored from `renv.lock`), or set `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE` to skip renv and use your own library, as `slurm_run_task.sh` (the job body both SLURM job scripts source) does.

Of the packages above, the NPKGRIDS pipeline loads `ncdf4`, `fields`, `maps`, and `jsonlite` (`maps` for the report maps, `jsonlite` for the `data.json` provenance files); `abind` and `MASS` belong to the scaling scripts.

### Input and output locations

By default the ISIMIP3b script reads its inputs from, and writes its outputs to, fixed paths on the PIK cluster (the `FERT_*` variables). The ISIMIP4 script's defaults are paths under `./data/`, relative to the repo root (the `FERT4_*` variables: `FERT4_GAPFILLED_PATH`, `FERT4_ISIMIP4A_PATH`, `FERT4_ISIMIP4B_PATH`, and `FERT4_OUTPUT_BASE_PATH`); the [ISIMIP4 production sweep](#isimip4-production-sweep-pik-cluster) shows what each of the four must point at. To point either script at other copies, set the variables in a `.Renviron` file — see [Input data and paths](DEVELOPMENT.md#input-data-and-paths), which also gives the expected layout under `data/`. The SLURM jobs skip `.Renviron`; see each round's production sweep. The NPKGRIDS pipeline has its own locations, in `npkgrids_pipeline_settings.R`, each overridable through the matching `NPKGRIDS_*_DIR` variable (see [Configuration](#configuration)).

## NPKGRIDS gap-filled 0.5° N fertilizer product (GGCMI phase 4)

Per-crop 0.5° nitrogen application-rate fields (`Nrate`, kg N/ha on harvested
area) for the 13 NPKGRIDS crops behind the 15 GGCMI crops, ready for GGCMI
phase 4. The product is **N-only**; P2O5/K2O are out of scope. The 15 GGCMI
crops map onto these 13 (`swh` and `wwh` share `wheat`, `ri1` and `ri2` share
`rice`), so one file covers both wheat crops and both rice crops.

The pipeline turns the raw 0.05° NPKGRIDS rates (Nguyen et al. 2024) and
CROPGRIDS areas (Tang et al. 2024) into `NPKGRIDS_0p5deg_gapfilled_<crop>.nc`
files that carry a rate on **all land**:

```
download  ->  aggregate 0.5°  ->  flag suspect low rates (report only)  ->
omit low quality + gap-fill  ->  verify  ->  final report
```

| stage | script | output |
|---|---|---|
| download | `download_nguyen_2024_npkgrids.R`, `download_tang_2024_CROPGRIDS.R` | raw 0.05° `.nc` trees + `data.json` provenance |
| aggregate | `aggregate_npkgrids_0p5deg.R` | `AGG_DIR/NPKGRIDS_0p5deg_<crop>.nc` |
| flag suspects | `tools/identify_too_low.R` | per-crop quality report + suspect low populations (`suspects.rds`, `quality_summary.rds`); informational only, rewritten in full on every run |
| gap-fill | `gapfill_npkgrids_0p5deg.R` | `GAP_DIR/NPKGRIDS_0p5deg_gapfilled_<crop>.nc` |
| verify | `tools/check_npkgrids_aggregation.R` | per-crop report PDF + 2×2 maps in `PLOT_DIR` |
| report | `tools/report_npkgrids_product.R` | final product report (PDF + CSVs) in `REPORT_DIR` |

Run everything end to end with `source("run_pipeline.R")` (per-stage switches
at the top); each stage can also be sourced on its own. Every stage takes its
settings from the shared configuration file rather than from arguments;
command-line arguments are the scaling scripts' style (see [Running one
job](#running-one-job)).

### Configuration

All steps share **`npkgrids_pipeline_settings.R`** — edit it once and the whole
pipeline follows:

- data locations (`NPKGRIDS_DIR`, `CROPGRIDS_DIR`, `AGG_DIR`, `GAP_DIR`,
  `PLOT_DIR`, `QUALSET_DIR`, `REPORT_DIR`), each overridable via the matching
  `NPKGRIDS_*_DIR` environment variable (e.g. in `.Renviron`);
- crop list `CROPS <- "ggcmi"` (preset; also `"all"` or an explicit vector —
  GGCMI is the default everywhere);
- nutrient (N), the `WEIGHT_VAR` area weight (`"harvarea"` or `"croparea"`,
  honoured by every stage: it names the variable read from the raw files, the
  area variable each output file writes, and the name every reader asks for),
  aggregation factor, reference year and the products' `_FillValue` (`MISSVAL`,
  the ISIMIP convention `1e+20`);
- the parameters of the low-population test that flags suspect rates for the
  report (`SUSPECT_GAP_*`, `SUSPECT_TAIL_SHARE`, `SUSPECT_BODY_SHARE`
  for separation, `SUSPECT_FENCE_K` for extremity, `SUSPECT_TAIL_RATE` for the
  descriptive tail). They influence the report only, never a product value.

The settings file also sources `npkgrids_common_functions.R`, the helpers the
stages share: the grid primitives (block sums and means, coordinate orientation
and nearest-axis alignment, the modal-country resample), the area-weighted mean
and quantiles, the input-file discovery that pins every per-crop read to the one
dataset version the raw directory's `data.json` names (so rates and areas cannot
come from different vintages), the shared country-mask build, and the stamped
hand-off reader/writer used between stages.

### Download the data

`download_nguyen_2024_npkgrids.R` (NPKGRIDS v1.08, figshare
doi:10.6084/m9.figshare.24616050) and `download_tang_2024_CROPGRIDS.R`
(CROPGRIDS v1.08, figshare doi:10.6084/m9.figshare.22491997) fetch the crop
NetCDF archives and country mask, verify figshare md5 checksums, unzip into
per-archive subfolders, and write `data.json` provenance files that describe the
**download itself**: the figshare record (DOI, citation, license, per-file md5),
this run's checksum outcome per file, and a header-level check of what arrived —
how many NetCDF files, which files contain each expected variable, and the grid
(dimensions, resolution, lon/lat range) read from a crop file. They say nothing
about the processing below, which is documented here and in the metadata the
product files carry. Re-running skips files that are already present with a
matching checksum, so the download stage is cheap to keep in the pipeline.
`data.json` is fully generated and is rewritten on each run (`FORCE_JSON <-
FALSE` keeps an existing file); should it hold a section the script does not
generate, the rewrite reports that instead of dropping it silently.

### Aggregation to 0.5°

`aggregate_npkgrids_0p5deg.R` computes, per crop and per 0.5° cell (a 10×10
group of native 0.05° cells), the harvested-area-weighted mean rate
(`rate_out = Σ rate·area / Σ area`, NA where the cell has no growing area —
mass-conserving) plus the weight itself summed over the cell, written under the
name set by `WEIGHT_VAR` (`harvarea` by default). A cell without harvested
area stays NA at this stage and gets a national or global value from the
gap-fill instead. The ISIMIP4 script reads these 0.5° files directly as its
base map (see [ISIMIP4 (groups I and II)](#isimip4-groups-i-and-ii)).

### Step 1: Omitting low-quality data

NPKGRIDS attaches source and quality metadata to every cell (`Nset`, `Nqual`);
the codes are documented in `tools/identify_too_low.R`'s header (sources 1–9
are data-backed, 10 = NEIGHBOR and 11 = CROPGROUP are NPKGRIDS' own
gap-fills). NPKGRIDS' self-fills are **low quality and never enter our
product**; the rules live in `gapfill_npkgrids_0p5deg.R`:

- **Own values are data-backed only.** A 0.5° cell's own value
  (`gapfill_level 0`) is the CROPGRIDS-area-weighted mean of its data-backed
  native 0.05° cells (`Nset` 1–9) — a single data-backed native cell is
  enough, no area minimum.
- **Self-fill-only cells are omitted.** If a cell's NPKGRIDS rate rests
  only on its own neighbour/crop-group fills, the value is omitted
  (`gapfill_level 3`) and our national/global fill is used instead.

`tools/diag_qual_set.R` reports the raw `Nqual`/`Nset` flags per crop ×
country (CSVs + scatter PDF in `QUALSET_DIR`) as the audit trail behind these
choices.

### Step 2: Flagging suspect low rates (reported, not removed)

NPKGRIDS derives its rates from national and subnational statistics and
spatializes them onto crop area: the tabulated sources (`Nset` 2/3/4) are
spread following the within-country pattern of the Mueller et al. fertilizer
maps (paper Eq. 7), and `Nset` 1 cells come from that map itself, whose own
totals are ~2000-vintage statistics spatialized on Monfreda masks. A country of
several million cropped hectares whose rates sit at a few kg N/ha can therefore
be either an artefact of that spatialization or genuinely low-input agriculture,
and nothing available here separates the two:

- **`Nqual` cannot.** It is `(Qk + Q_FAO + Q_IFA)/3` with
  `Q_x = 1 − min(1, |M − M_x|/M_x)` (paper Eq. 15–16): an *absolute* deviation
  of a country's total from the FAO/IFA totals, so it carries no direction, and
  it is defined per country and nutrient — the same value for every crop grown
  there. It can say that a country total disagrees with the official statistics;
  it cannot say in which direction, nor for which crop.
- **A distribution test cannot.** Any threshold rule fixes the *position* of a
  boundary, never the *mass* beyond it: quartile, fence and MAD rules all
  relocate the line, none bounds `P(X < t)`, so "the area beyond it is a rare
  outlier" is not a conclusion available from this data.
- **Replacing the value is the larger error.** The only substitutes here are the
  national or global mean, which are not low-input numbers by construction:
  putting one of them on land whose own data-backed value is a small fraction of
  it invents an increase of about the size it is meant to correct.

The stage therefore **names and sizes** low populations, and
`gapfill_npkgrids_0p5deg.R` keeps every data-backed value it is given. What it
reports per crop (`tools/identify_too_low.R`; sections A–F describe the
distribution, the SUSPECT section runs the two tests, and `GAP_DIR/suspects.rds`
carries the threshold with the rationale that named it, the test statistics, the
countries holding that area measured on the *native* cells and the area below it
in the *aggregated input*; the product-area figures are measured by
`tools/report_npkgrids_product.R` from the product files, because this stage runs
before they exist):

> a low population is named when it is **both separated and extreme** on the
> crop's own data-backed rates:
>
> 1. **separated**: bin the rates into `SUSPECT_GAP_BIN` (5 kg N/ha) bins and take
>    the lower edge of the first band of `SUSPECT_GAP_BINS` consecutive near-empty
>    bins (each holding < `SUSPECT_GAP_SHARE` of the crop's area) that separates a
>    material tail (≥ `SUSPECT_TAIL_SHARE` below the band) from the main
>    distribution (≥ `SUSPECT_BODY_SHARE` above it).
> 2. **extreme**: that edge must lie below the crop's own lower fence,
>    `Q1 − SUSPECT_FENCE_K · IQR` of the **area-weighted log rates** (Tukey).
>
> The second test is what keeps genuinely low-input crops off the list: a pile
> that reaches up to the fence is not named, however separated it is. A crop
> whose area rises continuously from zero passes neither test, so nothing is
> named for it — the N fixers come out that way by evidence, without any
> crop-specific rule. Neither test bounds how much area a named population
> covers, so the covered share is printed as a measurement rather than held to
> an assumed outlier rate.

What could settle a country one way or the other is its national fertilizer N
total: our Σ(area × rate) against FAOSTAT RFN or IFASTAT says whether that
country's total is too low, and the repair would then be a documented national
rescale (multiply that country's cells by the ratio), not a global-mean
overwrite. Fetching those totals is outside this pipeline.

### Step 3: Gap-filling

`gapfill_npkgrids_0p5deg.R` gives every land cell a value and records how, per
cell, in the output variable `gapfill_level`:

| level | meaning |
|---|---|
| 0 | own value: area-weighted mean of the cell's data-backed (`Nset` 1–9) native 0.05° cells |
| 1 | national mean over that country's own data-backed cells (the cell was empty) |
| 2 | global mean (the cell was empty and the country has no own data for the crop, or the mask has no country there) |
| 3 | omitted, low quality: cell rate was NPKGRIDS self-fill only (`Nset` 10/11) → replaced by the level 1/2 fill |

Omission is limited to cells that hold no own information at all (level 3):
those contain NPKGRIDS' own interpolation, so nothing measured is lost by
filling them. A data-backed value is never discarded.

The 0.5° country mask (modal country per 0.5° cell) is built from
`Countries_<year>.nc` by the shared `npk_country_mask()` helper and cached in
`GAP_DIR/country_mask_0p5deg.rds`; it is rebuilt when the grid or the mask file
changes, and only the gap-fill stage writes the cache - the check and diagnostic
tools read it. Country names come from that same mask file,
which carries its code list in a global attribute: `tools/country_names.R` reads
it (ncdf4 returns that one attribute as NULL, so it is taken from the file's own
bytes) and caches it as `GAP_DIR/country_codes.csv`. Without names, the reports
list cells as `country <code>`; no product value depends on the list. The grid
values are CROPGRIDS' own country numbers, not the UNSD m49 codes that the same
attribute lists next to them, so a cell is labelled through that list and never
as an m49 code.

### Final report

`tools/report_npkgrids_product.R` assembles the pipeline evidence into one
package in `REPORT_DIR`:

- **`NPKGRIDS_phase4_report.pdf`** — an overview text page; a charts page
  (native crop area by `Nset` quality, grown area by gap-fill reason);
  **immediately after the charts, a quality + suspect table** (per crop: area,
  data-backed %, Nqual, the descriptive tail %, the area of the named pile, Q1,
  the crop's fence, the suspect threshold and the product area under it) **and
  the per-crop justifications**, each marked informational-only, naming the
  countries that hold the suspect area with their own means, splitting the area
  under the threshold into what keeps its own data-backed value (level 0), what
  holds a fill value (levels 1-2) and what had its own low rate replaced by the
  fill (level 3), and printing the test parameters that produced the figures;
  then per crop two pages:
  maps (original product, final product on the same colour scale,
  final − original, gap-fill level map) and a text page stating that crop's
  suspect status, the gap-fill reasons per level, the countries per reason
  (named from the mask file's own country list, see above), and a
  final-vs-original comparison on the original crop cells (area-weighted mean,
  quantiles, total N, cells) plus the coverage over all land cells.
- **`level_accounting.csv`** — cells and grown area per gap-fill level × crop.
- **`quality_overview.csv`** — per-crop quality metrics, the low-population test
  result (quartiles, fence, named threshold), the product area under it split
  into `kept_below_mha` / `filled_below_mha` / `replaced_below_mha`, the same
  threshold measured on the aggregated input (`input_below_mha` /
  `input_below_pct`) and the justifications.

The report reads the stage summaries that the identify and gap-fill stages
write next to the products (`GAP_DIR/quality_summary.rds`,
`GAP_DIR/suspects.rds`, `GAP_DIR/gapfill_summary.rds`). Each carries the
settings its stage ran with and is rewritten in full, so a summary from a
superseded run - or one older than the products - is reported as outdated rather
than printed as fact. The level statistics always come from the product files
themselves, and sections whose summary is missing are skipped with a note in the
PDF. Because the products depend on no identification result, a report can never
disagree with the product it describes.

### Verification and box diagnostics

`tools/check_npkgrids_aggregation.R` writes a per-crop PDF: mass conservation
(native vs aggregated), range checks, level accounting and 2×2 maps (native /
aggregated / gap-filled). The level-accounting row checks that the level-0 and
level-3 cells account for every cropped cell that has an aggregated NPKGRIDS
rate — with every data-backed value kept, such a cell either keeps its own value
(level 0) or is omitted as low quality (level 3), so any other level there would
mean the accounting is broken.
For cell-level debugging in a lon/lat box, edit the settings at the top of
`tools/diag_box.R` and source it.

## ISIMIP3b (group III)

`fertilizer_scaling_isimip3b.R`, configured by [fertilizer_scaling_isimip3b_settings.R](fertilizer_scaling_isimip3b_settings.R).

### Running one job

Run from the repo root. Each invocation processes one crop for one scenario:

```bash
Rscript fertilizer_scaling_isimip3b.R <crop> <scenario> [iam] [gcm]

# Historical, 1850–2014
Rscript fertilizer_scaling_isimip3b.R mai histsoc

# Future, 2015–2100 (iam and gcm are required)
Rscript fertilizer_scaling_isimip3b.R mai ssp585 image gfdl-esm4
```

| Argument | Values |
| --- | --- |
| `crop` | `swh`, `wwh`, `mai`, `ri1`, `ri2`, `soy`, `mil`, `sor`, `pea`, `sgb`, `cas`, `rap`, `sun`, `nut`, `sgc` |
| `scenario` | `histsoc`, `ssp126`, `ssp370`, `ssp585` |
| `iam` | `image`, `magpie` |
| `gcm` | `gfdl-esm4`, `ipsl-cm6a-lr`, `mpi-esm1-2-hr`, `mri-esm2-0`, `ukesm1-0-ll` |

Only the argument count and `crop` are checked up front. A mistyped scenario, IAM, or GCM prints `Time series file does not exist: <path>`, writes nothing, and still exits with status 0, so a SLURM task with a typo looks successful. Check the output for `does not exist` lines (see [Missing inputs](DEVELOPMENT.md#missing-inputs)). The ISIMIP4 script stops with an error instead (see [Running one ISIMIP4 job](#running-one-isimip4-job)).

Which scaling methods run is set by `scaling_methods` in [fertilizer_scaling_isimip3b_settings.R](fertilizer_scaling_isimip3b_settings.R). It is set to `"lambda"` only (the production configuration), so only `lambda/` outputs are written; set it to `c("relative", "lambda")` to also get `relative/` outputs and the relative-vs-lambda comparison PDF. It has no effect on the ISIMIP4 script, which reads `isimip4_scaling_methods`.

### Outputs

Outputs go under `<output>`, the value of `FERT_OUTPUT_BASE_PATH` (by default the PIK production directory). Each enabled method writes a NetCDF with one data variable, `fertl_<crop>` (kg ha⁻¹ yr⁻¹, 0.5° grid), plus a diagnostics PDF alongside it with the same name but `.nc` replaced by `_diagnostics.pdf`:

```
<output>/histsoc/<method>/n-fertilizer_<crop>_histsoc_<method>_annual_1850_2014.nc
<output>/<ssp>soc-adapt/<method>/n-fertilizer_<crop>_<iam>_<gcm>_<ssp>_<method>_annual_2015_2100.nc
```

When both methods are enabled, a comparison PDF is also written to the scenario directory:

```
<output>/histsoc/comparison_relative_lambda_<crop>_histsoc.pdf
<output>/<ssp>soc-adapt/comparison_relative_lambda_<crop>_<ssp>_<iam>_<gcm>.pdf
```

### Full production sweep (PIK cluster)

`submit_fertilizer_scaling_isimip3b.jcf` is a SLURM array job that runs all 465 combinations (15 crops × [1 histsoc + 3 SSPs × 2 IAMs × 5 GCMs]):

```bash
sbatch submit_fertilizer_scaling_isimip3b.jcf
```

The job body (module load, task checks, `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE`, the `Rscript --vanilla` call) lives in `slurm_run_task.sh`, which the `.jcf` sources from `SCRIPT_DIR`; it must sit there next to the `.jcf` in your checkout, or the job exits with status 4. Before submitting: set `SCRIPT_DIR` in the `.jcf` to your checkout path, and create a `logs/` directory in the submit directory (the logs go to relative `logs/` paths and SLURM won't create it). It runs `Rscript --vanilla`, which ignores `.Renviron`, so outputs go to the site-specific defaults in the settings file unless you export the `FERT_*` variables in your shell before running `sbatch`. Edit the `--account` line when submitting under a different account.

## ISIMIP4 (groups I and II)

`fertilizer_scaling_isimip4.R`, configured by [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R).

The spatial baseline is the gap-filled 0.5° N application-rate product described under [NPKGRIDS gap-filled 0.5° N fertilizer product](#npkgrids-gap-filled-05-n-fertilizer-product-ggcmi-phase-4): the crop's `NPKGRIDS_0p5deg_gapfilled_<input>.nc`, read at 0.5° with no further aggregation. Its `Nrate` (kg N/ha on harvested area, with a filled rate on land cells that had no data-backed one) is the base map; the file's `harvarea` is carried alongside. A cell whose `Nrate` is missing (the file's fill value) or non-positive has no base rate: lambda gives it the raw time series, relative leaves it NA. `<input>` is the crop's name in `ggcmi_crop_to_inputcrop` in `fertilizer_scaling_common_settings.R` (e.g. `maize` for `mai`).

The time series is the ISIMIP4 5-crop-type series (`n-fertilizer-5crops_*_30arcmin_*.nc`, variable `<type>_fertl`, e.g. `c4ann_fertl` for `mai`) from the ISIMIP4a or ISIMIP4b input tree, depending on the run. The scaling is as described under [Scaling](#scaling), with base year 2020 and one set of per-cell parameters, from the ISIMIP4b histsoc file, for all runs.

Which scaling methods run is set by `isimip4_scaling_methods` in [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R). It is set to `"lambda"` only (the production configuration); with a single method, neither the output paths nor the diagnostics PDF names carry the method. Set it to `c("relative", "lambda")` to also get the relative outputs and the relative-vs-lambda comparison PDF; with several methods, each method's files then gain a `<method>` subdirectory and name tag to keep them apart.

### Running one ISIMIP4 job

Run from the repo root. Each invocation processes one crop for one run:

```bash
Rscript fertilizer_scaling_isimip4.R <crop> <run>

# ISIMIP4b historical, 1850–2021
Rscript fertilizer_scaling_isimip4.R mai 4b-histsoc
```

`crop` takes the same 15 values as for ISIMIP3b. `run` is one of the names in `isimip4_runs` in the settings file:

| `run` | Time series read (series years) | Files written per method |
| --- | --- | --- |
| `4a-histsoc` | ISIMIP4a `histsoc`, 1850–1900 and 1901–2025 files (1850–2025) | 6: `histsoc`, `1901soc`, and `2021soc`, each as a 1850–1900 and a 1901–2025 file |
| `4b-histsoc` | ISIMIP4b `histsoc` (1850–2021) | 3: `histsoc` 1850–2021, `1850soc` 1850–2021, `2021soc` 2022–2100 |
| `4b-ssp1vlsoc-noadapt` | ISIMIP4b `ssp1vlsoc-noadapt` (2022–2100) | 1: `ssp1vlsoc-noadapt` 2022–2100 |
| `4b-ssp3hsoc-noadapt` | ISIMIP4b `ssp3hsoc-noadapt` (2022–2100) | 1: `ssp3hsoc-noadapt` 2022–2100 |

Every run also reads the crop's gap-filled base-rate file and the ISIMIP4b histsoc file (for timeseries[2020] and the anchor series). Each output mirrors one ISIMIP input file, its template: same directory, years, and time axis. A `<year>soc` output (fixed socioeconomic conditions) repeats the run's scaled slice for that year (1901, 2021, or 1850) over every year of its template, which is read for its time axis only. The exact file names are in `isimip4_runs`.

Unlike the ISIMIP3b script, which exits with status 0 after most bad arguments or missing inputs, the ISIMIP4 script stops with an error (exit status 1) on any bad argument or missing input, before anything is written.

### ISIMIP4 outputs

Outputs go under `<output>`, the value of `FERT4_OUTPUT_BASE_PATH` (by default `./data/outputs/isimip4`), in an `isimip4a/` or `isimip4b/` tree (from the run's input tree) that mirrors the ISIMIP input directories. Each enabled method writes (paths as in the single-method production configuration):

```
<output>/isimip4<a|b>/<soc dir>/n-fertilizer_<crop>_<soc>_30arcmin_annual_<first year>_<last year>.nc
<output>/isimip4<a|b>/diagnostics/n-fertilizer_<crop>_<run>_<first year>_<last year>_diagnostics.pdf
```

The NetCDF's directory, `<soc>`, and years come from its template; for example, `mai 4b-histsoc` writes `<output>/isimip4b/histsoc/n-fertilizer_mai_histsoc_30arcmin_annual_1850_2021.nc`, and `mai 4b-ssp1vlsoc-noadapt` writes `<output>/isimip4b/ssp1vlsoc-noadapt/n-fertilizer_mai_ssp1vl_30arcmin_annual_2022_2100.nc`. There is one diagnostics PDF per run, covering the run's series years (e.g. `n-fertilizer_mai_4a-histsoc_1850_2025_diagnostics.pdf`). With `isimip4_scaling_methods` set to several methods, each method's NetCDFs and PDFs instead move into a `<method>/` subdirectory and gain `_<method>` in their names.

Each NetCDF has two data variables on the 0.5° grid with latitude ascending (the ISIMIP input files run north to south) and the template's time axis (values, units, and calendar): `fertl_<crop>` (kg ha⁻¹ yr⁻¹) and `fill_flag`, which says where each rate came from — `0` the cell's own crop series, `1` the national mean of that year, `2` the global mean (its country had no scaled cell that year); see [Known limitations](#known-limitations). Global attributes record the run (`isimip_run`), the method (`scaling_method`), the base year (`base_year`), the fill rule (`gap_fill`) and, for a `<year>soc` file, the repeated year (`fixed_soc_year`, a number; absent from series files).

When both methods are enabled, a comparison PDF of the run's series files is also written:

```
<output>/isimip4<a|b>/diagnostics/comparison_relative_lambda_<crop>_<run>.pdf
```

### ISIMIP4 production sweep (PIK cluster)

`submit_fertilizer_scaling_isimip4.jcf` is a SLURM array job that runs all 60 combinations (15 crops × 4 runs). Its run list must match the names in `isimip4_runs`. It can't be submitted as it stands: its `SCRIPT_DIR` is a placeholder (see [Known limitations](#known-limitations)). Set `SCRIPT_DIR` in the `.jcf` and submit from a directory that has a `logs/` subdirectory, with the four `FERT4_*` variables exported:

```bash
mkdir -p logs
# gap-fill pipeline output dir (GAP_DIR; holds NPKGRIDS_0p5deg_gapfilled_<input>.nc)
export FERT4_GAPFILLED_PATH=/path/to/npkgrids_gapfilled_0p5deg
# ISIMIP4a/4b socioeconomic n-fertilizer input trees (each holds histsoc/ and the
# scenario subdirectories of n-fertilizer-5crops_*_30arcmin_annual_*.nc)
export FERT4_ISIMIP4A_PATH=/path/to/ISIMIP4a/InputData/socioeconomic/n-fertilizer
export FERT4_ISIMIP4B_PATH=/path/to/ISIMIP4b/InputData/socioeconomic/n-fertilizer
# written to: outputs appear under <this>/isimip4<a|b>/<soc dir>/
export FERT4_OUTPUT_BASE_PATH=/path/to/output
sbatch submit_fertilizer_scaling_isimip4.jcf
```

Every user sets these four to their own copies; the placeholders say what each must contain. The job runs `Rscript --vanilla`, which skips `.Renviron`, so these exports are the only way to set the paths, and it exits with status 5 if any of the four is unset or empty. It runs from `SCRIPT_DIR`, so give absolute paths. Its logs go to `logs/fert4_<job id>_<task id>.out` and `.err` in the submit directory, which SLURM won't create. Like the ISIMIP3b job, it sources its job body from `slurm_run_task.sh`, which must sit in `SCRIPT_DIR` with `fertilizer_scaling_isimip4.R`, or the job exits with status 4. It charges the `macmit` account, which is still to be confirmed.

### Known limitations

The gap-filled baseline ISIMIP4 waits for is half ready. The NPKGRIDS half is in: the scaling script reads the [pipeline's](#npkgrids-gap-filled-05-n-fertilizer-product-ggcmi-phase-4) per-crop 0.5° N fields (`NPKGRIDS_0p5deg_gapfilled_<input>.nc`) as its base map, with the fill reason per cell in the product's `gapfill_level`. ISIMIP's 5-crop-type series are unfilled, in space and in time, and they are silent wherever a crop is not grown — against a base map that covers every land cell, that is about half the land for maize (over 1850–2021 the series leaves 29,931 of the 67,530 cells without a value in a given year) and four fifths for sugarcane. The SSP projections also drop individual cells before 2100 (Henan at 113.75° E 33.75° N stops in 2080 under ssp1vl). A delivery of NAs would be unusable downstream, so `main_isimip4()` fills those cell-years itself: `fill_missing_national()` writes the CROPGRIDS area-weighted national mean of that same year (`fill_flag` 1) or, where the country has no scaled cell for that crop, the global mean of that year (`fill_flag` 2; 3,600 cells a year for maize). Each run prints both counts, so the size of the hole is auditable per crop and run. Remaining limitations:

- A filled cell carries its country's average, not its own history. Resolving the mean per year keeps the shape of the record right — the mean is near zero in 1850 because the industrial floor has already driven the cells behind it there, and the Green Revolution ramp and the post-2015 plateau fall in the same decades — but within a country-year it is flat, and a histsoc and a scenario mean need not agree, so filled cells can step at the 2021/2022 boundary (the real-data test reports the size). Gap-filled crop series upstream would replace all of this and is still owed by ISIMIP.
- A `fill_flag` 2 cell carries the world's average for a crop its country does not grow. Those cells are off the crop's real area (that is why the country has no cell to average), and a rate there matters little to a crop model that will not plant the crop; it is nonetheless the weakest value in the field, and the share is large for crops grown in few countries (sugarcane: 33,332 cells a year).
- Cells outside the base map stay missing: sea, and the few coastal cells where ISIMIP has a value but NPKGRIDS has no land (maize: 90).

The PIK settings for the production sweep are still placeholders: `SCRIPT_DIR` in `submit_fertilizer_scaling_isimip4.jcf` (`/TODO/path/to/fertilizer_rates`) and the account (`macmit`, unconfirmed). The four `FERT4_*` paths are site-specific and must be exported by each user before `sbatch` (see [ISIMIP4 production sweep](#isimip4-production-sweep-pik-cluster) for what each points at).

## Development

See [DEVELOPMENT.md](DEVELOPMENT.md) for devcontainer setup, input data and paths, testing (full / fast suites, PNG snapshot review), coverage, and container internals (firewall allowlist, security caveat).
