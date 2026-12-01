# christoph_fert_scripts

R scripts that prepare gridded nitrogen-fertilizer application rates for the agriculture sector of the [Inter-Sectoral Impacts Model Intercomparison Project (ISIMIP)](https://www.isimip.org/), for two rounds: ISIMIP3b (group III) and ISIMIP4a/4b (groups I and II).

## What this does

Each round has its own entry script. Both produce per-crop, half-degree (0.5°), annual N-fertilizer application-rate NetCDF files for the same 15 GGCMI crops (`swh`, `wwh`, `mai`, `ri1`, `ri2`, `soy`, `mil`, `sor`, `pea`, `sgb`, `cas`, `rap`, `sun`, `nut`, `sgc`). For each crop, both combine:

- a **spatial baseline** (base map) of application rates in one base year, aggregated up to 0.5°, and
- a **temporal time series** at 0.5° from ISIMIP's socioeconomic inputs, indexed by the crop's functional type (`c3ann`, `c4ann`, `c3nfx`, `c3per`, `c4per`).

The rounds differ in their inputs, base year and runs:

| | ISIMIP3b (group III) | ISIMIP4a/4b (groups I and II) |
| --- | --- | --- |
| Entry script | `fertilizer_scaling_isimip3b.R` | `fertilizer_scaling_isimip4.R` |
| Settings file | [fertilizer_scaling_isimip3b_settings.R](fertilizer_scaling_isimip3b_settings.R) | [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R) |
| Spatial baseline | Mueller et al. year-2000 sub-national application rates at 5 arc-minutes, aggregated to 0.5° by an unweighted mean | NPKGRIDS v1.08 2020 N application rates at 0.05°, aggregated to 0.5° by a mean weighted by CROPGRIDS v1.08 harvested area (see [ISIMIP4](#isimip4-groups-i-and-ii)) |
| Time series | ISIMIP3b `n-fertilizer-5crops` files (variables `fertl_c3ann` etc. in the histsoc file, `c3ann_fertl` etc. in the future files) | ISIMIP4a or ISIMIP4b `n-fertilizer-5crops` 30arcmin files (variables `c3ann_fertl` etc.) |
| Base year | 2000 | 2020 |
| Runs | `histsoc` (1850–2014) and futures, each SSP × IAM × GCM combination (2015–2100) | `4a-histsoc` (1850–2025), `4b-histsoc` (1850–2021), `4b-ssp1vlsoc-noadapt` and `4b-ssp3hsoc-noadapt` (2022–2100) |
| Production sweep (SLURM) | `submit_fertilizer_scaling_isimip3b.jcf`, 465 tasks | `submit_fertilizer_scaling_isimip4.jcf`, 60 tasks |

Each entry script sources its round's settings file, `fertilizer_scaling_common_functions.R` (scaling, I/O and diagnostics shared by both rounds) and its round's functions file: `fertilizer_scaling_isimip3b_functions.R` (`main_isimip3b()`, `compare_relative_lambda()` and the helpers only the ISIMIP3b script uses) or `fertilizer_scaling_isimip4_functions.R`. Both settings files source [fertilizer_scaling_common_settings.R](fertilizer_scaling_common_settings.R), which loads the libraries and defines the crop list and the crop-to-input-file and crop-to-functional-type maps for both rounds. A round's paths, scaling methods and runs are set in its own settings file.

### Scaling

The scaling method used in production is **lambda**, applied per grid cell, with Y the round's base year:

`scaled[t] = base_rate × [1 + (timeseries[t] − timeseries[Y]) / base_rate × (base_rate / timeseries[Y])^λ]`

With λ = 1 this reduces to the relative-change method below. Where the timeseries baseline is lower than the spatial baseline, λ = √(timeseries[Y] / base_rate) < 1, which dampens how strongly timeseries changes are amplified. In addition:

- results are clamped to 0–500 kg ha⁻¹ yr⁻¹;
- cells with a zero spatial baseline take the raw timeseries;
- cells whose base-year timeseries value is below 1 kg ha⁻¹ yr⁻¹ instead take `base_rate × timeseries[t] / timeseries[y*]`, where y* is the first year of the anchor series (below) in which the timeseries reaches 1. If the series never reaches 1, the cell takes the raw timeseries;
- cells with no spatial baseline, and cells with a nonzero spatial baseline but no base-year timeseries value, are NA, and so is any cell in a year where its timeseries is NA.

Where timeseries[Y] and the anchor series come from depends on the round:

- **ISIMIP3b:** timeseries[2000] comes from the histsoc file, for the futures too. The anchor series is the run's own series (1850–2014 for histsoc, 2015–2100 for futures), so for histsoc y* can fall before 2000.
- **ISIMIP4:** every run, the 4a run included, takes timeseries[2020] and the anchor series (1850–2021) from the ISIMIP4b histsoc file. All ISIMIP4 runs therefore share one set of per-cell parameters (λ, timeseries[2020], y*); only timeseries[t] comes from the run's own series.

Outputs go to a `lambda/` directory in the round's output tree.

An alternative **relative-change** method, `scaled[t] = base_rate × (timeseries[t] / timeseries[Y])`, is also implemented. It preserves the spatial pattern and applies the temporal trend as a multiplicative factor, writing to a parallel `relative/` directory; cells with a zero spatial baseline stay NA. It is not run in production, but can be enabled for comparison through `scaling_methods` for ISIMIP3b (see [Running one job](#running-one-job)) or `isimip4_scaling_methods` for ISIMIP4 (see [Running one ISIMIP4 job](#running-one-isimip4-job)). Each run also writes a diagnostics PDF per enabled method and, when both methods are enabled, a relative-vs-lambda comparison PDF.

## Usage

### Requirements

R with the packages `ncdf4`, `fields`, `abind`, `MASS`, and `testthat` (developed with R 4.5).

The repo's `.Rprofile` activates renv, which hides your usual R library whenever R starts in the repo root. So install the versions pinned in `renv.lock` once, from the repo root:

```bash
Rscript -e 'renv::restore()'
```

The lockfile also covers the dev and test tools (covr, lintr, DT, shiny, diffviewer and their dependencies), and some locked versions are archived CRAN releases that need a source build (e.g. `fields` needs gfortran). If you only run the scripts, restore just what they load:

```bash
Rscript -e 'renv::restore(packages = c("ncdf4", "fields", "abind", "MASS", "testthat"))'
```

Alternatively, use the devcontainer described in [DEVELOPMENT.md](DEVELOPMENT.md), which provides the packages (restored from `renv.lock`), or set `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE` to skip renv and use your own library, as `slurm_run_task.sh` (the job body both SLURM job scripts source) does.

### Input and output locations

By default the ISIMIP3b script reads its inputs from, and writes its outputs to, fixed paths on the PIK cluster (the `FERT_*` variables). The ISIMIP4 script's defaults are paths under `./data/`, relative to the repo root (the `FERT4_*` variables: `FERT4_NPKGRIDS_PATH`, `FERT4_CROPGRIDS_PATH`, `FERT4_ISIMIP4A_PATH`, `FERT4_ISIMIP4B_PATH` and `FERT4_OUTPUT_BASE_PATH`); its PIK locations are not known yet. To point either script at other copies, set the variables in a `.Renviron` file — see [Input data and paths](DEVELOPMENT.md#input-data-and-paths), which also gives the expected layout under `data/`. The SLURM jobs skip `.Renviron`; see each round's production sweep.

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

The job body (module load, task checks, `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE`, the `Rscript --vanilla` call) lives in `slurm_run_task.sh`, which the `.jcf` sources from `SCRIPT_DIR`; it must sit there next to the `.jcf` on the cluster, or the job exits with status 4. The job changes into a hard-coded `SCRIPT_DIR`, writes logs to `logs/` under the default output path (the `--output`, `--error`, and `mkdir -p` lines), and charges the `macmit` account. It runs `Rscript --vanilla`, which ignores `.Renviron`, so outputs go to the default production output path unless you export the `FERT_*` variables in your shell before running `sbatch`. Edit these before submitting from another checkout or account, and if you change the log location, create that directory before running `sbatch` (SLURM won't create it).

## ISIMIP4 (groups I and II)

`fertilizer_scaling_isimip4.R`, configured by [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R).

The spatial baseline is the NPKGRIDS v1.08 N application rate (`Nrate`, per hectare harvested) for 2020 at 0.05°, aggregated to 0.5° as the mean of each cell's 10 × 10 sub-cells weighted by their CROPGRIDS v1.08 harvested area (`harvarea`), which conserves the applied N mass. A 0.5° cell with no harvested area takes the unweighted mean of its valid sub-cell rates instead (0 with today's NPKGRIDS, which is 0 wherever the crop isn't grown and -1 off land), and a cell with no valid sub-cell rate is NA. The inputs are `NPKGRIDSv1.08_<input>.nc` and `CROPGRIDSv1.08_<input>.nc`, where `<input>` is the crop's name in `ggcmi_crop_to_inputcrop` in `fertilizer_scaling_common_settings.R` (e.g. `maize` for `mai`).

The time series is the ISIMIP4 5-crop-type series (`n-fertilizer-5crops_*_30arcmin_*.nc`, variable `<type>_fertl`, e.g. `c4ann_fertl` for `mai`) from the ISIMIP4a or ISIMIP4b input tree, depending on the run. The scaling is as described under [Scaling](#scaling), with base year 2020 and one set of per-cell parameters, from the ISIMIP4b histsoc file, for all runs.

Which scaling methods run is set by `isimip4_scaling_methods` in [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R). It is set to `"lambda"` only (the production configuration); set it to `c("relative", "lambda")` to also get `relative/` outputs and the relative-vs-lambda comparison PDF.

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
| `4a-histsoc` | ISIMIP4a `histsoc`, 1850–1900 and 1901–2025 files (1850–2025) | 6: `histsoc`, `1901soc` and `2021soc`, each as a 1850–1900 and a 1901–2025 file |
| `4b-histsoc` | ISIMIP4b `histsoc` (1850–2021) | 3: `histsoc` 1850–2021, `1850soc` 1850–2021, `2021soc` 2022–2100 |
| `4b-ssp1vlsoc-noadapt` | ISIMIP4b `ssp1vlsoc-noadapt` (2022–2100) | 1: `ssp1vlsoc-noadapt` 2022–2100 |
| `4b-ssp3hsoc-noadapt` | ISIMIP4b `ssp3hsoc-noadapt` (2022–2100) | 1: `ssp3hsoc-noadapt` 2022–2100 |

Every run also reads the crop's NPKGRIDS and CROPGRIDS files and the ISIMIP4b histsoc file (for timeseries[2020] and the anchor series). Each output mirrors one ISIMIP input file, its template: same directory, years and time axis. A `<year>soc` output (fixed socioeconomic conditions) repeats the run's scaled slice for that year (1901, 2021 or 1850) over every year of its template, which is read for its time axis only. The exact file names are in `isimip4_runs`.

With no arguments (or any count other than two), the script stops with an error that shows the usage and the run names, so the process exits with status 1. A mistyped crop or run stops with an error before anything is read, and any missing input file stops the run, before anything is computed, with one error listing every missing file (`main_isimip4: N input file(s) missing:`). All of these exit with status 1, whereas the ISIMIP3b script exits with status 0 after a mistyped scenario or most missing inputs.

### ISIMIP4 outputs

Outputs go under `<output>`, the value of `FERT4_OUTPUT_BASE_PATH` (by default `./data/outputs/isimip4`), in an `isimip4a/` or `isimip4b/` tree (from the run's input tree) that mirrors the ISIMIP input directories. Each enabled method writes:

```
<output>/isimip4<a|b>/<soc dir>/<method>/n-fertilizer_<crop>_<soc>_<method>_30arcmin_annual_<first year>_<last year>.nc
<output>/isimip4<a|b>/diagnostics/<method>/n-fertilizer_<crop>_<run>_<method>_<first year>_<last year>_diagnostics.pdf
```

The NetCDF's directory, `<soc>` and years come from its template; for example, `mai 4b-histsoc` writes `<output>/isimip4b/histsoc/lambda/n-fertilizer_mai_histsoc_lambda_30arcmin_annual_1850_2021.nc`, and `mai 4b-ssp1vlsoc-noadapt` writes `<output>/isimip4b/ssp1vlsoc-noadapt/lambda/n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2100.nc`. There is one diagnostics PDF per run and method, covering the run's series years (e.g. `n-fertilizer_mai_4a-histsoc_lambda_1850_2025_diagnostics.pdf`).

Each NetCDF has one data variable, `fertl_<crop>` (kg ha⁻¹ yr⁻¹), on the 0.5° grid with latitude ascending (the ISIMIP input files run north to south), and the template's time axis (values, units and calendar). Global attributes record the run (`isimip_run`), the method (`scaling_method`), the base year (`base_year`) and, for a `<year>soc` file, the repeated year (`fixed_soc_year`, a number; absent from series files).

When both methods are enabled, a comparison PDF of the run's series files is also written:

```
<output>/isimip4<a|b>/diagnostics/comparison_relative_lambda_<crop>_<run>.pdf
```

### ISIMIP4 production sweep (PIK cluster)

`submit_fertilizer_scaling_isimip4.jcf` is a SLURM array job that runs all 60 combinations (15 crops × 4 runs). Its run list must match the names in `isimip4_runs`. It can't be submitted as it stands: its `SCRIPT_DIR` is a placeholder, and the cluster paths for the `FERT4_*` variables are not known yet (see [Known limitations](#known-limitations)). Once they are, set `SCRIPT_DIR` in the `.jcf` and submit from a directory that has a `logs/` subdirectory, with all five `FERT4_*` variables exported:

```bash
mkdir -p logs
export FERT4_NPKGRIDS_PATH=/TODO/NPKGRIDS/data
export FERT4_CROPGRIDS_PATH=/TODO/CROPGRIDS/data
export FERT4_ISIMIP4A_PATH=/TODO/isimip4a
export FERT4_ISIMIP4B_PATH=/TODO/isimip4b
export FERT4_OUTPUT_BASE_PATH=/TODO/output
sbatch submit_fertilizer_scaling_isimip4.jcf
```

The `/TODO/...` values are placeholders for the cluster paths. The job runs `Rscript --vanilla`, which skips `.Renviron`, so these exports are the only way to set the paths, and it exits with status 5 if any of the five is unset or empty. It runs from `SCRIPT_DIR`, so give absolute paths. Its logs go to `logs/fert4_<job id>_<task id>.out` and `.err` in the submit directory, which SLURM won't create. Like the ISIMIP3b job, it sources its job body from `slurm_run_task.sh`, which must sit in `SCRIPT_DIR` with `fertilizer_scaling_isimip4.R`, or the job exits with status 4. It charges the `macmit` account, which is still to be confirmed.

### Known limitations

The ISIMIP4 inputs are not gap-filled yet. Christoph's gap-filling will fill both: NPKGRIDS rates where CROPGRIDS has no harvested area, and ISIMIP's 5-crop-type series where they are NA. Until the filled files replace the current ones:

- A 0.5° cell with no harvested area takes the unweighted mean of its sub-cells' rates, which is 0 with today's NPKGRIDS, so lambda gives it ISIMIP's raw series and relative leaves it NA.
- Output is NA wherever ISIMIP's crop-type series is NA, which is most land without that crop type in LUH3. For maize in 2020 that is 30,853 of the 67,531 0.5° cells with NPKGRIDS land, 2,680 of them with maize in CROPGRIDS.
- A few coastal cells with an ISIMIP value but no NPKGRIDS land stay NA (maize: 90).

Switching to the filled files is a path change: point the `FERT4_*` variables at them.

The PIK settings for the production sweep are placeholders until they are known: `SCRIPT_DIR` in `submit_fertilizer_scaling_isimip4.jcf` (`/TODO/path/to/fertilizer_rates`), the cluster paths for the five `FERT4_*` variables, and the account (`macmit`, unconfirmed).

## Development

See [DEVELOPMENT.md](DEVELOPMENT.md) for devcontainer setup, input data and paths, testing (full / fast suites, PNG snapshot review), coverage, and container internals (firewall allowlist, security caveat).
