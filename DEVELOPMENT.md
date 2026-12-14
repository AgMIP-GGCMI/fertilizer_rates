# Development

Developer-facing companion to [README.md](README.md). Read that for what the project produces and how to run it; read here for how to set up the devcontainer, point the script at input data, exercise the test suites, and measure coverage.

## Devcontainer setup

This repo ships a `.devcontainer` that runs Claude Code inside a firewalled sandbox with R 4.5 and the R packages the scripts, tests and dev tools use installed from `renv.lock` (restored into `renv/library` on every container start: the first start compiles everything, later starts are a no-op unless `renv.lock` changed). The Superpowers Claude Code plugin is pre-configured at the project scope so it loads automatically the first time you trust the folder.

### Prerequisites

- **Podman**: install it and start a machine with:

  ```bash
  brew install podman &&
    podman machine init &&
    podman machine start
  ```

- **VS Code** with the **Dev Containers** extension
- An **Anthropic** account (for first-run `claude` authentication)

On first install only, tell VS Code's Dev Containers extension to use podman instead of docker. Open User Settings (JSON) and add:

```json
"dev.containers.dockerPath": "podman"
```

The podman VM must be running (`podman machine start`) whenever you open the container.

### Opening the container

```bash
code .
```

Then: Command Palette → **"Dev Containers: Reopen in Container"**.

First start takes a few minutes: the image only installs `renv`, and the container's `postStartCommand` then compiles the R packages from `renv.lock` (see [R packages](#r-packages)); VS Code waits for this restore to finish before connecting, because `waitFor` is `postStartCommand`. Later opens are fast because `renv/library` persists on the host through the workspace bind mount. The container's firewall activates automatically via the `postStartCommand` and verifies itself by confirming `https://example.com` is unreachable while `https://api.github.com` is.

### First-run inside the container

Open the integrated terminal (``Ctrl+` ``) and run:

```bash
claude
```

- Complete the first-run device-code authentication.
- Accept the folder-trust prompt for `/workspace`.
- Accept the "Install superpowers from claude-plugins-official?" prompt.

Verify with `/plugin` — the Installed tab should list `superpowers@claude-plugins-official` as enabled, and `/superpowers:` tab-completion should expose Superpowers' namespaced skills.

Authentication and the installed plugin persist across restarts via the `claude-code-config-${devcontainerId}` volume; you don't need to re-authenticate on every rebuild.

### Rebuilding

If you change the `Dockerfile`, the firewall script, or `devcontainer.json`: Command Palette → **"Dev Containers: Rebuild Container"**. Claude auth persists across rebuilds because the `/home/node/.claude` volume is keyed to the devcontainer ID, not the image.

### R packages

R packages come from `renv.lock`, the single source of truth. The image contains only `renv`; the container's `postStartCommand` runs `renv::restore(prompt = FALSE)` after the firewall comes up (CRAN is allowlisted), which installs the locked versions into `renv/library` (`RENV_CONFIG_CACHE_ENABLED=FALSE` makes these real copies rather than links into a cache that a rebuild would lose). The first start compiles every package from source, which takes a few minutes; the packages then persist in `renv/library` (on the host through the workspace bind mount), so later starts and rebuilds restore only what changed and are quick. To add a package: run `install.packages("pkg")` inside the container; make sure code refers to the package (for a dev-only tool, declare it in `tools/dev_dependencies.R`), because snapshots are implicit and only record packages the code uses; then run `renv::snapshot()` and commit `renv.lock`. If the restore fails (network, a compile error), the firewall is already up and the error appears in the container's start log; fix the cause and rerun `Rscript -e 'renv::restore()'` from `/workspace`, which skips packages already installed. Because the restore runs on every start, a package you installed or upgraded but haven't recorded with `renv::snapshot()` is reverted to the locked version on the next start, so snapshot before restarting; packages not in the lock are left alone. After pulling a change to `renv.lock`, restarting the container restores it, or run `renv::restore()` directly. If `renv::restore()` ever reports that the dependency tree was repaired, the lockfile is incomplete: run `renv::snapshot()` and commit `renv.lock`.

## Input data and paths

Each round's script reads its inputs from, and writes its outputs to, directories defined in its settings file, each of which can be overridden by an environment variable.

For ISIMIP3b, `main_isimip3b()` uses three directories defined in [fertilizer_scaling_isimip3b_settings.R](fertilizer_scaling_isimip3b_settings.R); an unset variable falls back to the site-specific default coded there, so set all three to your own copies:

| Environment variable | Contents | Example |
| --- | --- | --- |
| `FERT_BASE_PATH_5MIN` | Mueller et al. year-2000 N application rates at 5 arc-minutes, one file per input crop (some GGCMI crops share a file) | `/path/to/mueller_n-rates_5arcmin` |
| `FERT_BASE_PATH_TIMESERIES` | ISIMIP3b `n-fertilizer-5crops` time series (LUH2 crop functional types) | `/path/to/ISIMIP3b/InputData/socioeconomic/n-fertilizer` |
| `FERT_OUTPUT_BASE_PATH` | Output NetCDFs and diagnostic PDFs | `/path/to/output/phase3_group_iii` |

For ISIMIP4, `main_isimip4()` uses four directories defined in [fertilizer_scaling_isimip4_settings.R](fertilizer_scaling_isimip4_settings.R); when the variable is unset, a path under `./data/`, relative to the repo root, is used. What each of the four must point at is listed in the [ISIMIP4 production sweep](README.md#isimip4-production-sweep-pik-cluster).

| Environment variable | Contents | Default |
| --- | --- | --- |
| `FERT4_GAPFILLED_PATH` | Gap-filled 0.5° N application rates (this repo's NPKGRIDS pipeline output), one file per input crop | `./data/inputs/npkgrids_gapfilled` |
| `FERT4_ISIMIP4A_PATH` | ISIMIP4a `n-fertilizer-5crops` 30arcmin time series, one directory per socioeconomic scenario | `./data/inputs/isimip4a_files` |
| `FERT4_ISIMIP4B_PATH` | ISIMIP4b `n-fertilizer-5crops` 30arcmin time series, one directory per socioeconomic scenario (its histsoc file is read by every run) | `./data/inputs/isimip4b_files` |
| `FERT4_OUTPUT_BASE_PATH` | Output NetCDFs and diagnostic PDFs | `./data/outputs/isimip4` |

### Running off the cluster: `.Renviron` and `data/`

Anywhere other than the PIK cluster (including this devcontainer), copy (or symlink) the inputs you need into `data/` and create a `.Renviron` in the repo root that points at them:

```
FERT_BASE_PATH_5MIN=./data/inputs/Napprate_gadm_subnational
FERT_BASE_PATH_TIMESERIES=./data/inputs/isimip_files
FERT_OUTPUT_BASE_PATH=./data/outputs
FERT4_GAPFILLED_PATH=./data/inputs/npkgrids_gapfilled
FERT4_ISIMIP4A_PATH=./data/inputs/isimip4a_files
FERT4_ISIMIP4B_PATH=./data/inputs/isimip4b_files
FERT4_OUTPUT_BASE_PATH=./data/outputs/isimip4
```

The `FERT4_*` lines repeat the ISIMIP4 defaults, so they are needed only for inputs or outputs kept elsewhere.

Both `.Renviron` and `data/` are gitignored, so every checkout needs its own copy — including each git worktree. Symlinking `data/inputs` (not `data` itself, which `.gitignore` only matches as a real directory), or using absolute paths in `.Renviron`, avoids duplicating the input files.

How `.Renviron` is picked up:

- R reads it only when started with the repo root as the working directory. The relative paths above resolve against that directory too. (`fertilizer_scaling_isimip3b.R` and `fertilizer_scaling_isimip4.R` have to be run from the repo root anyway, because they `source()` their siblings by relative path; the ISIMIP4 defaults are relative to it too.)
- Its values take precedence over same-named variables exported in your shell: `FERT_OUTPUT_BASE_PATH=/tmp/x Rscript …` has no effect while `.Renviron` sets that variable.
- `Rscript --vanilla` skips it. The SLURM job script `submit_fertilizer_scaling_isimip3b.jcf` runs that way (from a hard-coded checkout directory, through `slurm_run_task.sh`, which it sources), so cluster jobs ignore `.Renviron` and use the default paths — unless a `FERT_*` variable is exported in the shell you run `sbatch` from, which SLURM passes through by default. The ISIMIP4 job, `submit_fertilizer_scaling_isimip4.jcf`, runs the same way but has no usable defaults on the cluster: it exits with status 5 unless all four `FERT4_*` variables are exported (see [ISIMIP4 production sweep](README.md#isimip4-production-sweep-pik-cluster)).

Expected layout under `data/`:

```
data/
├── inputs/
│   ├── Napprate_gadm_subnational/
│   │   └── <input>Napprate_gadm_subnational.nc               # e.g. maizeNapprate_gadm_subnational.nc
│   ├── isimip_files/
│   │   ├── histsoc/
│   │   │   └── n-fertilizer-5crops_histsoc_annual_1850_2014.nc
│   │   └── <ssp>soc-adapt/                                   # e.g. ssp126soc-adapt/
│   │       └── n-fertilizer-5crops_<iam>_<gcm>_<ssp>_annual_2015_2100.nc
│   ├── npkgrids_gapfilled/
│   │   ├── NPKGRIDS_0p5deg_gapfilled_<input>.nc              # e.g. NPKGRIDS_0p5deg_gapfilled_maize.nc
│   │   └── country_mask_0p5deg.rds                            # modal country codes per 0.5° cell (FERT4_COUNTRY_MASK)
│   ├── isimip4a_files/
│   │   ├── histsoc/
│   │   │   ├── n-fertilizer-5crops_histsoc_30arcmin_annual_1850_1900.nc
│   │   │   └── n-fertilizer-5crops_histsoc_30arcmin_annual_1901_2025.nc
│   │   ├── 1901soc/
│   │   │   ├── n-fertilizer-5crops_1901soc_30arcmin_annual_1850_1900.nc
│   │   │   └── n-fertilizer-5crops_1901soc_30arcmin_annual_1901_2025.nc
│   │   └── 2021soc/
│   │       ├── n-fertilizer-5crops_2021soc_30arcmin_annual_1850_1900.nc
│   │       └── n-fertilizer-5crops_2021soc_30arcmin_annual_1901_2025.nc
│   └── isimip4b_files/
│       ├── histsoc/
│       │   └── n-fertilizer-5crops_histsoc_30arcmin_annual_1850_2021.nc
│       ├── 1850soc/
│       │   └── n-fertilizer-5crops_1850soc_30arcmin_annual_1850_2021.nc
│       ├── 2021soc/
│       │   └── n-fertilizer-5crops_2021soc_30arcmin_annual_2022_2100.nc
│       ├── ssp1vlsoc-noadapt/
│       │   └── n-fertilizer-5crops_ssp1vl_30arcmin_annual_2022_2100.nc
│       └── ssp3hsoc-noadapt/
│           └── n-fertilizer-5crops_ssp3h_30arcmin_annual_2022_2100.nc
└── outputs/                                                  # created by the scripts (ISIMIP4 under outputs/isimip4/)
```

- `<input>` is the crop's file base name from `ggcmi_crop_to_inputcrop` in `fertilizer_scaling_common_settings.R` (ISIMIP3b's settings file calls it `crop_to_inputfile`). Several crops share one (`swh` and `wwh` both read `wheat…`; `ri1` and `ri2` both read `rice…`).
- ISIMIP3b future-scenario runs also read the histsoc time-series file, because its year-2000 slice is the scaling baseline.
- Every ISIMIP4 run, the 4a run included, reads the ISIMIP4b histsoc file, because its 2020 slice and its 1850–2021 series give the scaling parameters. Each ISIMIP4 run also reads the template of each of its outputs (the `1901soc`, `2021soc`, and `1850soc` files only for their time axes); the [runs table](README.md#running-one-isimip4-job) says which run writes which files.
- `main_isimip4()` additionally reads `country_mask_0p5deg.rds`, the modal 0.5° country grid the gap-fill stage caches beside the products it writes (in `GAP_DIR`, so the default finds it next to the base maps), because `fill_missing_national()` averages the scaled field per country to fill the cell-years ISIMIP's unfilled crop series leave empty. Copy it across with the base-map files, or point `FERT4_COUNTRY_MASK` at it.
- Each script builds the same relative paths under whatever directories its variables point at, so copying files across with their subdirectories keeps the layout correct. You only need the files for the crops and scenarios or runs you plan to run.

### Missing inputs

In ISIMIP3b, most missing inputs are not errors. If the 5-arcmin file or the scenario's own time-series file is missing, `main_isimip3b()` prints `Input file does not exist: <path>` or `Time series file does not exist: <path>`, returns without writing anything, and the process still exits with status 0. The log's final `Completed processing for <crop>` line appears even then, so if a run produces no output, look for the `does not exist` line. (A future-scenario run whose histsoc time-series file is missing, or lacks the crop's variable, does stop with an error: `Time series file does not exist: <path>` or `Variable <funcgroup> not found in time series file: <path>`.)

In ISIMIP4, every missing input is an error. `main_isimip4()` checks every file the run reads (the crop's gap-filled base-rate file, the ISIMIP4b histsoc anchor file, the run's time series, and its templates) before computing anything, and stops with one error, `main_isimip4: N input file(s) missing:` followed by the list of paths, and the process exits with status 1. An unknown crop or run is an error too.

## Testing

Run the full test suite (unit tests + PNG regression tests):

    Rscript tests/testthat.R

The PNG regression tests render diagnostic plots for two ISIMIP3b reference scenarios (`mai histsoc` and `mai ssp126 image gfdl-esm4`) and two ISIMIP4 runs (`mai 4b-histsoc` and `mai 4b-ssp1vlsoc-noadapt`) and compare them byte-for-byte against committed baseline PNGs. The slow suite and the full suite (fast and slow together) each take a few minutes. The renders enable both scaling methods (relative and lambda) even though production runs lambda only, so the baseline PNGs include relative-method and relative-vs-lambda comparison pages, and the NetCDF baselines include a relative-method file for the ISIMIP3b `mai ssp126` scenario and for each ISIMIP4 run.

To skip the slow tests during rapid iteration:

    Rscript tests/testthat-fast.R

### Test input data

Only the PNG regression tests (`tests/testthat-slow/test-isimip3b_png_regression.R`, and `tests/testthat-slow/test-isimip4_png_regression.R`, described below) and the ISIMIP4 real-data checks (`tests/testthat-slow/test-isimip4_real_data.R`, described below) need real input data. Everything else — all of `tests/testthat/` plus `tests/testthat-slow/test-main_isimip3b_full_runs.R` — uses in-memory arrays or tiny synthetic NetCDFs written to temporary directories.

The ISIMIP3b PNG regression tests run `main_isimip3b()` on real inputs, found through `FERT_BASE_PATH_5MIN` and `FERT_BASE_PATH_TIMESERIES` as described in [Input data and paths](#input-data-and-paths). (Their outputs go to a temporary directory whatever `FERT_OUTPUT_BASE_PATH` says.) With the `.Renviron` shown there, they need:

- `data/inputs/Napprate_gadm_subnational/maizeNapprate_gadm_subnational.nc`
- `data/inputs/isimip_files/histsoc/n-fertilizer-5crops_histsoc_annual_1850_2014.nc`
- `data/inputs/isimip_files/ssp126soc-adapt/n-fertilizer-5crops_image_gfdl-esm4_ssp126_annual_2015_2100.nc`

`tests/testthat-slow/test-isimip4_real_data.R` and `tests/testthat-slow/test-isimip4_png_regression.R` read the gap-filled product files and the `country_mask_0p5deg.rds` country grid beside them (default `./data/inputs/npkgrids_gapfilled`, overridable with `FERT4_GAPFILLED_PATH` and `FERT4_COUNTRY_MASK`). The real-data end-to-end test reads the ISIMIP4a and ISIMIP4b time-series files of all four runs, and the PNG regression tests those of their two 4b runs (default `./data/inputs/isimip4a_files` and `./data/inputs/isimip4b_files`, overridable with `FERT4_ISIMIP4A_PATH` and `FERT4_ISIMIP4B_PATH`). [Input data and paths](#input-data-and-paths) shows where each file sits. The real-data test file takes a minute or two on its own:

```bash
Rscript -e 'testthat::test_dir("tests/testthat-slow", filter = "isimip4_real_data")'
```

Run the test and coverage scripts from the repo root (`Rscript tests/testthat.R`, not `cd tests && Rscript testthat.R`); otherwise `.Renviron` isn't loaded and the tests look for inputs at the cluster paths.

If the ISIMIP3b inputs can't be found, the suite does not say so directly. Look in the test output for the `Input file does not exist:` or `Time series file does not exist:` lines that `main_isimip3b()` prints (see [Missing inputs](#missing-inputs)). In that case the `mai histsoc` test is reported as **skipped ("empty test")**, because `main_isimip3b()` returns early and produces no PNGs to compare, and the `mai ssp126` test fails, either on a missing output file or with that same `does not exist` message as an error.

Missing ISIMIP4 inputs are different: in `test-isimip4_real_data.R`, the base-map test is reported as skipped with the reason "NPKGRIDS/CROPGRIDS not available" when the NPKGRIDS or CROPGRIDS files are missing, and the end-to-end test is skipped with "ISIMIP4 inputs not available" when the country mask or any ISIMIP4a/4b time-series or template file is missing. The two tests in `test-isimip4_png_regression.R` are skipped with the same message when the NPKGRIDS files, the country mask, CROPGRIDS, or the run's time-series or template files are missing.

Even with all the inputs present, the slow suite reports 4 expected "empty test" skips (from the relative-method base-year and relative-changes checks) and 2 warnings ("Could not find suitable cell for relative change test"), 2 skips and 1 warning each from the ISIMIP3b `mai ssp126` test and the ISIMIP4 `mai 4b-ssp1vlsoc-noadapt` test (WARN 2 / SKIP 4 in the suite's summary line), which have nothing to check because a future scenario's output has no base year. Those skips are not a sign of missing inputs; missing ISIMIP3b inputs also make the `mai ssp126` test fail and print `does not exist` lines.

### When a PNG snapshot fails

testthat writes the mismatched render to `tests/testthat-slow/_snaps/isimip3b_png_regression/<name>.new.png` alongside the baseline. To review in R, from the repo root:

    > testthat::snapshot_review("isimip3b_png_regression/", "tests/testthat-slow")

If the change is intentional, accept the new baseline:

    Rscript tools/accept_diagnostics_baseline.R isimip3b_png_regression

The ISIMIP4 snapshots (`tests/testthat-slow/test-isimip4_png_regression.R`) work the same way with `isimip4_png_regression` in place of `isimip3b_png_regression` in both commands.

Then commit the updated snapshot files alongside the code change that produced them.

To render the same ISIMIP3b diagnostics PNGs by hand, run:

```bash
Rscript tools/render_isimip3b_diagnostics_png.R --both-methods <png_output_dir> <crop> <scenario> [<iam>] [<gcm>]
```

The flag sets `scaling_methods` to `c("relative", "lambda")`, the regression test's method set, whereas the default uses only the methods in `fertilizer_scaling_isimip3b_settings.R` (lambda in production).

For ISIMIP4, run:

```bash
Rscript tools/render_isimip4_diagnostics_png.R --both-methods <png_output_dir> <crop> <run>
```

This sets `isimip4_scaling_methods` the same way (the default uses only the methods in `fertilizer_scaling_isimip4_settings.R`, lambda in production). Each command renders one scenario or run per call, writes the PNGs into `<png_output_dir>` and the NetCDFs under `<png_output_dir>/nc-outputs/`, and must be run from the repo root.

### Environment caveat

Byte-identical PNG output is expected only inside this repo's devcontainer (`rocker/r-ver:4.5.0` base image plus the apt cairo/png libraries and the R package versions pinned in `renv.lock`). Runs outside the container may produce legitimate pixel differences and will need fresh baselines captured in the devcontainer environment.

### Checking NetCDF outputs bit-for-bit

Run from the repo root with the inputs from [Test input data](#test-input-data) in place. Capture outputs with:

```bash
rm -rf data/outputs-isimip3b-new &&
  Rscript tools/render_isimip3b_diagnostics_png.R --both-methods data/outputs-isimip3b-new/histsoc mai histsoc &&
  Rscript tools/render_isimip3b_diagnostics_png.R --both-methods data/outputs-isimip3b-new/ssp126 mai ssp126 image gfdl-esm4
```

Each capture writes its NetCDFs under `<dir>/nc-outputs/`.

Do the reference capture once, before making changes, using `data/outputs-isimip3b-ref` in place of `data/outputs-isimip3b-new`; re-running the capture command against `data/outputs-isimip3b-ref` would delete the reference because of the `rm -rf`.

Compare them with:

```bash
Rscript tools/compare_netcdf_outputs.R data/outputs-isimip3b-ref data/outputs-isimip3b-new
```

This prints one `<STATUS> <path> <ref_bytes> -> <new_bytes> bytes <detail>` line per `.nc` file (sizes are informational) and exits with status 1 if any file is not `OK` or if no `.nc` files are found in either directory.

Bit-for-bit means identical dimension names, lengths, and coordinate values, and identical dimension attributes (units, calendar, long_name, ...); identical variable data (including the NA pattern), all variable attributes, missval, and precision; and identical global attributes except `creation_date`. Compression level and file size are not compared.

For ISIMIP4, the slow suite compares 3 time steps of `mai 4b-histsoc` and `mai 4b-ssp1vlsoc-noadapt` with the NetCDF baselines, and the real-data test checks the four runs' outputs against each other. For a full comparison, capture all four runs for `mai` with:

```bash
rm -rf data/outputs-isimip4-new &&
  Rscript tools/render_isimip4_diagnostics_png.R --both-methods data/outputs-isimip4-new/4a-histsoc mai 4a-histsoc &&
  Rscript tools/render_isimip4_diagnostics_png.R --both-methods data/outputs-isimip4-new/4b-histsoc mai 4b-histsoc &&
  Rscript tools/render_isimip4_diagnostics_png.R --both-methods data/outputs-isimip4-new/4b-ssp1vlsoc-noadapt mai 4b-ssp1vlsoc-noadapt &&
  Rscript tools/render_isimip4_diagnostics_png.R --both-methods data/outputs-isimip4-new/4b-ssp3hsoc-noadapt mai 4b-ssp3hsoc-noadapt
```

Each capture writes its NetCDFs under `<dir>/nc-outputs/`, and the four captures together use about 100 MB of disk. Do the reference capture once, before making changes, using `data/outputs-isimip4-ref` in place of `data/outputs-isimip4-new`; re-running the capture command against `data/outputs-isimip4-ref` would delete the reference because of the `rm -rf`. Then compare them with:

```bash
Rscript tools/compare_netcdf_outputs.R data/outputs-isimip4-ref data/outputs-isimip4-new
```

## Coverage

Generate a line-coverage report for `fertilizer_scaling_common_functions.R`, `fertilizer_scaling_isimip3b_functions.R`, and `fertilizer_scaling_isimip4_functions.R`:

    Rscript tests/coverage.R

This needs `covr`, which is locked in `renv.lock` and restored automatically with the other packages.

The script instruments those three files with `covr` and runs both the fast and slow test suites against it. The slow PNG-regression tests are required to cover `main_isimip3b()`, `plot_diagnostics()`, and `compare_relative_lambda()` — they are exercised end-to-end rather than unit-tested. `main_isimip4()` doesn't need them, because the fast test `tests/testthat/test-main_isimip4.R` runs it end to end on a synthetic 2 × 1 grid with plotting mocked out. The run takes a few minutes.

It prints a per-file summary to the console and, when the optional rendering deps are available, also writes a per-line HTML report to `coverage.html` (gitignored). Open it in a browser to see exactly which expressions went uncovered. The HTML deps (`DT`, `htmltools`) are locked in `renv.lock`, so `renv::restore()` installs them. If they are missing from your library the HTML step is skipped; install them with:

    Rscript -e 'renv::restore()'

Pass an optional threshold percentage to fail the run when coverage drops below it (intended for CI):

    Rscript tests/coverage.R 90

A companion fast-only report measures the support library files (`fertilizer_scaling_isimip4_functions.R`, `fertilizer_scaling_plot_diagnostics_functions.R`, `tools/diagnostics_png_harness.R`, `tools/netcdf_compare.R`) using just the fast suite — it runs in a few seconds. The three settings files (`fertilizer_scaling_common_settings.R`, `fertilizer_scaling_isimip3b_settings.R`, and `fertilizer_scaling_isimip4_settings.R`) are loaded through the same list so the tests can run, but covr reports no per-file figure for them (assignments only). The PNG harness reports 0% because only the slow suite exercises it, the plot-diagnostics helpers are covered only as far as the fast tests reach them, and `tools/netcdf_compare.R` is covered by its own fast unit tests. It writes `coverage_fast.html` under the same DT/htmltools condition as above:

    Rscript tests/coverage_fast.R

## Container internals

### Firewall allowlist

The firewall script (`.devcontainer/init-firewall.sh`, forked from Anthropic's reference) runs as a `postStartCommand` and defaults to **deny**. Only the following outbound destinations are allowed:

| Destination | Why |
| --- | --- |
| GitHub IP ranges (fetched live from `api.github.com/meta`) | git push/pull, gh CLI |
| `registry.npmjs.org` | npm |
| `api.anthropic.com`, `statsig.anthropic.com`, `statsig.com` | Claude Code runtime |
| `sentry.io` | Claude Code telemetry |
| `marketplace.visualstudio.com`, `vscode.blob.core.windows.net`, `update.code.visualstudio.com` | VS Code extensions/updates |
| `p3m.dev`, `cloud.r-project.org`, `cran.r-project.org` | R package installs |
| DNS (UDP 53), SSH (TCP 22), loopback, host subnet | baseline |

Everything else is rejected with `icmp-admin-prohibited`. See https://code.claude.com/docs/en/devcontainer.md for the canonical reference.

### Security caveat

Per Anthropic's own guidance: this devcontainer provides substantial isolation but is not a complete sandbox. A malicious project could still exfiltrate anything accessible inside the container, including Claude Code credentials. **Only use this workflow with trusted repositories.**
