# NetCDF regression baselines

Reference NetCDF outputs that `tests/testthat-slow/test-plot_diagnostics_regression.R` (its ssp126 block, ISIMIP3b) and `tests/testthat-slow/test-isimip4_png_regression.R` (ISIMIP4) compare against on every run, to catch unintended drift in the scripts' numeric output.

## Contents

ISIMIP3b:

| File | Scenario | Crop | IAM | GCM | Method | Years |
| --- | --- | --- | --- | --- | --- | --- |
| `n-fertilizer_mai_image_gfdl-esm4_ssp126_relative_annual_2015_2017.nc` | ssp126 | mai | image | gfdl-esm4 | relative | 2015–2017 |
| `n-fertilizer_mai_image_gfdl-esm4_ssp126_lambda_annual_2015_2017.nc`   | ssp126 | mai | image | gfdl-esm4 | lambda   | 2015–2017 |

Each ISIMIP3b file is a 720 × 360 × 3 (lon × lat × time) slice of the full 2015–2100 production output. All variable and dimension attributes (`units`, `_FillValue`, `long_name`, `scaling_method`, `base_year`, etc.) are preserved verbatim from the source. A `history` global attribute records the slicing operation.

ISIMIP4 (maize, both methods; the test reads the same variable, `fertl_mai`, from each run's output file):

| File | Run | Method | Years | Sliced from |
| --- | --- | --- | --- | --- |
| `n-fertilizer_mai_histsoc_relative_30arcmin_annual_2019_2021.nc` | 4b-histsoc | relative | 2019–2021 | `isimip4b/histsoc/relative/n-fertilizer_mai_histsoc_relative_30arcmin_annual_1850_2021.nc` |
| `n-fertilizer_mai_histsoc_lambda_30arcmin_annual_2019_2021.nc` | 4b-histsoc | lambda | 2019–2021 | `isimip4b/histsoc/lambda/n-fertilizer_mai_histsoc_lambda_30arcmin_annual_1850_2021.nc` |
| `n-fertilizer_mai_ssp1vl_relative_30arcmin_annual_2022_2024.nc` | 4b-ssp1vlsoc-noadapt | relative | 2022–2024 | `isimip4b/ssp1vlsoc-noadapt/relative/n-fertilizer_mai_ssp1vl_relative_30arcmin_annual_2022_2100.nc` |
| `n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2024.nc` | 4b-ssp1vlsoc-noadapt | lambda | 2022–2024 | `isimip4b/ssp1vlsoc-noadapt/lambda/n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2100.nc` |

Each ISIMIP4 file is a 720 × 360 × 3 slice with all attributes kept and a `history` attribute, like the ISIMIP3b ones. The histsoc baselines are the last 3 years of the run (around the base year 2020) rather than the first 3 (1850–1852), which are mostly zeros; the ssp1vl baselines are the first 3 years.

## Generating / updating

`tools/regenerate_netcdf_baselines.R` regenerates the baselines of one round. Run it from any directory after an intentional change to that round's output:

    Rscript tools/regenerate_netcdf_baselines.R isimip3b
    Rscript tools/regenerate_netcdf_baselines.R isimip4

- `isimip3b` runs `main("mai", "ssp126", "image", "gfdl-esm4")` with both methods and writes the two ISIMIP3b files, the first 3 steps (2015–2017) of each method's `ssp126soc-adapt/<method>/n-fertilizer_mai_image_gfdl-esm4_ssp126_<method>_annual_2015_2100.nc`.
- `isimip4` runs `main_isimip4()` for maize on `4b-histsoc` and `4b-ssp1vlsoc-noadapt` with both methods and writes the four ISIMIP4 files: the last 3 steps (2019–2021) of the histsoc series and the first 3 (2022–2024) of the ssp1vl series, for each method. It needs about 3 GB of memory.
- `--out-dir <dir>` writes the files to `<dir>` instead of this directory.

The script sets both scaling methods after sourcing the settings, which enable only `lambda`, so a relative-method file is never a stale leftover; don't produce the full outputs with `Rscript fertilizer_scaling_isimip3b.R` or `fertilizer_scaling_isimip4.R` for this. The full outputs go to a temporary directory that is removed afterwards, rather than to `FERT_OUTPUT_BASE_PATH` or `FERT4_OUTPUT_BASE_PATH` (which the `.Renviron` described in [Input data and paths](../../../DEVELOPMENT.md#input-data-and-paths) points at `data/outputs/`), so regenerating leaves your local outputs untouched. Every variable, dimension (including the time calendar) and global attribute of the source is kept, and a `history` attribute records the slice.

Commit the regenerated files together with a message explaining what changed in the script. Accept the changed PNG snapshots in the same commit: `Rscript tools/accept_diagnostics_baseline.R plot_diagnostics_regression` for ISIMIP3b, `Rscript tools/accept_diagnostics_baseline.R isimip4_png_regression` for ISIMIP4.

## When the comparison test fails

A failure means the script's 3-year slice of output drifted from the committed baseline. Decide whether the change is intentional:

- **Intentional** (e.g. you changed the scaling formula): regenerate the baselines (see above) and commit alongside the script change.
- **Unintentional**: bisect to find the regression. The PNG snapshot tests in `_snaps/plot_diagnostics_regression/` (ISIMIP3b) and `_snaps/isimip4_png_regression/` (ISIMIP4) likely also flag the change and can help localize it.
