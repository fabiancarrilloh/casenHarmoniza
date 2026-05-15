# CASEN Harmoniza

R scripts for harmonizing selected CASEN variables across the 2017, 2022, and 2024 survey files.

Produces one person-level dataset with 19 harmonized variables covering identifiers, geography, demographics, survey weights/design variables, basic education, basic labor-force status, and income-poverty status.

Not included: raw CASEN files, multidimensional poverty, or commune/province companion files.

## Install packages

```r
install.packages(c(
  "haven",
  "dplyr",
  "readr",
  "stringr",
  "rlang",
  "purrr",
  "tidyr"
))
```

## Download the CASEN files

Download the STATA main-base files from the official CASEN pages:

| Year | Official page | Expected local file |
| --- | --- | --- |
| 2017 | https://observatorio.ministeriodesarrollosocial.gob.cl/encuesta-casen-2017 | `casen_2017.dta` extracted from `casen_2017.dta.zip` |
| 2022 | https://observatorio.ministeriodesarrollosocial.gob.cl/encuesta-casen-2022 | `casen_2022.dta` |
| 2024 | https://observatorio.ministeriodesarrollosocial.gob.cl/encuesta-casen-2024 | `casen_2024.dta` |

Use the STATA main-base file from the `Bases de datos` section. Do not use the commune or province companion-base files.

Put the files here:

```text
data/raw/official/casen_2017.dta
data/raw/official/casen_2022.dta
data/raw/official/casen_2024.dta
```

## Set up paths

Check the R setup:

```sh
Rscript scripts/00_check_setup.R
```

Create the local data path config:

```sh
Rscript scripts/00_setup_data_paths.R
```

If needed, create it manually:

```sh
cp config/data_paths.example.csv config/data_paths.csv
```

Then edit `config/data_paths.csv` so it points to your local CASEN files.

## Run

Run the full pipeline:

```sh
Rscript scripts/00_repro_check.R
Rscript scripts/run_pipeline.R
Rscript scripts/04_summarize_outputs.R
Rscript scripts/03_compare_official_benchmarks.R
Rscript scripts/05_example_analysis.R
```

Or run the main steps one by one:

```sh
Rscript scripts/00_preflight_data_paths.R
Rscript scripts/01_harmonize_person.R
Rscript scripts/02_validate_outputs.R
Rscript scripts/04_summarize_outputs.R
Rscript scripts/03_compare_official_benchmarks.R
Rscript scripts/05_example_analysis.R
```

## Outputs

Main harmonized files:

```text
data/processed/harmonized_person.csv
data/processed/harmonized_person.rds
```

Generated reports and checks:

```text
reports/generated/
```

Use `metadata/output_manifest.csv` to compare row counts and file hashes from a reproduced run.

## License

MIT. See [LICENSE](LICENSE).
