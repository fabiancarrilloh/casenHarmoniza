source("R/io.R")
source("R/harmonize.R")
source("R/validate.R")

check_required_packages()

metadata_files <- file.path("metadata", c(
  "variable_crosswalk.csv",
  "category_crosswalk.csv",
  "data_dictionary.csv",
  "source_files.csv",
  "official_benchmarks.csv",
  "output_manifest.csv"
))

metadata_tables <- purrr::set_names(metadata_files) |>
  purrr::map(read_metadata_csv)

synthetic_raw <- data.frame(
  folio = c(1001, 1001, 1002),
  hogar = c(1, 1, 1),
  o = c(1, 2, 1),
  region = c(1L, 1L, 2L),
  area = c(1L, 2L, 1L),
  edad = c(14, 30, 45),
  sexo = c(1, 2, 1),
  expr = c(10, 20, 30),
  varstrat = c(1, 1, 2),
  varunit = c(1, 2, 3),
  educc = c(0, -88, 4),
  activ = c(NA, 1, 3),
  pobreza = c(3, 1, 2)
)

message("Running synthetic in-memory smoke test; no CASEN microdata are read or written.")
harmonized <- harmonize_person(
  synthetic_raw,
  2017,
  metadata_tables[["metadata/variable_crosswalk.csv"]],
  metadata_tables[["metadata/category_crosswalk.csv"]]
)

stopifnot(nrow(harmonized) == nrow(synthetic_raw))
stopifnot(identical(names(harmonized), harmonized_person_variables))
stopifnot(sum(is.na(harmonized$education_level)) == 1)
stopifnot(sum(is.na(harmonized$labor_force_status)) == 1)

validation_missingness(harmonized)
validation_category_counts(harmonized)
validation_weighted_population_total(harmonized)
validation_weighted_population_by_region(harmonized)
validation_weighted_area_shares(harmonized)
validation_labor_force_distribution(harmonized)
validation_poverty_distribution(harmonized)
validation_integrity_checks(harmonized, expected_years = 2017)

message("Setup check passed: R packages, metadata CSVs, harmonization, and validation helpers are loadable without raw CASEN files.")
