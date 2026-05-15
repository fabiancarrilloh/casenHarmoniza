source("R/io.R")
source("R/harmonize.R")

check_required_packages()

harmonized_path <- project_path("data", "processed", "harmonized_person.rds")
if (!file.exists(harmonized_path)) {
  rlang::abort(paste0("Harmonized data not found: ", harmonized_path, ". Run scripts/run_pipeline.R first."))
}

data <- readRDS(harmonized_path)
output_dir <- project_path("reports", "generated")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

poverty <- data |>
  dplyr::filter(!is.na(.data$income_poverty_status)) |>
  dplyr::mutate(income_poor = .data$income_poverty_status %in% c(1, 2)) |>
  dplyr::group_by(.data$year) |>
  dplyr::summarise(
    weighted_population = sum(.data$expansion_weight, na.rm = TRUE),
    weighted_income_poor = sum(.data$expansion_weight[.data$income_poor], na.rm = TRUE),
    poverty_rate = .data$weighted_income_poor / .data$weighted_population,
    .groups = "drop"
  )

labor <- data |>
  dplyr::filter(!is.na(.data$age), .data$age >= 15, !is.na(.data$labor_force_status_label)) |>
  dplyr::group_by(.data$year, .data$sex_label, .data$labor_force_status_label) |>
  dplyr::summarise(weighted_population = sum(.data$expansion_weight, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(.data$year, .data$sex_label) |>
  dplyr::mutate(weighted_share = .data$weighted_population / sum(.data$weighted_population, na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::arrange(.data$year, .data$sex_label, .data$labor_force_status_label)

readr::write_csv(poverty, file.path(output_dir, "example_poverty_by_year.csv"))
readr::write_csv(labor, file.path(output_dir, "example_labor_by_sex_year.csv"))
message("Wrote example CSVs to reports/generated")
