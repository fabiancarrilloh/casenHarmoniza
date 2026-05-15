weighted_sum <- function(x, weight) {
  sum(weight[!is.na(x) & !is.na(weight)], na.rm = TRUE)
}

validation_raw_row_counts <- function(config) {
  purrr::pmap_dfr(
    list(config$path, config$format, config$year),
    function(path, format, year) {
      data <- read_casen_file(path, format)
      dplyr::tibble(year = as.integer(year), raw_rows = nrow(data))
    }
  )
}

validation_missingness <- function(data) {
  purrr::map_dfr(harmonized_person_variables, function(variable) {
    data |>
      dplyr::group_by(.data$year) |>
      dplyr::summarise(
        variable = variable,
        rows = dplyr::n(),
        missing = sum(is.na(.data[[variable]])),
        missing_share = .data$missing / .data$rows,
        .groups = "drop"
      )
  }) |>
    dplyr::select("year", "variable", "rows", "missing", "missing_share")
}

validation_category_counts <- function(data) {
  purrr::map_dfr(categorical_harmonized_variables, function(variable) {
    data |>
      dplyr::transmute(year = .data$year, variable = variable, value = as_numeric_codes(.data[[variable]])) |>
      dplyr::count(.data$year, .data$variable, .data$value, name = "n")
  }) |>
    dplyr::arrange(.data$year, .data$variable, .data$value)
}

validation_weighted_population_total <- function(data) {
  data |>
    dplyr::group_by(.data$year) |>
    dplyr::summarise(weighted_population = sum(.data$expansion_weight, na.rm = TRUE), .groups = "drop")
}

validation_weighted_population_by_region <- function(data) {
  data |>
    dplyr::group_by(.data$year, .data$region) |>
    dplyr::summarise(weighted_population = sum(.data$expansion_weight, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(.data$year, .data$region)
}

validation_weighted_area_shares <- function(data) {
  totals <- validation_weighted_population_total(data)
  data |>
    dplyr::group_by(.data$year, .data$area) |>
    dplyr::summarise(weighted_population = sum(.data$expansion_weight, na.rm = TRUE), .groups = "drop") |>
    dplyr::left_join(totals, by = "year", suffix = c("", "_total")) |>
    dplyr::mutate(weighted_share = .data$weighted_population / .data$weighted_population_total) |>
    dplyr::arrange(.data$year, .data$area)
}

validation_labor_force_distribution <- function(data) {
  data |>
    dplyr::filter(!is.na(.data$age), .data$age >= 15) |>
    dplyr::group_by(.data$year, .data$labor_force_status) |>
    dplyr::summarise(
      n = dplyr::n(),
      weighted_population = sum(.data$expansion_weight, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$year) |>
    dplyr::mutate(weighted_share = .data$weighted_population / sum(.data$weighted_population, na.rm = TRUE)) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$year, .data$labor_force_status)
}

validation_poverty_distribution <- function(data) {
  data |>
    dplyr::group_by(.data$year, .data$income_poverty_status) |>
    dplyr::summarise(
      n = dplyr::n(),
      weighted_population = sum(.data$expansion_weight, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$year) |>
    dplyr::mutate(weighted_share = .data$weighted_population / sum(.data$weighted_population, na.rm = TRUE)) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$year, .data$income_poverty_status)
}

check_result <- function(check_id, status, detail) {
  dplyr::tibble(check_id = check_id, status = status, detail = detail)
}

validation_integrity_checks <- function(data, expected_years = c(2017, 2022, 2024), category_crosswalk = load_category_crosswalk()) {
  checks <- list()
  years <- sort(unique(data$year))
  checks[["years_present"]] <- check_result(
    "years_present",
    if (setequal(years, expected_years)) "pass" else "fail",
    paste("years=", paste(years, collapse = ";"))
  )
  missing_variables <- setdiff(harmonized_person_variables, names(data))
  checks[["required_output_variables"]] <- check_result(
    "required_output_variables",
    if (length(missing_variables) == 0) "pass" else "fail",
    if (length(missing_variables) == 0) paste("variables=", length(harmonized_person_variables)) else paste("missing=", paste(missing_variables, collapse = ";"))
  )
  duplicated_persons <- data |>
    dplyr::count(.data$year, .data$person_id, name = "n") |>
    dplyr::filter(!is.na(.data$person_id), .data$n > 1)
  checks[["person_id_unique_within_year"]] <- check_result(
    "person_id_unique_within_year",
    if (nrow(duplicated_persons) == 0) "pass" else "fail",
    paste("duplicate_person_ids=", nrow(duplicated_persons))
  )
  checks[["person_id_nonmissing"]] <- check_result(
    "person_id_nonmissing",
    if (sum(is.na(data$person_id)) == 0) "pass" else "fail",
    paste("missing=", sum(is.na(data$person_id)))
  )
  checks[["household_id_nonmissing"]] <- check_result(
    "household_id_nonmissing",
    if (sum(is.na(data$household_id)) == 0) "pass" else "fail",
    paste("missing=", sum(is.na(data$household_id)))
  )
  checks[["age_plausible"]] <- check_result(
    "age_plausible",
    if (all(is.na(data$age) | (data$age >= 0 & data$age <= 120))) "pass" else "fail",
    paste("outside_0_120=", sum(!is.na(data$age) & (data$age < 0 | data$age > 120)))
  )
  valid_code_checks <- list(
    sex = c(1, 2),
    area = c(1, 2),
    region = 1:16,
    education_level = 0:6,
    labor_force_status = 1:3,
    income_poverty_status = 1:3
  )
  for (variable in names(valid_code_checks)) {
    invalid <- sum(!is.na(data[[variable]]) & !(data[[variable]] %in% valid_code_checks[[variable]]))
    checks[[paste0(variable, "_valid_codes")]] <- check_result(
      paste0(variable, "_valid_codes"),
      if (invalid == 0) "pass" else "fail",
      paste("invalid=", invalid)
    )
  }
  checks[["weights_positive"]] <- check_result(
    "weights_positive",
    if (sum(is.na(data$expansion_weight) | data$expansion_weight <= 0) == 0) "pass" else "fail",
    paste("missing_or_nonpositive=", sum(is.na(data$expansion_weight) | data$expansion_weight <= 0))
  )
  checks[["survey_stratum_present"]] <- check_result(
    "survey_stratum_present",
    if (sum(is.na(data$survey_stratum)) == 0) "pass" else "fail",
    paste("missing=", sum(is.na(data$survey_stratum)))
  )
  checks[["survey_cluster_present"]] <- check_result(
    "survey_cluster_present",
    if (sum(is.na(data$survey_cluster)) == 0) "pass" else "fail",
    paste("missing=", sum(is.na(data$survey_cluster)))
  )
  for (label_variable in names(label_harmonized_variables)) {
    code_variable <- label_harmonized_variables[[label_variable]]
    labels <- category_crosswalk |>
      dplyr::filter(.data$harmonized_variable == code_variable) |>
      dplyr::transmute(
        year = as.integer(.data$year),
        code_value = suppressWarnings(as.numeric(.data$harmonized_value)),
        expected_label = .data$harmonized_label
      ) |>
      dplyr::distinct(.data$year, .data$code_value, .keep_all = TRUE)
    label_check <- data |>
      dplyr::transmute(
        year = .data$year,
        code_value = suppressWarnings(as.numeric(.data[[code_variable]])),
        observed_label = .data[[label_variable]]
      ) |>
      dplyr::left_join(labels, by = c("year", "code_value")) |>
      dplyr::filter(!is.na(.data$code_value), .data$observed_label != .data$expected_label)
    checks[[paste0(label_variable, "_aligns")]] <- check_result(
      paste0(label_variable, "_aligns"),
      if (nrow(label_check) == 0) "pass" else "fail",
      paste("mismatches=", nrow(label_check))
    )
  }
  dplyr::bind_rows(checks)
}

write_validation_outputs <- function(config_path = project_path("config", "data_paths.csv"), harmonized_path = project_path("data", "processed", "harmonized_person.rds"), output_dir = project_path("reports", "generated")) {
  config <- load_data_paths(config_path)
  if (!file.exists(harmonized_path)) {
    rlang::abort(paste0("Harmonized data not found: ", harmonized_path, ". Run scripts/01_harmonize_person.R first."))
  }
  data <- readRDS(harmonized_path)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  outputs <- list(
    raw_row_counts = validation_raw_row_counts(config),
    missingness = validation_missingness(data),
    category_counts = validation_category_counts(data),
    weighted_population_total = validation_weighted_population_total(data),
    weighted_population_by_region = validation_weighted_population_by_region(data),
    weighted_area_shares = validation_weighted_area_shares(data),
    labor_force_distribution_age15plus = validation_labor_force_distribution(data),
    poverty_status_distribution = validation_poverty_distribution(data),
    integrity_checks = validation_integrity_checks(data)
  )
  purrr::iwalk(outputs, function(table, name) {
    readr::write_csv(table, file.path(output_dir, paste0(name, ".csv")))
  })
  invisible(outputs)
}

load_official_benchmarks <- function(path = project_path("metadata", "official_benchmarks.csv")) {
  read_metadata_csv(path)
}

benchmark_has_value <- function(x) {
  !is.na(x) & trimws(x) != "" & !(tolower(trimws(x)) %in% c("pending", "na", "n/a"))
}

compare_official_benchmarks <- function(benchmark_path = project_path("metadata", "official_benchmarks.csv"), generated_dir = project_path("reports", "generated"), output_path = project_path("reports", "generated", "official_benchmark_comparison.csv")) {
  benchmarks <- load_official_benchmarks(benchmark_path)
  ready <- dplyr::filter(benchmarks, benchmark_has_value(.data$official_value))
  if (nrow(ready) == 0) {
    rlang::abort(paste0(
      "No official benchmark values are populated in ", benchmark_path,
      ". Official benchmark validation is pending. Add verified official_value, source_table, and tolerance values before running this comparison."
    ))
  }
  required_capture_columns <- c("official_source", "source_table")
  missing_capture_columns <- setdiff(required_capture_columns, names(ready))
  if (length(missing_capture_columns) > 0) {
    rlang::abort(paste0("Official benchmark file is missing column(s): ", paste(missing_capture_columns, collapse = ", ")))
  }
  incomplete_capture <- dplyr::filter(ready, !benchmark_has_value(.data$official_source) | !benchmark_has_value(.data$source_table))
  if (nrow(incomplete_capture) > 0) {
    rlang::abort(paste0(
      "Official benchmark row(s) are missing source metadata: ",
      paste(incomplete_capture$benchmark_id, collapse = ", "),
      ". Fill official_source and source_table before comparison."
    ))
  }
  supported_total <- dplyr::filter(ready, .data$validation_id == "VAL-003", .data$geography_level == "national")
  supported_region <- dplyr::filter(ready, .data$validation_id == "VAL-004", .data$geography_level == "region")
  supported <- dplyr::bind_rows(supported_total, supported_region)
  unsupported <- dplyr::anti_join(ready, supported, by = "benchmark_id")
  if (nrow(unsupported) > 0) {
    rlang::abort(paste0(
      "Some populated official benchmark rows do not yet have comparison logic: ",
      paste(unsupported$benchmark_id, collapse = ", "),
      ". Current comparison scaffolding supports national VAL-003 and region-level VAL-004 weighted population totals only."
    ))
  }
  bad_region_subgroups <- dplyr::filter(supported_region, !stringr::str_detect(.data$subgroup, "^region=[0-9]+$"))
  if (nrow(bad_region_subgroups) > 0) {
    rlang::abort(paste0(
      "Region-level benchmark subgroup must use the form region=<code> for row(s): ",
      paste(bad_region_subgroups$benchmark_id, collapse = ", ")
    ))
  }
  numeric_official <- suppressWarnings(as.numeric(supported$official_value))
  if (any(is.na(numeric_official))) {
    rlang::abort(paste0(
      "Official benchmark value must be numeric for populated comparison row(s): ",
      paste(supported$benchmark_id[is.na(numeric_official)], collapse = ", ")
    ))
  }
  numeric_tolerance <- suppressWarnings(as.numeric(supported$tolerance))
  if (any(is.na(numeric_tolerance))) {
    rlang::abort(paste0(
      "Tolerance must be numeric for populated comparison row(s): ",
      paste(supported$benchmark_id[is.na(numeric_tolerance)], collapse = ", "),
      ". Enter an explicit numeric tolerance before running official comparison."
    ))
  }
  total_path <- file.path(generated_dir, "weighted_population_total.csv")
  region_path <- file.path(generated_dir, "weighted_population_by_region.csv")
  if (nrow(supported_total) > 0 && !file.exists(total_path)) {
    rlang::abort(paste0("Generated validation table not found: ", total_path, ". Run scripts/02_validate_outputs.R first."))
  }
  if (nrow(supported_region) > 0 && !file.exists(region_path)) {
    rlang::abort(paste0("Generated validation table not found: ", region_path, ". Run scripts/02_validate_outputs.R first."))
  }
  total_comparison <- dplyr::tibble()
  if (nrow(supported_total) > 0) {
    generated_total <- readr::read_csv(total_path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE) |>
      dplyr::mutate(year = as.integer(.data$year), generated_value = suppressWarnings(as.numeric(.data$weighted_population))) |>
      dplyr::select("year", "generated_value")
    total_comparison <- supported_total |>
      dplyr::mutate(
        year = as.integer(.data$year),
        official_value_numeric = suppressWarnings(as.numeric(.data$official_value)),
        tolerance_numeric = suppressWarnings(as.numeric(.data$tolerance))
      ) |>
      dplyr::left_join(generated_total, by = "year")
  }
  region_comparison <- dplyr::tibble()
  if (nrow(supported_region) > 0) {
    generated_region <- readr::read_csv(region_path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE) |>
      dplyr::mutate(
        year = as.integer(.data$year),
        region_code = as.integer(.data$region),
        generated_value = suppressWarnings(as.numeric(.data$weighted_population))
      ) |>
      dplyr::select("year", "region_code", "generated_value")
    region_comparison <- supported_region |>
      dplyr::mutate(
        year = as.integer(.data$year),
        region_code = as.integer(stringr::str_remove(.data$subgroup, "^region=")),
        official_value_numeric = suppressWarnings(as.numeric(.data$official_value)),
        tolerance_numeric = suppressWarnings(as.numeric(.data$tolerance))
      ) |>
      dplyr::left_join(generated_region, by = c("year", "region_code")) |>
      dplyr::select(-"region_code")
  }
  comparison <- dplyr::bind_rows(total_comparison, region_comparison) |>
    dplyr::mutate(
      difference = .data$generated_value - .data$official_value_numeric,
      absolute_difference = abs(.data$difference),
      comparison_status = dplyr::case_when(
        is.na(.data$generated_value) ~ "fail",
        .data$absolute_difference <= .data$tolerance_numeric ~ "pass",
        TRUE ~ "fail"
      )
    )
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(comparison, output_path)
  benchmark_status <- benchmarks |>
    dplyr::left_join(
      comparison |> dplyr::select("benchmark_id", "generated_value", "difference", "absolute_difference", "comparison_status"),
      by = "benchmark_id"
    ) |>
    dplyr::mutate(
      validation_status = dplyr::case_when(
        !is.na(.data$comparison_status) ~ .data$comparison_status,
        benchmark_has_value(.data$official_value) ~ "warning",
        TRUE ~ "pending"
      )
    )
  readr::write_csv(benchmark_status, file.path(generated_dir, "official_benchmark_status.csv"))
  invisible(comparison)
}

summarize_generated_outputs <- function(output_dir = project_path("reports", "generated"), expected_years = c(2017, 2022, 2024)) {
  expected_files <- dplyr::tibble(
    file = c(
      "raw_row_counts.csv",
      "missingness.csv",
      "category_counts.csv",
      "weighted_population_total.csv",
      "weighted_population_by_region.csv",
      "weighted_area_shares.csv",
      "labor_force_distribution_age15plus.csv",
      "poverty_status_distribution.csv",
      "integrity_checks.csv",
      "official_benchmark_comparison.csv",
      "official_benchmark_status.csv"
    ),
    check_years = c(rep(TRUE, 8), FALSE, FALSE, TRUE)
  )
  if (!dir.exists(output_dir)) {
    message("Generated output directory not found: ", output_dir)
    message("Run scripts/02_validate_outputs.R after harmonization to create internal QA tables.")
    message("These are internal QA outputs, not official benchmark validation.")
    return(invisible(dplyr::mutate(expected_files, exists = FALSE, rows = NA_integer_, years_present = NA_character_, year_check = "not_generated") |> dplyr::select(-"check_years")))
  }
  summary <- purrr::pmap_dfr(expected_files, function(file, check_years) {
    file_name <- file
    path <- file.path(output_dir, file_name)
    if (!file.exists(path)) {
      return(dplyr::tibble(file = file_name, exists = FALSE, rows = NA_integer_, years_present = NA_character_, year_check = "missing_file"))
    }
    data <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
    years <- if ("year" %in% names(data)) sort(unique(suppressWarnings(as.integer(data$year)))) else integer()
    missing_years <- setdiff(expected_years, years)
    unexpected_years <- setdiff(years, expected_years)
    year_check <- if (!check_years) "not_applicable" else dplyr::case_when(
      length(years) == 0 ~ "no_year_column",
      length(missing_years) == 0 && length(unexpected_years) == 0 ~ "ok",
      length(missing_years) > 0 && length(unexpected_years) > 0 ~ paste0("missing ", paste(missing_years, collapse = ";"), "; unexpected ", paste(unexpected_years, collapse = ";")),
      length(missing_years) > 0 ~ paste0("missing ", paste(missing_years, collapse = ";")),
      TRUE ~ paste0("unexpected ", paste(unexpected_years, collapse = ";"))
    )
    dplyr::tibble(
      file = file_name,
      exists = TRUE,
      rows = nrow(data),
      years_present = if (length(years) == 0) NA_character_ else paste(years, collapse = ";"),
      year_check = year_check
    )
  })
  print(summary, n = nrow(summary))
  message("Generated QA files are internal checks only; they are not official benchmark validation.")
  invisible(summary)
}
