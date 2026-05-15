harmonized_person_variables <- c(
  "year",
  "household_id",
  "person_id",
  "region",
  "region_name",
  "area",
  "area_label",
  "age",
  "sex",
  "sex_label",
  "expansion_weight",
  "survey_stratum",
  "survey_cluster",
  "education_level",
  "education_level_label",
  "labor_force_status",
  "labor_force_status_label",
  "income_poverty_status",
  "income_poverty_status_label"
)

categorical_harmonized_variables <- c(
  "region",
  "area",
  "sex",
  "education_level",
  "labor_force_status",
  "income_poverty_status"
)

label_harmonized_variables <- c(
  region_name = "region",
  area_label = "area",
  sex_label = "sex",
  education_level_label = "education_level",
  labor_force_status_label = "labor_force_status",
  income_poverty_status_label = "income_poverty_status"
)

load_variable_crosswalk <- function(path = project_path("metadata", "variable_crosswalk.csv")) {
  read_metadata_csv(path)
}

load_category_crosswalk <- function(path = project_path("metadata", "category_crosswalk.csv")) {
  read_metadata_csv(path)
}

as_numeric_codes <- function(x) {
  if (inherits(x, "haven_labelled")) {
    return(as.numeric(x))
  }
  suppressWarnings(as.numeric(x))
}

format_id_part <- function(x) {
  if (inherits(x, "haven_labelled")) {
    x <- as.numeric(x)
  }
  if (is.numeric(x)) {
    out <- ifelse(is.na(x), NA_character_, format(x, scientific = FALSE, trim = TRUE))
  } else {
    out <- as.character(x)
  }
  out
}

make_compound_id <- function(...) {
  parts <- list(...)
  formatted <- lapply(parts, format_id_part)
  missing <- Reduce(`|`, lapply(formatted, is.na))
  out <- do.call(paste, c(formatted, sep = "-"))
  out[missing] <- NA_character_
  out
}

apply_value_policy <- function(data) {
  if ("education_level" %in% names(data)) {
    codes <- as_numeric_codes(data$education_level)
    data$education_level[codes %in% c(-88, -99, 99)] <- NA
  }
  if ("labor_force_status" %in% names(data)) {
    codes <- as_numeric_codes(data$labor_force_status)
    data$labor_force_status[!is.na(codes) & !(codes %in% c(1, 2, 3))] <- NA
  }
  if ("income_poverty_status" %in% names(data)) {
    codes <- as_numeric_codes(data$income_poverty_status)
    data$income_poverty_status[!is.na(codes) & !(codes %in% c(1, 2, 3))] <- NA
  }
  data
}

normalize_harmonized_types <- function(data) {
  for (variable in categorical_harmonized_variables) {
    if (variable %in% names(data) && inherits(data[[variable]], "haven_labelled")) {
      data[[variable]] <- as_numeric_codes(data[[variable]])
    }
  }
  data$year <- as.integer(data$year)
  data
}

add_category_labels <- function(data, category_crosswalk = load_category_crosswalk()) {
  for (label_variable in names(label_harmonized_variables)) {
    code_variable <- label_harmonized_variables[[label_variable]]
    labels <- category_crosswalk |>
      dplyr::filter(.data$harmonized_variable == code_variable) |>
      dplyr::transmute(
        year = as.integer(.data$year),
        code_value = suppressWarnings(as.numeric(.data$harmonized_value)),
        label_value = .data$harmonized_label
      ) |>
      dplyr::distinct(.data$year, .data$code_value, .keep_all = TRUE)
    lookup <- data |>
      dplyr::transmute(
        row_id = dplyr::row_number(),
        year = .data$year,
        code_value = suppressWarnings(as.numeric(.data[[code_variable]]))
      ) |>
      dplyr::left_join(labels, by = c("year", "code_value")) |>
      dplyr::arrange(.data$row_id)
    data[[label_variable]] <- lookup$label_value
  }
  data
}

construct_identifiers <- function(data, raw, year) {
  if (year == 2017) {
    required <- c("folio", "hogar", "o")
    missing <- setdiff(required, names(raw))
    if (length(missing) > 0) {
      rlang::abort(paste0("Year 2017 identifier construction requires raw variable(s): ", paste(missing, collapse = ", ")))
    }
    data$household_id <- make_compound_id(raw$folio, raw$hogar)
    data$person_id <- make_compound_id(raw$folio, raw$hogar, raw$o)
    return(data)
  }
  required <- c("folio", "hogar", "id_persona")
  missing <- setdiff(required, names(raw))
  if (length(missing) > 0) {
    rlang::abort(paste0("Year ", year, " identifier construction requires raw variable(s): ", paste(missing, collapse = ", ")))
  }
  data$household_id <- make_compound_id(raw$folio, raw$hogar)
  data$person_id <- make_compound_id(raw$folio, raw$hogar, raw$id_persona)
  data
}

harmonize_person <- function(data, year, variable_crosswalk = load_variable_crosswalk(), category_crosswalk = load_category_crosswalk()) {
  year <- as.integer(year)
  target_year <- as.character(year)
  rows <- dplyr::filter(
    variable_crosswalk,
    .data$year == target_year,
    .data$harmonized_variable %in% setdiff(harmonized_person_variables, names(label_harmonized_variables))
  )
  missing_metadata <- setdiff(setdiff(harmonized_person_variables, names(label_harmonized_variables)), rows$harmonized_variable)
  if (length(missing_metadata) > 0) {
    rlang::abort(paste0("Missing metadata row(s) for year ", year, ": ", paste(missing_metadata, collapse = ", ")))
  }
  unresolved <- dplyr::filter(rows, .data$raw_variable_name %in% c("pending", ""))
  if (nrow(unresolved) > 0) {
    rlang::abort(paste0(
      "Unresolved raw variable metadata for year ", year, ": ",
      paste(unresolved$harmonized_variable, collapse = ", ")
    ))
  }
  validate_raw_variables(data, rows, year)
  out <- dplyr::tibble(year = rep(year, nrow(data)))
  for (i in seq_len(nrow(rows))) {
    harmonized <- rows$harmonized_variable[[i]]
    raw <- rows$raw_variable_name[[i]]
    if (raw != "constructed") {
      out[[harmonized]] <- data[[raw]]
    }
  }
  out <- construct_identifiers(out, data, year)
  out <- dplyr::select(out, dplyr::all_of(setdiff(harmonized_person_variables, names(label_harmonized_variables))))
  out <- apply_value_policy(out)
  out <- normalize_harmonized_types(out)
  out <- add_category_labels(out, category_crosswalk)
  dplyr::select(out, dplyr::all_of(harmonized_person_variables))
}

harmonize_all_person <- function(config, variable_crosswalk = load_variable_crosswalk(), category_crosswalk = load_category_crosswalk()) {
  pieces <- purrr::pmap(
    list(config$path, config$format, config$year),
    function(path, format, year) {
      raw <- read_casen_file(path, format)
      harmonize_person(raw, year, variable_crosswalk, category_crosswalk)
    }
  )
  dplyr::bind_rows(pieces)
}

write_harmonized_person <- function(data, csv_path = project_path("data", "processed", "harmonized_person.csv"), rds_path = project_path("data", "processed", "harmonized_person.rds")) {
  dir.create(dirname(csv_path), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(rds_path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(data, csv_path)
  saveRDS(data, rds_path)
  invisible(list(csv = csv_path, rds = rds_path))
}
