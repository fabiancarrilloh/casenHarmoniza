casen_required_packages <- c("haven", "dplyr", "readr", "stringr", "rlang", "purrr", "tidyr")

check_required_packages <- function(packages = casen_required_packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    rlang::abort(paste0(
      "Missing required R packages: ", paste(missing, collapse = ", "),
      ". Install them with install.packages(c(",
      paste(sprintf('"%s"', missing), collapse = ", "), "))."
    ))
  }
  invisible(TRUE)
}

project_path <- function(...) {
  file.path(getwd(), ...)
}

read_metadata_csv <- function(path) {
  if (!file.exists(path)) {
    rlang::abort(paste0("Metadata file not found: ", path))
  }
  readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
}

load_source_files <- function(path = project_path("metadata", "source_files.csv")) {
  read_metadata_csv(path)
}

infer_casen_format <- function(path) {
  extension <- tolower(tools::file_ext(path))
  if (extension %in% c("dta", "rds", "rdata")) {
    return(extension)
  }
  if (extension == "rda") {
    return("rdata")
  }
  NA_character_
}

candidate_data_paths <- function(manifest = load_source_files(), search_dirs = c(project_path("data", "raw", "official"), path.expand("~/Downloads"))) {
  search_dirs <- unique(search_dirs[file.exists(search_dirs)])
  if (length(search_dirs) == 0) {
    return(dplyr::mutate(manifest, discovered_path = NA_character_, discovered_format = NA_character_))
  }
  files <- unlist(lapply(search_dirs, list.files, recursive = TRUE, full.names = TRUE), use.names = FALSE)
  files <- files[file.exists(files)]
  dplyr::rowwise(manifest) |>
    dplyr::mutate(
      discovered_path = {
        expected <- c(.data$expected_data_file, .data$expected_archive_or_file)
        matches <- files[tolower(basename(files)) %in% tolower(expected)]
        if (length(matches) == 0) NA_character_ else matches[[1]]
      },
      discovered_format = if (is.na(.data$discovered_path)) NA_character_ else infer_casen_format(.data$discovered_path)
    ) |>
    dplyr::ungroup()
}

load_data_paths <- function(path = project_path("config", "data_paths.csv"), years = c(2017, 2022, 2024), check_files = TRUE, check_companion_hints = TRUE) {
  if (!file.exists(path)) {
    rlang::abort(paste0(
      "Local data path config not found: ", path,
      ". Run Rscript scripts/00_setup_data_paths.R, or copy config/data_paths.example.csv to config/data_paths.csv and edit the local official main-base file paths. See metadata/source_files.csv for the official download labels."
    ))
  }
  config <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
  required_columns <- c("year", "path", "format", "notes")
  missing_columns <- setdiff(required_columns, names(config))
  if (length(missing_columns) > 0) {
    rlang::abort(paste0("Data path config is missing columns: ", paste(missing_columns, collapse = ", ")))
  }
  config <- dplyr::mutate(config, year = as.integer(.data$year), path = as.character(.data$path), format = tolower(.data$format))
  bad_years <- config$year[is.na(config$year)]
  if (length(bad_years) > 0) {
    rlang::abort("Data path config has a year value that is not a valid number.")
  }
  unexpected_years <- setdiff(unique(config$year), years)
  if (length(unexpected_years) > 0) {
    rlang::abort(paste0("Data path config includes unsupported year(s): ", paste(unexpected_years, collapse = ", "), ". Supported years are 2017, 2022, and 2024."))
  }
  missing_years <- setdiff(years, config$year)
  if (length(missing_years) > 0) {
    rlang::abort(paste0("Data path config is missing years: ", paste(missing_years, collapse = ", ")))
  }
  duplicate_years <- unique(config$year[duplicated(config$year)])
  if (length(duplicate_years) > 0) {
    rlang::abort(paste0("Data path config has duplicate row(s) for year(s): ", paste(duplicate_years, collapse = ", "), ". Keep exactly one official main-base file per supported year."))
  }
  unsupported <- setdiff(unique(config$format), c("dta", "rds", "rdata"))
  if (length(unsupported) > 0) {
    rlang::abort(paste0("Unsupported data format(s): ", paste(unsupported, collapse = ", "), ". Use dta, rds, or rdata."))
  }
  if (check_companion_hints) {
    companion_hints <- stringr::str_detect(stringr::str_to_lower(config$path), "comuna|comunas|provincia|provincias")
    if (any(companion_hints)) {
      rows <- paste0(config$year[companion_hints], ": ", config$path[companion_hints])
      rlang::abort(paste0(
        "Configured path looks like a territorial companion-base file, which is outside this pipeline: ",
        paste(rows, collapse = "; "),
        ". Use the official main base listed in metadata/source_files.csv."
      ))
    }
  }
  if (check_files) {
    missing_files <- config$path[!file.exists(config$path)]
    if (length(missing_files) > 0) {
      rlang::abort(paste0(
        "Configured CASEN file(s) not found: ",
        paste(missing_files, collapse = "; "),
        ". Check config/data_paths.csv, or run Rscript scripts/00_setup_data_paths.R to search common local folders and write the config."
      ))
    }
  }
  config
}

read_casen_file <- function(path, format) {
  format <- tolower(format)
  if (!file.exists(path)) {
    rlang::abort(paste0("CASEN file not found: ", path))
  }
  if (format == "dta") {
    return(haven::read_dta(path))
  }
  if (format == "rds") {
    data <- readRDS(path)
    if (!inherits(data, "data.frame")) {
      rlang::abort(paste0("RDS file does not contain a data frame: ", path))
    }
    return(data)
  }
  if (format == "rdata") {
    env <- new.env(parent = emptyenv())
    loaded <- load(path, envir = env)
    frames <- loaded[vapply(loaded, function(name) inherits(env[[name]], "data.frame"), logical(1))]
    if (length(frames) != 1) {
      rlang::abort(paste0("RData file must contain exactly one data frame; found ", length(frames), ": ", path))
    }
    return(env[[frames]])
  }
  rlang::abort(paste0("Unsupported data format: ", format))
}

validate_raw_variables <- function(data, crosswalk, year) {
  target_year <- as.character(year)
  if ("year" %in% names(crosswalk)) {
    rows <- dplyr::filter(crosswalk, .data$year == target_year, .data$raw_variable_name != "constructed")
  } else {
    rows <- dplyr::filter(crosswalk, .data$raw_variable_name != "constructed")
  }
  required <- unique(rows$raw_variable_name)
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    rlang::abort(paste0(
      "Year ", year, " is missing required raw variable(s): ", paste(missing, collapse = ", "),
      ". This usually means the configured file is not the expected official main base, or the metadata must be corrected after inspecting the official file."
    ))
  }
  invisible(TRUE)
}

preflight_data_paths <- function(config_path = project_path("config", "data_paths.csv"), years = c(2017, 2022, 2024), variable_crosswalk = load_variable_crosswalk()) {
  config <- load_data_paths(config_path, years = years)
  purrr::pwalk(
    list(config$path, config$format, config$year),
    function(path, format, year) {
      message("Checking ", year, " file: ", path)
      data <- tryCatch(
        read_casen_file(path, format),
        error = function(error) {
          rlang::abort(paste0("Could not open configured file for ", year, ": ", path, ". ", conditionMessage(error)))
        }
      )
      validate_raw_variables(data, variable_crosswalk, year)
      identifier_required <- if (as.integer(year) == 2017) c("folio", "hogar", "o") else c("folio", "hogar", "id_persona")
      identifier_missing <- setdiff(identifier_required, names(data))
      if (length(identifier_missing) > 0) {
        rlang::abort(paste0(
          "Year ", year, " is missing raw identifier variable(s): ",
          paste(identifier_missing, collapse = ", "),
          ". The person and household identifiers cannot be constructed from this file."
        ))
      }
    }
  )
  invisible(config)
}
