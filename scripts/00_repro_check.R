source("R/io.R")
source("R/harmonize.R")

check_required_packages()

message("Checking metadata...")
source_files <- load_source_files()
crosswalk <- load_variable_crosswalk()
dictionary <- read_metadata_csv(project_path("metadata", "data_dictionary.csv"))

expected_years <- c("2017", "2022", "2024")
source_years <- unique(source_files$year)
crosswalk_years <- unique(crosswalk$year)

metadata_ok <- all(expected_years %in% source_years) &&
  all(expected_years %in% crosswalk_years)

dictionary_ok <- all(unique(dictionary$variable_name) %in% unique(crosswalk$harmonized_variable))

message("  Supported years listed: ", if (metadata_ok) "pass" else "fail")
message("  Data dictionary covered by crosswalk: ", if (dictionary_ok) "pass" else "fail")

message("")
message("Checking local data configuration...")

config_path <- project_path("config", "data_paths.csv")
if (!file.exists(config_path)) {
  message("  config/data_paths.csv: missing")
  message("  Run Rscript scripts/00_setup_data_paths.R after downloading the official files listed in metadata/source_files.csv.")
  quit(status = 1)
}

config <- tryCatch(
  load_data_paths(config_path, check_files = FALSE),
  error = function(error) {
    message("  config/data_paths.csv: fail")
    message("  ", conditionMessage(error))
    quit(status = 1)
  }
)

missing_files <- config$path[!file.exists(config$path)]
if (length(missing_files) > 0) {
  message("  Local files: missing")
  for (path in missing_files) {
    message("    ", path)
  }
  message("  Edit config/data_paths.csv or rerun Rscript scripts/00_setup_data_paths.R.")
  quit(status = 1)
}

message("  Local files: pass")

message("")
message("Checking readable files and required variables...")

tryCatch(
  {
    preflight_data_paths(config_path, variable_crosswalk = crosswalk)
    message("")
    message("Reproduction check passed. You can run Rscript scripts/run_pipeline.R.")
  },
  error = function(error) {
    message("")
    message("Reproduction check failed.")
    message(conditionMessage(error))
    quit(status = 1)
  }
)
