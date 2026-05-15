source("R/io.R")
source("R/harmonize.R")

check_required_packages()
preflight_data_paths()
message("Preflight passed: config/data_paths.csv points to readable main-base files with the required raw variables.")
