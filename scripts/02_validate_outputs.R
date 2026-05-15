source("R/io.R")
source("R/harmonize.R")
source("R/validate.R")

check_required_packages()
write_validation_outputs()
message("Wrote validation CSVs to reports/generated")
