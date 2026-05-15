source("R/io.R")
source("R/harmonize.R")
source("R/validate.R")

check_required_packages()
compare_official_benchmarks()
message("Wrote official benchmark comparison to reports/generated/official_benchmark_comparison.csv")
