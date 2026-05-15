source("R/io.R")

check_required_packages()

manifest <- load_source_files()
discovered <- candidate_data_paths(manifest)

message("CASEN source files")
for (i in seq_len(nrow(manifest))) {
  message("")
  message(manifest$year[[i]], ":")
  message("  Official page: ", manifest$official_page_url[[i]])
  message("  Section: ", manifest$official_page_section[[i]])
  message("  Download: ", manifest$target_download_label[[i]])
  message("  Expected local file: ", manifest$expected_data_file[[i]])
  message("  Avoid: ", manifest$avoid_download_labels[[i]])
}

message("")
message("Looking in data/raw/official and ~/Downloads for expected files...")

rows <- vector("list", nrow(discovered))

for (i in seq_len(nrow(discovered))) {
  year <- discovered$year[[i]]
  suggestion <- discovered$discovered_path[[i]]
  default_path <- discovered$local_recommended_path[[i]]
  if (!grepl("^/", default_path)) {
    default_path <- project_path(default_path)
  }

  message("")
  if (!is.na(suggestion)) {
    message(year, ": found ", suggestion)
    chosen <- suggestion
  } else if (interactive()) {
    message(year, ": no matching file found.")
    message("Enter the absolute local path to ", discovered$expected_data_file[[i]], ".")
    message("Leave blank to use the recommended placeholder: ", default_path)
    input <- readline("Path: ")
    chosen <- if (nzchar(input)) input else default_path
  } else {
    chosen <- default_path
    message(year, ": no matching file found; writing recommended placeholder ", chosen)
  }

  format <- infer_casen_format(chosen)
  if (is.na(format)) {
    format <- "dta"
  }

  rows[[i]] <- data.frame(
    year = year,
    path = chosen,
    format = format,
    notes = paste0(
      "Official main-base file. Download label: ",
      discovered$target_download_label[[i]],
      ". Source page: ",
      discovered$official_page_url[[i]]
    ),
    stringsAsFactors = FALSE
  )
}

config <- dplyr::bind_rows(rows)
dir.create(project_path("config"), showWarnings = FALSE, recursive = TRUE)
readr::write_csv(config, project_path("config", "data_paths.csv"))

message("")
message("Wrote config/data_paths.csv.")
message("Next run: Rscript scripts/00_preflight_data_paths.R")
