# Update one source at a time so an EV Compare outage cannot block EPA updates.
source("data-raw/code/sources.R")
args <- commandArgs(trailingOnly = TRUE)
if (!identical(args, "epa") && !identical(args, "evcompare") &&
      !(length(args) == 2L && args[1] == "epa")) {
  stop("Use Rscript data-raw/code/refresh.R epa [saved CSV] or Rscript data-raw/code/refresh.R evcompare")
}

fetch <- function(url) {
  httr2::request(url) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
}

if (args[1] == "epa") {
  dest <- "data-raw/vehicles.csv"
  tmp <- tempfile(tmpdir = "data-raw", fileext = ".csv")
  if (length(args) == 2L) {
    stopifnot(file.copy(args[2], tmp))
  } else {
    response <- fetch("https://www.fueleconomy.gov/feg/epadata/vehicles.csv")
    writeBin(httr2::resp_body_raw(response), tmp)
  }
  latest <- read_epa(tmp)
  old <- read_epa(dest)
  if (nrow(latest) < nrow(old) || max(latest$year) < max(old$year)) {
    stop("EPA download has fewer records or ends earlier. Review the source before replacing it.")
  }
} else {
  dest <- "data-raw/evcompare.json"
  response <- fetch("https://evcompare.org/data/evs.json")
  feed <- jsonlite::fromJSON(httr2::resp_body_string(response)) |> extract_evcompare()
  tmp <- tempfile(tmpdir = "data-raw", fileext = ".json")
  jsonlite::write_json(feed, tmp, auto_unbox = TRUE, pretty = TRUE, na = "null", digits = NA)
}
stopifnot(file.rename(tmp, dest))
message("Updated ", dest, ". Run Rscript data-raw/code/build.R to rebuild the Parquet file.")
