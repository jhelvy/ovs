# Add FuelEconomy.gov listing prices for recent vehicles from pages saved by the
# Internet Archive's Wayback Machine. Run after a build, then build again:
#
#   Rscript data-raw/code/collect-wayback-listings.R 20250801
#
# The date is the oldest page to use. Pages are cached, so a run can resume.
source("data-raw/code/archive.R")
from <- commandArgs(trailingOnly = TRUE)
if (length(from) != 1 || !str_detect(from, "^20\\d{6}$")) {
  stop("Give the date of the oldest page, as 20250801")
}
path <- "data-raw/epa-listings.csv"
log_path <- "data-raw/epa-listings-archive.csv"
saved <- readr::read_csv(path, col_types = "iiccddd")
index <- httr2::request("https://web.archive.org/cdx/search/cdx") |>
  httr2::req_url_query(
    url = "www.fueleconomy.gov/feg/Find.do?action=sbs&id", matchType = "prefix", from = from,
    fl = "timestamp,original,statuscode,length", filter = "statuscode:200", limit = 100000
  ) |>
  httr2::req_timeout(120) |>
  httr2::req_retry(max_tries = 3) |>
  httr2::req_perform() |>
  httr2::resp_body_string() |>
  str_split_1("\n")
targets <- arrow::read_parquet("data-raw/output/vehicles.parquet") |>
  wayback_targets() |>
  filter(!id %in% saved$id)
captures <- parse_wayback(index)
pages <- collect_archived(targets, captures, read_wayback)
found <- filter(pages, !is.na(epa_listing_min_usd) | !is.na(epa_listing_electric_mi))
message(nrow(targets), " vehicles without a listing, ", sum(targets$id %in% captures$id), " archived, ",
        nrow(pages), " read, ", nrow(found), " with a price or electric range")
save_archived(found, saved, path, log_path)
