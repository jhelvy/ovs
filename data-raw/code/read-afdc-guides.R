# Add battery sizes from DOE's yearly guides to data-raw/afdc.csv. Run after a
# build, then build again. Needs pdftools.
#
#   Rscript data-raw/code/read-afdc-guides.R
source("data-raw/code/harmonize.R")
source("data-raw/code/afdc.R")
path <- "data-raw/afdc.csv"
cache <- ".cache/afdc"
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
# Earlier guides give amp-hours, which EPA already reports. There is none for 2026.
rows <- lapply(2023:2025, function(year) {
  file <- file.path(cache, str_c(year, ".pdf"))
  if (!file.exists(file)) {
    httr2::request(str_c("https://afdc.energy.gov/files/u/publication/model-year-", year, "-vehicles")) |>
      httr2::req_timeout(120) |>
      httr2::req_perform(path = file)
  }
  pages <- pdftools::pdf_data(file)
  bind_rows(Map(guide_rows, pages, year, seq_along(pages)))
}) |>
  bind_rows()
found <- arrow::read_parquet("data-raw/output/vehicles.parquet") |>
  match_guide(rows = rows) |>
  guide_batteries()
saved <- readr::read_csv(path, show_col_types = FALSE)
same <- inner_join(found, saved, join_by(id))
message(nrow(rows), " guide rows, ", nrow(found), " vehicles, ", sum(!found$id %in% saved$id), " new. ",
        sum(same$afdc_battery_kwh.x != same$afdc_battery_kwh.y), " differ from saved values.")
writeLines(str_c(names(saved), collapse = ","), path)
rows_insert(saved, filter(found, !id %in% saved$id), by = "id") |>
  arrange(year, make, model, id) |>
  write.table(path, append = TRUE, col.names = FALSE, row.names = FALSE, sep = ",", na = "",
              qmethod = "double")
