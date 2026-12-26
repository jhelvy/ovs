source("data-raw/code/quality.R")
source("data-raw/code/report.R")

# Read a Markdown table back so the report can be checked against the data.
report_table <- function(lines, heading) {
  after <- lines[seq(which(lines == heading) + 1, length(lines))]
  start <- which(str_starts(after, fixed("| ")))[1]
  rows <- after[seq(start, length(after))]
  rows <- rows[cumall(str_starts(rows, fixed("| ")))][-2]
  cells <- str_split(str_remove_all(rows, "^\\| | \\|$"), fixed(" | "))
  data <- as.data.frame(do.call(rbind, cells[-1]))
  setNames(data, cells[[1]])
}
total <- function(table, column) sum(as.numeric(str_remove_all(table[[column]], ",")))

current <- arrow::read_parquet("data-raw/output/vehicles.parquet")
current_trims <- arrow::read_parquet("data-raw/output/trims.parquet")
epa_names <- names(read_epa("data-raw/vehicles.csv"))

test_that("coverage tables reconcile to the Parquet file", {
  report <- readLines("data-raw/quality-report.md")
  for (heading in str_c("## Coverage by ", c("powertrain", "model year", "make"))) {
    table <- report_table(report, heading)
    expect_equal(total(table, "Records"), nrow(current))
    expect_equal(total(table, "Price"), sum(!is.na(current$match_method)))
    expect_equal(total(table, "MSRP or interval"), sum(!is.na(current$msrp_min_usd)))
    expect_equal(total(table, "All-electric range"), sum(!is.na(current$all_electric_range_mi)))
    expect_equal(total(table, "Horsepower"), sum(!is.na(current$carsheet_horsepower)))
  }
  for (heading in str_c("## Trims by ", c("powertrain", "model year"))) {
    table <- report_table(report, heading)
    expect_equal(total(table, "Vehicles"), nrow(current))
    expect_equal(total(table, "With trims"), n_distinct(current_trims$id))
    expect_equal(total(table, "Trims"), nrow(current_trims))
  }
  expect_equal(total(report_table(report, "## Match quality by powertrain"), "Records"),
               sum(!is.na(current$match_method)))
  expect_equal(nrow(report_table(report, "## Unexplained price differences")),
               sum(current$msrp_conflict, na.rm = TRUE))
  expect_equal(nrow(report_table(report, "## Range conflicts")),
               sum(current$range_conflict, na.rm = TRUE))
  expect_equal(nrow(report_table(report, "## Plug-ins without a price")),
               sum(current$powertrain %in% c("bev", "phev") & is.na(current$match_method)))
})

test_that("identical inputs reproduce the saved report and report no changes", {
  expect_identical(quality_report(current, current_trims, read_previous("vehicles"),
                                  read_previous("trims"), epa_names),
                   readLines("data-raw/quality-report.md"))
  same <- compare_releases(current, current, epa_names)
  expect_equal(same$costs, 0)
  same$costs <- NULL
  expect_equal(vapply(same, NROW, integer(1), USE.NAMES = FALSE), rep(0L, 7))
})

test_that("the report compares with the newest data release in the history", {
  repo <- tempfile()
  git <- function(...) {
    settings <- c("user.name=test", "user.email=test", "commit.gpgsign=false", "tag.gpgsign=false")
    args <- c("-C", repo, rbind("-c", settings), ...)
    expect_equal(system2("git", shQuote(args), stdout = FALSE, stderr = FALSE), 0)
  }
  dir.create(repo)
  expect_null(latest_release(repo))
  git("init", "-b", "main")
  git("commit", "--allow-empty", "-m", "first")
  expect_null(latest_release(repo))
  git("tag", "data-2026.12.25")
  git("commit", "--allow-empty", "-m", "second")
  git("tag", "data-2026.12.25.1")
  git("commit", "--allow-empty", "-m", "package release")
  git("tag", "v0.1.0")
  expect_equal(latest_release(repo), "data-2026.12.25.1")
})

test_that("the first release needs no baseline and a missing one stops the report", {
  expect_null(read_previous("vehicles", NULL))
  first <- quality_report(current, current_trims, NULL, NULL, epa_names)
  expect_true("This is the first release, so there is nothing to compare." %in% first)
  expect_error(read_previous("vehicles", "data-0"), "Cannot read the previous release")
  # This release came before the trims file.
  expect_null(read_previous("trims", "d3c602120cb059e4f5318d902dada99b26588975"))
})

test_that("EPA revisions stay separate from changes to evidence and rules", {
  old <- tibble(id = 1:4, comb08 = c(30, 31, 32, 33), msrp_min_usd = c(10, 20, NA, 40), gone = 1)
  new <- tibble(id = c(5L, 1:3), comb08 = c(35, 30, 99, 32),
                msrp_min_usd = c(50, NA, 21, 30), added = 1)
  changes <- compare_releases(old, new, c("id", "comb08"))
  expect_equal(changes$added$id, 5)
  expect_equal(changes$removed$id, 4)
  expect_equal(changes$epa$id, 2)
  expect_equal(changes$rules$id, c(1, 3))
  expect_equal(changes$revised$id, 2)
  expect_equal(changes$new_fields, "added")
  expect_equal(changes$dropped_fields, "gone")
  counts <- count_changes(changes$rules)
  expect_equal(c(counts$Gained, counts$Lost, counts$Changed), c(1, 1, 0))
})

test_that("a new fuel price is not a revised EPA record", {
  old <- tibble(id = 1:2, comb08 = 30, fuelCost08 = 1500, youSaveSpend = 100)
  new <- tibble(id = 1:2, comb08 = c(30, 29), fuelCost08 = 1600, youSaveSpend = c(100, 90))
  changes <- compare_releases(old, new, names(old))
  expect_equal(unique(changes$epa$id), 2)
  expect_equal(changes$costs, 1)
})

test_that("new unmatched EPA IDs are listed until they have a price", {
  id <- filter(current, is.na(match_method), powertrain == "bev")$id[1]
  report <- quality_report(current, current_trims, filter(current, id != .env$id), NULL, epa_names)
  expect_equal(report_table(report, "## New EPA IDs awaiting matches")$ID, as.character(id))
})

test_that("trim changes follow the stable ID", {
  now <- tibble(ovs_id = c("a", "b", "d"), msrp_usd = c(1, 3, 4))
  before <- tibble(ovs_id = c("a", "b", "c"), msrp_usd = c(1, 2, 3))
  expect_equal(str_extract(trim_changes(now, before), "\\d+$"), c("1", "1", "1"))
  expect_match(trim_changes(now, NULL), "no trims file")
})
