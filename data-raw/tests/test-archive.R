library(testthat)
source("data-raw/code/archive.R")

saab <- tibble(id = 31193L, year = 2012L, make = "Saab", model = "9-3 Sedan AWD",
               powertrain = "gasoline", comb08 = 22)
desktop <- paste0(
  "<div class='allTabs'><table><tr><th class='sbsCellHeader' scope='col'><div>X</div>\n2012\nSaab\n",
  "9-3 Sedan AWD</th></tr><tr><td><div class='msrp'>MSRP: $32,395 - $37,115</div></td></tr></table></div>",
  "<div id='tab1'><table><tr><td class='combinedMPG'><span>Combined MPG:</span>22</td></tr></table></div>"
)
unpriced <- sub("MSRP: .*?</div>", "</div>", desktop)
record <- function(html, headers = "Content-Type: text/html", body = charToRaw(html)) {
  head <- charToRaw(paste0("WARC/1.0\r\nWARC-Type: response\r\n\r\nHTTP/1.1 200 OK\r\n", headers, "\r\n\r\n"))
  memCompress(c(head, body), "gzip")
}
capture <- function(id, captured, offset, kind = "desktop") {
  tibble(id = id, captured = captured, kind = kind, url = "u", file = "f", offset = offset, length = 1)
}

test_that("a desktop page supplies a price only for the exact configuration", {
  row <- parse_desktop_listing(desktop, saab)
  expect_equal(row$epa_listing_min_usd, 32395)
  expect_equal(row$epa_listing_max_usd, 37115)
  expect_true(is.na(row$epa_listing_electric_mi))
  one <- parse_desktop_listing(sub(" - \\$37,115", "", desktop), saab)
  expect_equal(one$epa_listing_max_usd, 32395)
  modified <- sub("AWD</th>", "AWD<div>Emissions Modified</div></th>", desktop)
  expect_equal(parse_desktop_listing(modified, saab)$epa_listing_min_usd, 32395)
  expect_true(is.na(parse_desktop_listing(unpriced, saab)$epa_listing_min_usd))
  expect_error(parse_desktop_listing(sub("9-3 Sedan", "9-3 Wagon", desktop), saab))
  expect_error(parse_desktop_listing(sub("</span>22", "</span>23", desktop), saab))
  expect_error(parse_desktop_listing(paste(desktop, desktop), saab))
  expect_error(parse_desktop_listing(sub("37,115", "TBD", desktop), saab))
})

# Each row of a comparison has one cell per car.
comparison <- function(cars) {
  cell <- function(x) paste0("<td>", x, "</td>", collapse = "")
  paste0(
    "<div class='allTabs'><table><tr>",
    paste0("<th class='sbsCellHeader' scope='col'>", cars$title, "</th>", collapse = ""), "</tr><tr>",
    cell(paste0("<div class='msrp'>", cars$price, "</div>")), "</tr></table></div><div id='tab1'><table><tr>",
    paste0("<td class='fueleconRow'><table><tr>", cars$rating, "</tr></table></td>", collapse = ""),
    "</tr><tr>", paste0("<td class='range'>", cars$range, "</td>", collapse = ""), "</tr></table></div>"
  )
}
combined <- function(x) paste0("<td class='combinedMPG'><span>Combined MPG:</span>", x, "</td>")

test_that("a comparison page supplies each car from its own column", {
  cars <- tibble(title = c("2026 Audi Q7", "2026 Audi SQ7"), price = c("MSRP: $62,000", ""),
                 rating = combined(c(22, 16)), range = "")
  q7 <- tibble(id = 49893L, year = 2026L, make = "Audi", model = "Q7", powertrain = "gasoline", comb08 = 22)
  sq7 <- mutate(q7, id = 49561L, model = "SQ7", comb08 = 16)
  expect_equal(parse_desktop_listing(comparison(cars), q7)$epa_listing_min_usd, 62000)
  expect_true(is.na(parse_desktop_listing(comparison(cars), sq7)$epa_listing_min_usd))
  expect_error(parse_desktop_listing(comparison(cars), mutate(q7, comb08 = 16)))
  expect_error(parse_desktop_listing(comparison(mutate(cars, title = "2026 Audi Q7")), q7), "heading")
})

test_that("desktop pages for plug-ins must show the same ranges", {
  car <- tibble(title = "2026 MINI Countryman SE ALL4", price = "MSRP: $45,200 - $48,600",
                rating = combined(96), range = "212 miles Total Range")
  mini <- tibble(id = 50222L, year = 2026L, make = "MINI", model = "Countryman SE ALL4",
                 powertrain = "bev", comb08 = 96, range = 212, rangeA = NA_character_)
  expect_equal(parse_desktop_listing(comparison(car), mini)$epa_listing_max_usd, 48600)
  expect_error(parse_desktop_listing(comparison(car), mutate(mini, range = 200)))
  hybrid <- tibble(title = "2025 Porsche Panamera 4 e-Hybrid", price = "MSRP: $115,500",
                   rating = paste0(combined(55), combined(21)),
                   range = "28 miles <br>Elec + Gas<br>All Elec: 0-27 mi 490 miles <br>Total Range")
  porsche <- tibble(id = 49163L, year = 2025L, make = "Porsche", model = "Panamera 4 e-Hybrid",
                    powertrain = "phev", comb08 = 21, range = 490, rangeA = "28")
  row <- parse_desktop_listing(comparison(hybrid), porsche)
  expect_equal(c(row$epa_listing_min_usd, row$epa_listing_electric_mi), c(115500, 27))
  # An electric distance above the charge-depleting range is withheld.
  above <- mutate(hybrid, range = sub("0-27", "0-29", range))
  expect_true(is.na(parse_desktop_listing(comparison(above), porsche)$epa_listing_electric_mi))
  electric <- mutate(hybrid, range = "28 miles All Elec 490 miles Total Range")
  expect_true(is.na(parse_desktop_listing(comparison(electric), porsche)$epa_listing_electric_mi))
  expect_error(parse_desktop_listing(comparison(hybrid), mutate(porsche, rangeA = "30")))
  expect_error(parse_desktop_listing(comparison(hybrid), mutate(porsche, comb08 = 55)))
})

test_that("the Wayback index gives every vehicle its pages, newest first", {
  lines <- c(
    "20251009232226 https://fueleconomy.gov/feg/Find.do?action=sbs&id=49893&id=49561 200 19000",
    "20261111075927 https://www.fueleconomy.gov:80/feg/Find.do?action=sbs&id1=49893&id2=1 200 14000",
    "20261111075928 https://www.fueleconomy.gov/feg/Find.do?action=sbs&id= 200 5119"
  )
  out <- parse_wayback(lines)
  expect_equal(filter(out, id == 49893)$captured, c("20261111075927", "20251009232226"))
  expect_setequal(out$id, c(49893, 49561, 1))
})

test_that("Wayback pages are read once and then come from the cache", {
  cache <- tempfile()
  page <- tibble(captured = "20251009232226", url = "https://fueleconomy.gov/feg/Find.do?action=sbs&id=1")
  served <- 0
  serve <- function(status) function(req) {
    served <<- served + 1
    expect_equal(req$url, paste0("https://web.archive.org/web/20251009232226id_/", page$url))
    httr2::response(status, body = charToRaw(desktop))
  }
  expect_equal(httr2::with_mocked_responses(serve(404), read_wayback(page, cache)), list(NULL))
  failure <- structure(class = c("httr2_failure", "error", "condition"), list(message = "x"))
  offline <- function(req) stop(failure)
  expect_equal(httr2::with_mocked_responses(offline, read_wayback(page, cache)), list(NULL))
  for (i in 1:2) {
    expect_equal(httr2::with_mocked_responses(serve(200), read_wayback(page, cache)), list(desktop))
  }
  expect_equal(served, 2)
})

test_that("archive records are read whether plain, compressed or sent in chunks", {
  expect_equal(read_record(record(desktop)), desktop)
  zipped <- tempfile()
  con <- gzfile(zipped, "wb")
  writeBin(charToRaw(desktop), con)
  close(con)
  body <- readBin(zipped, "raw", file.size(zipped))
  expect_equal(read_record(record("", "Content-Encoding: gzip", body)), desktop)
  chunked <- charToRaw("5\r\nhello\r\n6;x=1\r\n world\r\n0\r\n\r\n")
  expect_equal(read_record(record("", "Transfer-Encoding: chunked", chunked)), "hello world")
  expect_error(read_record(record("", "Transfer-Encoding: chunked", charToRaw("zz\r\nhello\r\n"))), "chunk")
})

test_that("index lines give successful captures of single vehicles", {
  line <- function(key, status = "200") {
    paste0(listing_keys[["desktop"]], key, ' 20250412011417 {"url": "https://x", "status": "', status,
           '", "length": "13842", "offset": "6130139584", "filename": "a.warc.gz"}')
  }
  lines <- c(line("31193"), line("31193", "404"), line("31193&id=2"), "gov,other)/ 2025")
  out <- parse_index(lines, "desktop")
  expect_equal(out$id, 31193L)
  expect_equal(out$captured, "20250412011417")
  expect_equal(out$offset, 6130139584)
  summary <- tibble(key = c("a", "b", "c1", "c2", "d"))
  expect_equal(index_blocks(summary, "c")$key, c("b", "c1", "c2"))
  expect_equal(index_blocks(summary, "bb")$key, "b")
})

test_that("the newest readable page wins and older ones are tried only after a failure", {
  other <- sub("Saab", "Volvo", desktop)
  older <- sub("32,395", "30,000", desktop)
  read_from <- function(saved) function(pages) lapply(pages$offset, \(i) saved[[i]])
  captures <- bind_rows(capture(31193L, "2016", 1), capture(31193L, "2024", 2), capture(1L, "2024", 9))
  run <- function(...) collect_archived(saab, captures, read_from(list(...)))
  expect_equal(run(older, desktop)$epa_listing_min_usd, 32395)
  expect_equal(run(older, other)$epa_listing_min_usd, 30000)
  expect_equal(run(older, other)$captured, "2016")
  expect_true(is.na(run(older, unpriced)$epa_listing_min_usd))
  expect_equal(nrow(run(other, other)), 0)
  offline <- function(pages) vector("list", nrow(pages))
  expect_equal(nrow(collect_archived(saab, captures, offline)), 0)
})

test_that("range requests ask for exact bytes and report failures as NULL", {
  out <- httr2::with_mocked_responses(function(req) {
    expect_equal(req$headers$Range, "bytes=6130139584-6130139593")
    httr2::response(body = charToRaw("x"))
  }, read_archive("a.warc.gz", 6130139584, 10))
  expect_equal(out, list(charToRaw("x")))
  pages <- tibble(file = "a", offset = 0, length = 1)
  read <- httr2::with_mocked_responses(\(req) httr2::response(body = record(desktop)), read_records(pages))
  expect_equal(read, list(desktop))
  expect_equal(httr2::with_mocked_responses(\(req) httr2::response(404), read_records(pages)), list(NULL))
})

test_that("saving adds rows to the listings and the log without changing others", {
  path <- tempfile()
  log_path <- tempfile()
  saved <- tibble(id = 5L, year = 2012L, make = "A", model = "B", epa_listing_min_usd = 1000,
                  epa_listing_max_usd = 1000, epa_listing_electric_mi = NA_real_)
  row <- parse_desktop_listing(desktop, saab)
  save_archived(bind_cols(row, select(capture(1L, "2016", 6130139584), !c(id, kind))), saved, path, log_path)
  wayback <- mutate(capture(1L, "2026", NA_real_), file = NA_character_, length = NA_real_)
  old <- readr::read_csv(path, col_types = "iiccddd")
  save_archived(bind_cols(mutate(row, id = 9L), select(wayback, !c(id, kind))), old, path, log_path)
  expect_equal(readr::read_csv(path, col_types = "iiccddd")$epa_listing_min_usd, c(1000, 32395, 32395))
  log <- readr::read_csv(log_path, col_types = "icccdd")
  expect_equal(log$offset, c(NA, 6130139584))
  expect_equal(readLines(log_path)[2], "9,2026,u,,,")
  # A listing is never replaced.
  expect_error(save_archived(bind_cols(row, select(capture(1L, "2016", 1), !c(id, kind))),
                             readr::read_csv(path, col_types = "iiccddd"), path, log_path))
  cars <- tibble(year = c(2025, 2024, 2024, 2009), msrp_min_usd = c(1, 1, NA, NA), listed_msrp_usd = NA)
  expect_equal(wayback_targets(cars)$year, c(2025, 2024))
})

test_that("archived prices fill gaps only and keep a link to the saved page", {
  log <- readr::read_csv("data-raw/epa-listings-archive.csv", col_types = "icccdd")
  listings <- readr::read_csv("data-raw/epa-listings.csv", show_col_types = FALSE)
  vehicles <- arrow::read_parquet("data-raw/output/vehicles.parquet")
  expect_false(anyDuplicated(log$id) > 0)
  expect_true(all(log$id %in% vehicles$id))
  expect_true(all(str_detect(log$url, paste0("fueleconomy\\.gov/.*id=", log$id, "(&|$)"))))
  # End of Term pages have a file. The Wayback Machine's need only a date and address.
  recent <- filter(log, is.na(file))
  expect_true(all(is.na(recent$offset) & is.na(recent$length)))
  expect_true(all(recent$captured >= "20250801"))
  supra <- filter(vehicles, id == 49178)
  expect_equal(c(supra$epa_listing_min_usd, supra$msrp_min_usd), c(31200, NA))
  log <- filter(log, !is.na(file))
  out <- filter(vehicles, id %in% log$id)
  expect_false(anyNA(filter(listings, id %in% log$id)$epa_listing_min_usd))
  expect_true(all(out$year >= 2010 & !out$powertrain %in% c("bev", "phev")))
  # These pages show the price of a conversion package or a cheaper version.
  wrong <- c(30042, 38564, 38565, 39920, 44055, 44056)
  expect_setequal(archive_targets(out)$id, wrong)
  expect_false(anyNA(filter(out, id %in% wrong)$epa_listing_min_usd))
  # A model alias can name the trims of a listed vehicle. Their prices come first.
  aliased <- out$msrp_source == "carsheet" & out$carsheet_match %in% "alias"
  expect_true(all(aliased | out$msrp_source %in% "epa_listing" | out$id %in% wrong))
  saab <- filter(out, id == 31193)
  expect_equal(c(saab$msrp_min_usd, saab$msrp_max_usd), c(32395, 37115))
})
