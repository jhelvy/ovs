source("data-raw/code/listings.R")

# FuelEconomy.gov listing pages saved by the End of Term Web Archive, which
# crawls government sites. See https://eotarchive.org/data/.
archive_url <- "https://eotarchive.s3.amazonaws.com/"
listing_keys <- c(
  desktop = "gov,fueleconomy)/feg/find.do?action=sbs&id=",
  mobile = "gov,fueleconomy)/m/m.do?action=vehicles&id="
)

archive_request <- function(file, offset, length) {
  httr2::request(paste0(archive_url, file)) |>
    httr2::req_user_agent("OpenVehicleSpecs (https://github.com/jhelvy/ovs)") |>
    httr2::req_headers(Range = sprintf("bytes=%.0f-%.0f", offset, offset + length - 1)) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3)
}

# Return one raw vector per request, or NULL if it failed.
read_archive <- function(file, offset, length) {
  Map(archive_request, file, offset, length) |>
    unname() |>
    httr2::req_perform_parallel(on_error = "continue", max_active = 8, progress = FALSE) |>
    lapply(\(x) if (inherits(x, "httr2_response")) httr2::resp_body_raw(x))
}

# The summary gives the first key of every compressed block of the sorted
# index. The block before the first match can also hold matches.
index_blocks <- function(summary, prefix) {
  first <- which(startsWith(summary$key, prefix))
  before <- if (length(first)) first[1] - 1L else sum(summary$key < prefix)
  slice(summary, unique(c(max(before, 1L), first)))
}

parse_index <- function(lines, kind) {
  prefix <- listing_keys[[kind]]
  lines <- lines[startsWith(lines, prefix) & str_detect(lines, fixed('"status": "200"'))]
  field <- function(name) str_match(lines, str_c('"', name, '": "([^"]*)"'))[, 2]
  tibble(
    id = str_match(str_sub(lines, nchar(prefix) + 1L), "^(\\d+) ")[, 2] |> as.integer(),
    captured = str_match(lines, "^\\S+ (\\d{14}) ")[, 2], kind = kind, url = field("url"),
    file = field("filename"), offset = as.numeric(field("offset")),
    length = as.numeric(field("length"))
  ) |>
    filter(!is.na(id))
}

find_captures <- function(crawl) {
  base <- paste0("eot-index/collections/EOT-", crawl, "/indexes/")
  summary <- readr::read_tsv(
    paste0(archive_url, base, "cluster.summary"), quote = "", col_types = "ccdd",
    col_names = c("key", "file", "offset", "length"), progress = FALSE
  )
  lapply(names(listing_keys), function(kind) {
    blocks <- index_blocks(summary, listing_keys[[kind]])
    pages <- read_archive(paste0(base, blocks$file), blocks$offset, blocks$length)
    if (any(lengths(pages) == 0)) stop("Could not read the whole ", crawl, " index")
    lapply(pages, \(x) parse_index(str_split_1(rawToChar(memDecompress(x, "gzip")), "\n"), kind)) |>
      bind_rows()
  }) |>
    bind_rows()
}

# A record holds archive headers, the server's headers and the page.
read_record <- function(record) {
  bytes <- memDecompress(record, "gzip")
  blank <- grepRaw("\r\n\r\n", bytes, fixed = TRUE, all = TRUE)
  headers <- rawToChar(bytes[blank[1]:blank[2]])
  body <- bytes[-seq_len(blank[2] + 3L)]
  if (str_detect(headers, regex("transfer-encoding: *chunked", ignore_case = TRUE))) body <- join_chunks(body)
  if (identical(body[1:2], as.raw(c(0x1f, 0x8b)))) body <- memDecompress(body, "gzip")
  iconv(rawToChar(body), "UTF-8", "UTF-8", sub = "")
}

join_chunks <- function(body) {
  chunks <- list()
  repeat {
    end <- grepRaw("\r\n", body, fixed = TRUE)
    size <- strtoi(str_extract(rawToChar(body[seq_len(end - 1L)]), "^[0-9a-fA-F]+"), 16L)
    if (is.na(size)) stop("Unreadable chunk")
    if (size == 0L) return(do.call(c, chunks))
    chunks <- c(chunks, list(body[end + 1L + seq_len(size)]))
    body <- body[-seq_len(end + 3L + size)]
  }
}

# The desktop page compares cars in columns. Each row has one cell per car.
# Reword the car's cells like the mobile page, so both pass the same checks.
parse_desktop_listing <- function(html, vehicle) {
  doc <- rvest::read_html(charToRaw(html), encoding = "UTF-8")
  cells <- function(css, parent = doc) rvest::html_elements(parent, css)
  text <- function(x) str_squish(rvest::html_text2(x))
  titles <- text(cells("div.allTabs th.sbsCellHeader[scope=col]")) |>
    str_remove("^X ") |>
    str_remove(" ?Emissions Modified$")
  column <- which(titles == with(vehicle, str_squish(paste(year, make, model))))
  prices <- text(cells("div.allTabs div.msrp"))
  if (length(column) != 1L || length(prices) != length(titles)) {
    stop("Missing or ambiguous vehicle heading")
  }
  ratings <- if (length(titles) == 1L) doc else cells("#tab1 td.fueleconRow")[[column]]
  combined <- str_extract(text(cells("td.combinedMPG", ratings)), "\\d+$")
  range <- text(cells("#tab1 td.range"))[column]
  miles <- function(pattern) str_match(range, pattern)[, 2]
  total <- miles("(\\d+) miles Total Range")
  section <- switch(vehicle$powertrain,
    bev = str_c(combined[1], " mpge All-Electric Range: ", total, " miles"),
    # The first rating is for electricity. "All Elec: 0-27 mi" is the electric distance.
    phev = str_c(
      combined[2], " mpg Total Range: ", total, " miles",
      coalesce(str_c(" Blended Gasoline/Electric Range: ", miles("(\\d+) miles Elec \\+ Gas"), " miles"), ""),
      coalesce(str_c(" Electric Range: ", miles("All Elec: ([0-9 -]+) mi"), " miles"), "")
    ),
    fcev = str_c(combined[1], " mpge"),
    str_c(combined[1], " mpg")
  )
  listing_fields(str_squish(str_c(prices[column], " EPA Fuel Economy Combined: ", section)), vehicle)
}

# The Wayback Machine lists saved comparison pages by address. One page can
# hold several vehicles.
parse_wayback <- function(lines) {
  pages <- str_match(lines, "^(\\d{14}) (\\S+) 200 \\d+$")
  ids <- lapply(str_match_all(pages[, 3], "[?&]id\\d?=(\\d+)"), \(x) as.integer(x[, 2]))
  tibble(id = unlist(ids), captured = rep(pages[, 2], lengths(ids)),
         url = rep(pages[, 3], lengths(ids))) |>
    distinct() |>
    arrange(id, desc(captured)) |>
    mutate(kind = "desktop", file = NA_character_, offset = NA_real_, length = NA_real_)
}

# Pages stay in the cache, so an interrupted run can resume. Ask for one page
# at a time and leave a pause, because the Wayback Machine limits requests.
read_wayback <- function(pages, cache = ".cache/wayback") {
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  key <- str_replace_all(str_extract(pages$url, "(?<=\\?).*"), "[^a-z0-9]+", "-")
  files <- file.path(cache, str_c(pages$captured, "-", key, ".html"))
  Map(function(file, address) {
    if (!file.exists(file)) {
      response <- httr2::request(address) |>
        httr2::req_user_agent("OpenVehicleSpecs (https://github.com/jhelvy/ovs)") |>
        httr2::req_throttle(capacity = 1, fill_time_s = 3) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_error(is_error = \(x) FALSE) |>
        httr2::req_perform() |>
        tryCatch(httr2_failure = \(e) NULL)
      if (is.null(response) || httr2::resp_status(response) != 200L) return(NULL)
      writeBin(httr2::resp_body_raw(response), file)
    }
    iconv(rawToChar(readBin(file, "raw", file.size(file))), "UTF-8", "UTF-8", sub = "")
  }, files, str_c("https://web.archive.org/web/", pages$captured, "id_/", pages$url)) |>
    unname()
}

# Plug-in pages in the archive add nothing to the reviewed listings.
archive_targets <- function(vehicles) {
  filter(vehicles, year >= 2010, !powertrain %in% c("bev", "phev"),
         is.na(msrp_min_usd), is.na(listed_msrp_usd))
}

read_records <- function(pages) {
  read_archive(pages$file, pages$offset, pages$length) |>
    lapply(\(x) tryCatch(read_record(x), error = \(e) NULL))
}

# Vehicles from 2025 on also gain a listing when another source gives a price.
wayback_targets <- function(vehicles) {
  filter(vehicles, year >= 2025 | (year >= 2010 & is.na(msrp_min_usd) & is.na(listed_msrp_usd)))
}

save_archived <- function(found, saved, path, log_path) {
  write_listings(rows_insert(saved, select(found, all_of(names(saved))), by = "id"), path)
  log <- if (file.exists(log_path)) readr::read_csv(log_path, col_types = "icccdd")
  found |>
    select(id, captured, url, file, offset, length) |>
    bind_rows(log) |>
    arrange(id) |>
    mutate(across(c(offset, length), \(x) {
      if_else(is.na(x), NA, format(x, scientific = FALSE, trim = TRUE))
    })) |>
    readr::write_csv(log_path, na = "")
}

# Read the newest page for each vehicle. Try an older one only if the newest
# cannot be read or describes another configuration.
collect_archived <- function(vehicles, captures, read = read_records, tries = 3L) {
  queue <- captures |>
    filter(id %in% vehicles$id) |>
    distinct(id, captured, .keep_all = TRUE) |>
    arrange(id, desc(captured)) |>
    mutate(try = row_number(), .by = id) |>
    filter(try <= tries)
  results <- list()
  done <- integer()
  for (i in seq_len(tries)) {
    pages <- filter(queue, try == i, !id %in% done)
    if (!nrow(pages)) next
    documents <- read(pages)
    results[[i]] <- lapply(seq_len(nrow(pages)), function(k) {
      vehicle <- vehicles[vehicles$id == pages$id[k], ]
      parse <- if (pages$kind[k] == "mobile") parse_listing else parse_desktop_listing
      row <- tryCatch(parse(documents[[k]], vehicle), error = \(e) NULL)
      if (!is.null(row)) bind_cols(row, select(pages[k, ], captured, url, file, offset, length))
    }) |>
      bind_rows()
    if (nrow(results[[i]])) done <- c(done, results[[i]]$id)
  }
  bind_rows(results)
}
