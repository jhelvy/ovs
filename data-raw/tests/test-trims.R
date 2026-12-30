source("data-raw/code/enrich.R")
source("data-raw/code/quality.R")
source("data-raw/code/trims.R")
source("data-raw/code/car-and-driver.R")

saved <- arrow::read_parquet("data-raw/output/vehicles.parquet")
public <- arrow::read_parquet("data-raw/output/trims.parquet")
carsheet <- arrow::read_parquet("data-raw/carsheet.parquet")
feed <- read_evcompare()$models
prices <- read_records("data-raw/manufacturer.csv")
cad <- arrow::read_parquet("data-raw/car-and-driver.parquet")
cad_trims <- car_and_driver_trims(saved, cad, carsheet)
no_cad <- cad_trims[0, ]

test_that("the saved trims rebuild from the inputs and registry without new IDs", {
  registry <- read_registry()
  found <- find_trims(saved, carsheet, feed, prices, cad_trims)
  expect_identical(update_registry(found, registry), registry)
  expect_identical(add_ovs_ids(found, registry), public)
})

test_that("trims hold only their own values and join to one vehicle", {
  expect_named(public, c("ovs_id", "id", "trim", "msrp_usd", "horsepower", "curb_weight_lbs",
                         "battery_kwh", "sources", "source_id",
                         "msrp_includes_delivery", "shared"))
  expect_false(anyNA(public[c("msrp_includes_delivery", "shared")]))
  expect_false(anyNA(public$ovs_id) || anyDuplicated(public$ovs_id) > 0)
  expect_false(anyDuplicated(transmute(public, id, key = name_key(trim))) > 0)
  expect_true(all(public$id %in% saved$id))
  expect_true(all(public$msrp_usd > 0))
  # The trim prices reproduce the bounds in the vehicle file, unless the list
  # comes from Car and Driver and the bounds from another source.
  bounds <- public |>
    filter(!any(str_detect(sources, "car_and_driver")), .by = id) |>
    summarise(low = min(msrp_usd), high = max(msrp_usd), .by = id) |>
    inner_join(saved, join_by(id))
  expect_equal(bounds$low, bounds$msrp_min_usd)
  expect_equal(bounds$high, bounds$msrp_max_usd)
})

test_that("source_id leads to the record with the trim's price", {
  expect_false(anyNA(public$source_id))
  first <- public |>
    left_join(select(saved, id, year, make, baseModel), join_by(id)) |>
    mutate(source = str_extract(sources, "^[^|]+"))
  from <- function(name) filter(first, source == name)
  sheet <- inner_join(from("carsheet"), carsheet, join_by(source_id == carsheet_id),
                      suffix = c("", ".source"))
  expect_equal(nrow(sheet), nrow(from("carsheet")))
  expect_equal(sheet$msrp_usd, as.numeric(sheet$msrp))
  expect_equal(sheet$year, as.integer(sheet$year.source))
  evs <- inner_join(from("evcompare"), feed, join_by(source_id == id), suffix = c("", ".source"))
  expect_equal(nrow(evs), nrow(from("evcompare")))
  expect_equal(evs$msrp_usd, as.numeric(evs$msrp))
  # A page's price is higher only by the delivery fee.
  pages <- inner_join(from("car_and_driver"), cad, join_by(source_id == url), suffix = c("", ".source"))
  expect_equal(nrow(pages), nrow(from("car_and_driver")))
  expect_equal(pages$year, as.integer(pages$year.source))
  expect_true(all(if_else(pages$msrp_includes_delivery, pages$price == pages$msrp_usd,
                          pages$price > pages$msrp_usd)))
  maker <- inner_join(from("manufacturer"), prices,
                      join_by(id, source_id == url, msrp_usd == msrp), relationship = "many-to-many")
  expect_setequal(maker$ovs_id, from("manufacturer")$ovs_id)
  epa <- from("epa_listing")
  expect_equal(str_extract(epa$source_id, "[0-9]+$"), as.character(epa$id))
})

test_that("identified trims are listed and unresolved ones are left out", {
  kia <- filter(public, id == 48666)
  expect_equal(kia$trim, c("EX", "SX Touring"))
  expect_equal(kia$msrp_usd, c(34490, 40790))
  # One known trim is useful in its own file.
  expect_equal(filter(public, id == 47809)$msrp_usd, 64500)
  # Two AMG GTs share the Base coupe, so both list it.
  amg <- filter(public, id %in% c(43518, 43521))
  expect_equal(amg$trim, c("Base", "Base, Coupe", "Base, Convertible"))
  expect_equal(amg$shared, c(TRUE, TRUE, FALSE))
  # EV Compare's EX30 Single Motor was not sold in the US for 2025.
  expect_false(any(c(48449, 48450) %in% public$id))
})

test_that("labels drop the model and drive but keep a name", {
  expect_equal(
    trim_label(c("EX90 Twin Motor, Plus", "Select SR RWD", "Taycan", "AWD", "GT (AWD) Plus"),
               c("EX90", "Mustang Mach-E", "Taycan", "Leaf", "GT+")),
    c("Twin Motor, Plus", "Select SR", "Base", "AWD", "GT (AWD) Plus")
  )
})

test_that("two sources for one trim share a row and siblings keep their own values", {
  vehicle <- filter(saved, id == 48666) |> mutate(carsheet_ids = "a|b")
  cars <- carsheet[1:2, ] |>
    mutate(carsheet_id = c("a", "b"), trim = c("ex", "Other"), msrp = c(1, 2),
           horsepower = c(180, 200), curb_weight_lbs = c(3500, 3600))
  found <- find_trims(vehicle, cars, feed, prices, no_cad)
  expect_equal(found$trim, c("EX", "SX Touring"))
  expect_equal(found$sources, c("manufacturer|carsheet", "manufacturer"))
  expect_equal(found$source_id, filter(prices, id == 48666)$url)
  expect_equal(found$msrp_usd, c(34490, 40790))
  expect_equal(found$horsepower, c(180, NA))
})

rows <- tibble(id = c(2L, 2L, 3L), trim = c("EX", "SX Touring", "Base"))
registry <- update_registry(rows, read_registry()[0, ])

test_that("order, spelling, prices and new trims leave existing IDs unchanged", {
  expect_equal(registry$ovs_id, c("OVS-000001", "OVS-000002", "OVS-000003"))
  changed <- bind_rows(tibble(id = 1L, trim = "LT"), rows[3:1, ], tibble(id = 3L, trim = "GT")) |>
    mutate(trim = str_to_upper(trim))
  updated <- update_registry(changed, registry)
  expect_equal(updated[1:3, ], registry)
  expect_equal(updated$epa_id[4:5], c(1, 3))
  expect_equal(updated$ovs_id[4:5], c("OVS-000004", "OVS-000005"))
  expect_identical(update_registry(changed, updated), updated)
})

test_that("a trim that drops out keeps its ID and a possible rename needs review", {
  expect_identical(update_registry(rows[c(1, 3), ], registry), registry)
  expect_identical(update_registry(rows, registry), registry)
  renamed <- mutate(rows, trim = c("EX", "SX Prestige", "Base"))
  expect_error(update_registry(renamed, registry), "2/SX Touring")
  # Correcting the registry label keeps the ID.
  corrected <- mutate(registry, trim = renamed$trim)
  expect_identical(update_registry(renamed, corrected), corrected)
})

test_that("a reviewed split retires the old ID for good", {
  retired <- mutate(registry, retired = as.Date(c(NA, "2027-01-31", NA)))
  split <- tibble(id = c(2L, 2L, 2L, 3L), trim = c("EX", "SX 5-Seat", "SX 7-Seat", "Base"))
  updated <- update_registry(split, retired)
  expect_equal(updated$ovs_id[4:5], c("OVS-000004", "OVS-000005"))
  linked <- mutate(updated, successors = c(NA, "OVS-000004|OVS-000005", NA, NA, NA))
  expect_identical(update_registry(split, linked), linked)
  expect_error(update_registry(rows, linked), "2/SX Touring")
  expect_error(update_registry(split, mutate(linked, successors = "OVS-000009")))
  expect_error(update_registry(bind_rows(rows, rows[1, ]), registry))
})

test_that("the dictionary describes every column in both tables", {
  dictionary <- readr::read_csv("data-raw/dictionary.csv", show_col_types = FALSE)
  type <- function(data) unname(vapply(data, function(x) class(x)[1], character(1)))
  tables <- list(vehicles = saved, trims = public)
  for (table in names(tables)) {
    rows <- dictionary[dictionary$table == table, ]
    expect_equal(rows$variable, names(tables[[table]]), label = table)
    expect_equal(rows$type, type(tables[[table]]), label = table)
  }
  expect_false(anyNA(dictionary[c("description", "source")]))
})

test_that("the package holds the built tables and documents every column", {
  # A new build must be followed by data-raw/package-data.R.
  tables <- list(vehicles = saved, trims = public)
  dictionary <- readr::read_csv("data-raw/dictionary.csv", show_col_types = FALSE)
  help <- readLines("R/data.R")
  for (table in names(tables)) {
    packaged <- new.env()
    load(paste0("data/", table, ".rda"), packaged)
    expect_equal(packaged[[table]], as.data.frame(tables[[table]]), ignore_attr = TRUE, label = table)
    rows <- dictionary[dictionary$table == table, ]
    documented <- paste0("#' `", rows$variable, "` | ", dplyr::coalesce(rows$unit, ""), " | ",
                         rows$description, " | ", rows$source)
    expect_true(all(documented %in% help), label = table)
  }
})

test_that("repeated names gain the detail that differs and true copies merge", {
  rows <- tibble(
    id = 1L, key = c("xl", "xl", "xl", "lt", "lt", "s", "s"), trim = c("XL", "XL", "XL", "LT", "LT", "S", "S"),
    msrp = c(1, 2, 3, 4, 4, 5, 6), source_id = letters[1:7],
    eligible = TRUE, shared = c(TRUE, rep(FALSE, 6)),
    horsepower = c(1, 1, 1, 200, 210, 1, 1), curb_weight_lbs = 1, model = "F-150",
    body_style = "Truck", num_doors = c(2L, 4L, 4L, 4L, 4L, 4L, 4L),
    wheelbase_in = c(126, 145, 157.1, 145, 145, NA, 145), rear_legroom_in = NA_real_
  )
  found <- label_repeats(rows)
  expect_equal(found$trim, c("XL, 2-door", "XL, 4-door, 145-in. wheelbase",
                             "XL, 4-door, 157.1-in. wheelbase", "LT", "S", "S"))
  expect_equal(found$shared, c(TRUE, rep(FALSE, 5)))
  # The copies disagree on horsepower, so it stays missing.
  expect_equal(found$horsepower[4], NA_real_)
  # Rear legroom tells the cabs apart unless Car and Driver names them.
  cabs <- rows[2:3, ] |> mutate(wheelbase_in = 145, rear_legroom_in = c(33.3, 43.5))
  expect_equal(label_repeats(cabs)$trim, c("XL, 33.3-in. rear legroom", "XL, 43.5-in. rear legroom"))
  expect_equal(label_repeats(cabs, named = 1L)$trim, c("XL", "XL"))
  mustang <- filter(public, id == 9754)
  expect_equal(mustang$trim, c("LX, Coupe", "LX, Hatchback", "LX, Convertible"))
  expect_equal(mustang$msrp_usd, c(13926, 13926, 20293))
})

test_that("EPA's name and single price give a trim only when the make uses that name", {
  listed <- saved[1:6, ] |>
    mutate(id = 1:6, year = c(2024L, 2024L, 2024L, 2011L, 2024L, 2024L), make = "Example",
           baseModel = "One", msrp_source = c(rep("epa_listing", 5), "carsheet"), msrp_usd = 30000,
           model = c("One LE AWD Sedan", "Sport One GT Coupe", "One (3-mode)", "One LE", "One Hybrid", "One LE"))
  cars <- tibble(make = "EXAMPLE", trim = c("Le", "Sport GT", "Hybrid"))
  found <- listed_trims(listed, cars, cars[0, ])
  expect_equal(found$id, 1:2)
  expect_equal(found$trim, c("Le", "Sport GT"))
  expect_equal(filter(public, id == 48163)[c("trim", "msrp_usd", "sources")],
               tibble(trim = "330i", msrp_usd = 45500, sources = "epa_listing"))
  # These rows never add to another source's trims.
  expect_false(any(str_detect(public$sources, "epa_listing\\||\\|epa_listing")))
})
