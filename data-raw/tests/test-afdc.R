source("data-raw/code/harmonize.R")
library(testthat)
source("data-raw/code/afdc.R")

headings <- tribble(
  ~x, ~y, ~text,
  10, 100, "Photo", 40, 100, "Fuel/Powertrain", 80, 100, "Make", 120, 100, "Model", 200, 100, "Vehicle",
  250, 100, "Propulsion", 300, 100, "Drivetrain", 340, 100, "Fuel", 380, 100, "All-", 420, 100, "Charging",
  460, 100, "Charging", 500, 100, "Battery", 540, 100, "Seats", 580, 100, "Base", 500, 110, "(kWh)"
)
page <- bind_rows(headings, tribble(
  ~x, ~y, ~text,
  40, 150, "EV", 80, 150, "BMW", 120, 150, "i5", 132, 150, "xDrive40", 200, 150, "Sedan", 250, 150, "125",
  300, 150, "AWD", 340, 150, "92-100", 380, 150, "248-", 380, 160, "269",
  420, 150, "11/205", 500, 150, "84.3",
  580, 150, "$70,100",
  40, 200, "EV", 80, 200, "Kia", 120, 200, "Niro", 120, 210, "Electric", 300, 200, "FWD", 340, 200, "113",
  380, 200, "253", 500, 200, "64.8", 80, 230, "Page", 200, 230, "Downloaded"
))
cars <- tibble(
  id = 1:4, year = 2025L, make = c("BMW", "BMW", "Kia", "BMW"),
  model = c("i5 xDrive40 Sedan (19 inch Wheels)", "i5 xDrive40 Sedan (21 inch Wheels)",
            "Niro Electric", "i4"),
  baseModel = c("i5", "i5", "Niro", "i4"), powertrain = "bev",
  drive = c("All-Wheel Drive", "4-Wheel or All-Wheel Drive", "Front-Wheel Drive", "All-Wheel Drive"),
  comb08 = c(100, 92, 113, 95), range = c(269, 248, 253, 250)
)

test_that("words fall into the row and column of the guide's table", {
  rows <- guide_rows(page, 2025L, 3L)
  expect_equal(rows$make, c("BMW", "Kia"))
  expect_equal(rows$model, c("i5 xDrive40", "Niro Electric"))
  expect_equal(rows$miles, c("248- 269", "253"))
  expect_equal(rows$kwh, c("84.3", "64.8"))
  expect_null(guide_rows(filter(page, text != "Propulsion"), 2025L, 3L))
  expect_null(guide_rows(filter(page, text != "Seats"), 2025L, 3L))
})

test_that("a guide row covers only vehicles with its name, drive and ratings", {
  matches <- match_guide(guide_rows(page, 2025L, 3L), cars)
  expect_equal(sort(matches$id), 1:3)
  expect_equal(nrow(match_guide(guide_rows(page, 2024L, 3L), cars)), 0)
  out <- guide_batteries(matches)
  expect_equal(out$afdc_battery_kwh, c(84.3, 84.3, 64.8))
  expect_equal(out$afdc_page, rep(3, 3))
})

test_that("an implausible or ambiguous battery is left out", {
  matches <- match_guide(guide_rows(page, 2025L, 3L), cars)
  expect_equal(guide_batteries(mutate(matches, kwh = if_else(id == 3L, 110, kwh)))$id, 1:2)
  expect_equal(guide_batteries(mutate(matches, kwh = if_else(id == 3L, 40, kwh)))$id, 1:2)
  twice <- bind_rows(matches, mutate(filter(matches, id == 1L), kwh = 85))
  expect_equal(guide_batteries(twice)$id, 2:3)
})

test_that("saved battery sizes fit the energy in EPA's test", {
  out <- arrow::read_parquet("data-raw/output/vehicles.parquet") |>
    filter(powertrain == "bev", !is.na(afdc_battery_kwh)) |>
    mutate(share = afdc_battery_kwh / (range * 33.7 / comb08))
  expect_gt(nrow(out), 400)
  expect_true(all(between(out$share, 0.8, 1)))
  # The 2025 LEAF comes in two sizes, listed in separate rows.
  expect_equal(filter(out, id == 48400)$afdc_battery_kwh, 40.3)
  # The guide lists the 2023 iX xDrive50 at 76 kWh and the Taycan's small pack at 109 kWh.
  expect_false(any(c(45996:45998, 46025) %in% out$id))
})
