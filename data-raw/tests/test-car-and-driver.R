source("data-raw/code/car-and-driver.R")

saved <- arrow::read_parquet("data-raw/output/vehicles.parquet")
public <- arrow::read_parquet("data-raw/output/trims.parquet")

# Three trims of one model, each 900 above CarSheet, and one odd gap.
pages <- tibble(
  url = letters[1:4], year = 2015L, make = "Example", model = c("One", "One", "One", "Two"),
  style = str_c("Example ", model), trim = c("One LE", "One SE", "One XSE", "Two LE"),
  price = c(20900, 22900, 25900, 30700), drive = "Front Wheel Drive",
  transmission = "Automatic w/OD", engine = "Gas I4", liters = 2, horsepower = 1:4,
  curb_weight_lbs = 3000, city_mpg = 25, highway_mpg = 35, combined_mpg = 29
)
sheet <- tibble(
  year = 2015L, make = "EXAMPLE", model = pages$model, trim = c("LE", "SE", "XSE", "LE"),
  horsepower = 1:4, city_fuel_economy_mpg = 25, highway_fuel_economy_mpg = 35,
  msrp = c(20000, 22000, 25000, 30000)
)
cars <- tibble(
  id = 1:3, year = 2015L, make = "Example", model = c("One", "One", "Two Coupe"),
  baseModel = c("One", "One", "Two"), powertrain = "gasoline", drivetrain = "FWD",
  trany = c("Automatic 6-spd", "Automatic (S6)", "Automatic 6-spd"), displ = 2,
  city08 = 25, highway08 = 35, comb08 = 29, cylinders = 4,
  epa_listing_min_usd = NA_real_, epa_listing_max_usd = NA_real_, UCity = 0, UHighway = 0
)
aliases <- read_aliases()[0, ]

test_that("a fee needs three prices or another model with the same fee", {
  none <- tibble(id = integer(), url = character())
  found <- delivery_fees(pages, sheet, none, cars)
  expect_equal(found$name, "one")
  expect_equal(found$fee, 900)
  twin <- mutate(pages, price = c(20900, 22900, 25900, 30900))
  expect_equal(sort(delivery_fees(twin, sheet, none, cars)$name), c("one", "two"))
  # EPA's listing also confirms a fee, except in 2011.
  links <- tibble(id = 3L, url = "d")
  priced <- mutate(cars, epa_listing_min_usd = c(NA, NA, 29800), epa_listing_max_usd = 29800)
  expect_equal(sort(delivery_fees(pages, sheet[1:3, ], links, priced)$name), c("one", "two"))
  expect_equal(delivery_fees(pages, sheet[1:3, ], links, mutate(priced, year = 2011L))$name, "one")
})

test_that("a price without a confirmed fee is kept and flagged", {
  fees <- tibble(year = 2015L, brand = "example", name = "one", fee = 900)
  rows <- tibble(year = 2015L, brand = "example", name = c("one", "two"), price = c(20900, 30700))
  found <- remove_delivery(rows, fees)
  expect_equal(found$msrp, c(20000, 30700))
  expect_equal(found$msrp_includes_delivery, c(FALSE, TRUE))
  # Models that agree lend their fee to the rest of the make.
  fees <- bind_rows(fees, mutate(fees, name = "three"))
  expect_equal(remove_delivery(rows, fees)$msrp, c(20000, 29800))
})

test_that("trims link by model, engine, drive, gearbox and ratings", {
  found <- match_car_and_driver(cars, pages, sheet, aliases)
  expect_equal(count(found, id)$n, c(3, 3, 1))
  expect_equal(distinct(found, url, shared)$shared, c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(nrow(match_car_and_driver(mutate(cars, displ = 3), pages, sheet, aliases)), 0)
  expect_equal(nrow(match_car_and_driver(mutate(cars, drivetrain = "4WD"), pages, sheet, aliases)), 0)
  expect_equal(nrow(match_car_and_driver(mutate(cars, trany = "Manual 6-spd"), pages, sheet, aliases)), 0)
  # A convertible trim does not fit a coupe.
  open <- mutate(pages, trim = str_replace(trim, "Two", "Two Convertible"))
  expect_false(3 %in% match_car_and_driver(cars, open, sheet, aliases)$id)
})

test_that("labels drop the model and drive but keep what separates repeats", {
  labels <- c("Avalon Hybrid 4dr Sdn Limited (Natl)", "Wrangler 4WD Backcountry *Ltd Avail*",
              "Civic FWD", "Yukon Denali Denali")
  found <- cad_label(labels, c("avalon", "wrangler", "civic", "yukon"))
  expect_equal(found$short, c("Hybrid Limited", "Backcountry", "Base", "Denali"))
  expect_equal(found$full[1], "Hybrid 4-door Sedan Limited")
})

test_that("Car and Driver only fills vehicles without another price", {
  cad <- filter(saved, msrp_source == "car_and_driver")
  expect_true(all(is.na(cad$manufacturer_min_usd) & is.na(cad$carsheet_msrp_min_usd) &
                    is.na(cad$epa_listing_min_usd) & is.na(cad$evcompare_msrp_min_usd)))
  expect_equal(cad$msrp_min_usd, cad$car_and_driver_min_usd)
  rows <- filter(public, str_detect(sources, "car_and_driver")) |>
    inner_join(select(saved, id, year, low = epa_listing_min_usd, high = epa_listing_max_usd), join_by(id)) |>
    filter(year != 2011, sources == "car_and_driver", !is.na(low))
  expect_true(all(rows$msrp_usd >= 0.9 * rows$low & rows$msrp_usd <= 1.1 * rows$high))
})

test_that("the delivery flag covers every price and marks EPA's 2011 listings", {
  expect_equal(is.na(saved$msrp_includes_delivery),
               is.na(saved$msrp_min_usd) & is.na(saved$listed_msrp_usd))
  epa <- filter(saved, msrp_source == "epa_listing", msrp_includes_delivery)
  expect_equal(unique(epa$year), 2011)
  expect_gt(nrow(epa), 100)
  # Lucid's only EV Compare price adds the delivery fee.
  expect_true(filter(saved, id == 48371)$msrp_includes_delivery)
})
