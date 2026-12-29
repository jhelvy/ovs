# Keep the fields we use from the Car and Driver data. Run from the repository
# root with a copy of data.parquet from https://github.com/jhelvy/car-and-driver:
#
#   Rscript data-raw/code/read-car-and-driver.R path/to/data.parquet
library(dplyr)
library(stringr)

raw <- arrow::read_parquet(commandArgs(trailingOnly = TRUE)[1])
number <- function(x) as.numeric(str_extract(str_remove_all(x, ","), "[0-9]+(?:\\.[0-9]+)?"))
mpg <- str_split_fixed(raw$EPA.Fuel.Economy..combined.city.highway..mpg., " / ", 3)
trims <- raw |>
  transmute(
    url = full_url, year = as.integer(Year), make = Make, model = Model, style = Style, trim = Trim,
    price = number(MSRP), drive = Drivetrain, transmission = Transmission.Description,
    engine = Engine.Type.and.Required.Fuel, liters = number(Displacement..liters.cubic.inches.),
    horsepower = number(Maximum.Horsepower...RPM), curb_weight_lbs = number(Base.Curb.Weight..pounds.),
    city_mpg = number(mpg[, 2]), highway_mpg = number(mpg[, 3]), combined_mpg = number(mpg[, 1])
  ) |>
  filter(price > 0) |>
  distinct(url, .keep_all = TRUE)
arrow::write_parquet(trims, "data-raw/car-and-driver.parquet", compression = "zstd")
message("Saved ", nrow(trims), " of ", nrow(raw), " trims")
