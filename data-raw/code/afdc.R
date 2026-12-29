library(dplyr)
library(stringr)

# DOE's yearly guides are PDF tables. pdf_data() gives the position of every
# word. A word belongs to the last heading at or left of it, and a row starts at
# its powertrain, such as EV.
guide_rows <- function(words, year, page) {
  heading <- filter(words, text == "Propulsion")
  if (nrow(heading) == 0) return(NULL)
  top <- filter(words, abs(y - heading$y[1]) <= 3) |> arrange(x)
  left <- function(word) top$x[top$text == word][1]
  columns <- c(
    fuel = left("Fuel/Powertrain"), make = left("Make"), model = left("Model"), type = left("Vehicle"),
    motor = left("Propulsion"), drive = left("Drivetrain"), mpge = left("Fuel"), miles = left("All-"),
    rate = left("Charging"), kwh = left("Battery"), seats = left("Seats"), msrp = left("Base")
  )
  if (anyNA(columns)) return(NULL)
  footer <- filter(words, text == "Downloaded")$y
  body <- filter(words, y > heading$y[1], !y %in% unlist(lapply(footer, \(y) y + -3:3)))
  starts <- sort(filter(body, text == "EV", abs(x - columns[["fuel"]]) <= 3)$y)
  body |>
    mutate(row = findInterval(y + 4, starts), column = findInterval(x + 2, columns)) |>
    filter(row > 0, column > 0) |>
    arrange(row, column, y, x) |>
    summarise(value = str_c(text, collapse = " "), .by = c(row, column)) |>
    mutate(column = names(columns)[column]) |>
    tidyr::pivot_wider(names_from = column, values_from = value) |>
    transmute(year = year, page = page, make, model, drive, mpge, miles, kwh)
}

# A guide row can cover several EPA records, such as one per wheel size, and
# then gives the lowest and highest rating.
match_guide <- function(rows, vehicles) {
  bound <- function(x, side) as.numeric(str_extract(str_remove_all(x, " "), side))
  drives <- function(x) if_else(str_detect(x, "AWD|4WD"), "AWD", x)
  rows |>
    mutate(row = row_number(), brand = name_key(make), label = name_key(model), drive = drives(drive),
           across(c(mpge, miles), list(low = \(x) bound(x, "^\\d+"), high = \(x) bound(x, "\\d+$"))),
           kwh = as.numeric(str_extract(kwh, "^\\d+(\\.\\d+)?"))) |>
    filter(kwh > 0) |>
    select(row, page, year, brand, label, drive, mpge_low:miles_high, kwh) |>
    inner_join(
      vehicles |>
        filter(powertrain == "bev") |>
        transmute(id, year, make, model, brand = name_key(make), drive = drives(drive_key(.data$drive)),
                  base = name_key(baseModel), comb08, range),
      join_by(year, brand, drive, mpge_low <= comb08, mpge_high >= comb08,
              miles_low <= range, miles_high >= range),
      relationship = "many-to-many"
    ) |>
    filter(str_detect(label, fixed(base)))
}

# Some rows give the battery of another version or an impossible size. EPA's
# range and MPGe imply the energy drawn from the wall for a full charge.
# Charging loses some of it, so accept only 80-100% of that energy.
guide_batteries <- function(matches) {
  matches |>
    filter(n_distinct(kwh) == 1L, between(kwh / (range * 33.7 / comb08), 0.8, 1), .by = id) |>
    distinct(id, .keep_all = TRUE) |>
    transmute(id, year, make, model, afdc_page = page, afdc_battery_kwh = kwh) |>
    arrange(id)
}
