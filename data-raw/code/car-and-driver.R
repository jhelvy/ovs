library(dplyr)
library(stringr)

# Car and Driver's prices include delivery. The fee is the usual gap to prices
# without it for one model and year. Compare CarSheet's trims with the same
# horsepower and ratings, and both ends of the EPA listings of linked vehicles.
delivery_fees <- function(cad, cars, links, vehicles) {
  listings <- vehicles |>
    filter(year != 2011, !is.na(epa_listing_min_usd)) |>
    select(id, low = epa_listing_min_usd, high = epa_listing_max_usd) |>
    tidyr::pivot_longer(-id, values_to = "msrp", names_to = NULL) |>
    inner_join(select(links, id, url), join_by(id), relationship = "many-to-many") |>
    inner_join(cad, join_by(url)) |>
    transmute(year, brand = name_key(make), name = name_key(model), case = as.character(msrp),
              fee = price - msrp)
  gaps <- cad |>
    transmute(case = url, year, brand = name_key(make), name = name_key(model), horsepower,
              city = city_mpg, highway = highway_mpg, price) |>
    inner_join(
      transmute(cars, year, brand = name_key(make), name = name_key(model), horsepower,
                city = city_fuel_economy_mpg, highway = highway_fuel_economy_mpg, msrp),
      join_by(year, brand, name, horsepower, city, highway),
      relationship = "many-to-many", na_matches = "never"
    ) |>
    mutate(fee = price - msrp) |>
    bind_rows(listings) |>
    filter(fee >= 300, fee <= 2500) |>
    distinct(year, brand, name, case, fee) |>
    mutate(trims = n_distinct(case), .by = c(year, brand, name)) |>
    summarise(n = n(), share = n() / first(trims), .by = c(year, brand, name, fee)) |>
    filter(share >= 0.8, n == max(n), .by = c(year, brand, name)) |>
    filter(n() == 1, .by = c(year, brand, name))
  # Three prices confirm a fee. Fewer are enough if another model has the same fee.
  gaps |>
    mutate(confirmed = any(n >= 3), .by = c(year, brand, fee)) |>
    filter(confirmed) |>
    # A trim package can look like a fee. Real fees stay near the year's median.
    filter(fee >= 0.65 * median(fee), fee <= 1.8 * median(fee), .by = year) |>
    select(year, brand, name, fee)
}

# Use a model's own fee, or the make's when all its models that year agree.
remove_delivery <- function(rows, fees) {
  makes <- fees |>
    filter(n() >= 2, n_distinct(fee) == 1, .by = c(year, brand)) |>
    distinct(year, brand, make_fee = fee)
  rows |>
    left_join(fees, join_by(year, brand, name)) |>
    left_join(makes, join_by(year, brand)) |>
    mutate(fee = coalesce(fee, make_fee), msrp = price - coalesce(fee, 0),
           msrp_includes_delivery = is.na(fee), make_fee = NULL)
}

body_type <- function(x) {
  x <- str_to_lower(x)
  case_when(
    str_detect(x, "\\b(conv|convertible|cabriolet|roadster|rdstr|spider|spyder|soft top)\\b") ~ "open",
    str_detect(x, "\\bgran (coupe|turismo)\\b") ~ "gran",
    str_detect(x, "\\b(cpe|coupe)\\b") ~ "coupe",
    str_detect(x, "\\b(sdn|sedan)\\b") ~ "sedan",
    str_detect(x, "\\b(wgn|wagon|avant|touring|sport turismo|sportwagen)\\b") ~ "wagon"
  )
}

# Turn "Avalon Hybrid 4dr Sdn Limited (Natl)" into "Hybrid Limited". `full` keeps
# the body, doors and gearbox for names that would repeat.
cad_label <- function(label, name) {
  model <- str_c("^(M Models )?", str_replace_all(name, "(?<=.)(?=.)", "[^A-Za-z0-9]*"), "(?![A-Za-z0-9])")
  full <- label |>
    str_remove_all("\\((Natl|GS|SE)\\)|\\*[^*]*\\*") |>
    str_remove(regex(model, ignore_case = TRUE)) |>
    str_remove_all(regex(str_c("\\b(AWD|FWD|RWD|4WD|2WD|4x4|4x2|",
                               "(All|Front|Rear|2|4|Two|Four)-Wheel Drive)\\b"), ignore_case = TRUE)) |>
    str_replace_all(c("\\b([2-5])dr\\b" = "\\1-door", "\\bSdn\\b" = "Sedan", "\\bCpe\\b" = "Coupe",
                      "\\bWgn\\b" = "Wagon", "\\bRdstr\\b" = "Roadster", "\\bPrem\\b" = "Premium",
                      "\\bMT\\b" = "Manual", "\\bMan\\b" = "Manual", "\\bConv\\b" = "Convertible",
                      " ?\\(\\)" = "", "\\bAuto\\b" = "Automatic", "\\bHB\\b" = "Hatchback")) |>
    str_squish() |>
    # GM repeats some words, as in "Denali Crew Cab Short Box Denali".
    str_replace_all(c("^(\\w+) \\1\\b" = "\\1", "^(Denali|Double Cab)\\b(.*) \\1\\b" = "\\1\\2"))
  short <- full |>
    str_remove_all(regex(str_c("\\b([2-5]-door|Sedan|Coupe|Convertible|Cabriolet|Roadster|Wagon|",
                               "Hatchback|Automatic|Manual|CVT)\\b"), ignore_case = TRUE)) |>
    str_remove_all("^[- ]+|[- ]+$") |>
    str_squish()
  tibble(full = if_else(full == "", "Base", full), short = if_else(short == "", "Base", short))
}

cad_drive <- function(x) {
  x <- str_to_lower(x)
  case_when(
    str_detect(x, "front") ~ "FWD", str_detect(x, "rear") ~ "RWD",
    str_detect(x, "all|awd|four|^4") ~ "4WD"
  )
}

# Link trims to EPA IDs by model, engine size, fuel, drive, gearbox and ratings.
match_car_and_driver <- function(vehicles, cad, cars, aliases = read_aliases()) {
  keys <- vehicles |>
    filter(!powertrain %in% c("bev", "phev", "fcev", "cng", "other")) |>
    transmute(
      id, year, brand = name_key(make), epa_model = model, base = name_key(baseModel),
      name = name_key(str_remove(model, " (AWD|FWD|RWD|4WD|2WD)$")),
      drive = if_else(drivetrain %in% c("AWD", "4WD", "4WD/AWD"), "4WD", drivetrain),
      gearbox = str_extract(str_to_lower(trany), "^(automatic|manual)"),
      fuel = case_when(powertrain == "flex" ~ "gasoline", .default = powertrain),
      liters = displ, city = city08, highway = highway08, comb08, cylinders,
      badge = if_else(make %in% c("Chevrolet", "GMC", "Ram", "Dodge", "Ford"), NA,
                      str_extract(model, badge_number))
    ) |>
    left_join(named_versions(vehicles, cars), join_by(id)) |>
    mutate(version = name_key(trim), trim = NULL)
  # Pages from 2011 to 2016 have the ratings of the time.
  sticker <- keys |>
    select(-city, -highway, -comb08) |>
    inner_join(sticker_ratings(vehicles), join_by(id)) |>
    rename(city = sticker_city, highway = sticker_highway, comb08 = sticker_comb)
  names <- bind_rows(
    transmute(keys, id, name, tier = 1L), transmute(keys, id, name = base, tier = 1L),
    vehicles |>
      transmute(id, brand = name_key(make), epa_base_model = baseModel, epa_name = model) |>
      inner_join(mutate(aliases, brand = name_key(make)), join_by(brand, epa_base_model),
                 relationship = "many-to-many") |>
      filter(str_detect(epa_name, coalesce(epa_model, "."))) |>
      transmute(id, name = name_key(carsheet_model), tier = 2L)
  ) |>
    summarise(tier = min(tier), .by = c(id, name))
  rows <- cad |>
    transmute(
      url, year, brand = name_key(make), drive = cad_drive(drive),
      gearbox = if_else(str_detect(transmission, "^(HD )?Manual"), "manual", "automatic"),
      fuel = case_when(str_detect(engine, "Electric") ~ "hev", str_detect(engine, "Diesel") ~ "diesel",
                       .default = "gasoline"),
      liters = round(liters, 1), city = city_mpg, highway = highway_mpg, combined_mpg, label = trim,
      cyl = as.integer(str_extract(engine, "(?<=[A-Za-z]-?|Flat )[0-9]{1,2}(?=$|-| )")),
      model, style = str_remove(style, fixed(str_c(make, " ")))
    )
  # A page can cover several models, such as "Expedition / Expedition Max".
  row_names <- rows |>
    select(url, model, style) |>
    tidyr::pivot_longer(-url, values_to = "name", names_to = NULL) |>
    tidyr::separate_longer_delim(name, " / ") |>
    mutate(name = name_key(name)) |>
    distinct()
  rows |>
    select(-model, -style) |>
    inner_join(row_names, join_by(url), relationship = "many-to-many") |>
    inner_join(inner_join(distinct(bind_rows(keys, sticker)), rename(names, alias = name), join_by(id),
                          relationship = "many-to-many"),
               join_by(year, brand, name == alias, drive, gearbox, fuel, liters, city, highway),
               relationship = "many-to-many", na_matches = "never") |>
    filter(coalesce(comb08 == combined_mpg, TRUE), coalesce(cyl == cylinders, TRUE),
           coalesce(str_detect(label, fixed(badge)), TRUE)) |>
    filter(coalesce(str_detect(name_key(label), fixed(version)), TRUE),
           coalesce(body_type(label) == body_type(epa_model), TRUE)) |>
    filter(tier == min(tier), .by = url) |>
    # A Range Rover is not a Range Rover Sport, and a short van is not a long one.
    mutate(line = str_extract(epa_model, "(?<=^Range Rover )(Sport|Evoque|Velar)"),
           wheelbase = str_extract(epa_model, "\\b[LS]WB\\b")) |>
    filter(coalesce(str_detect(label, fixed(line)), TRUE),
           coalesce(str_extract(label, "\\b[LS]WB\\b") == wheelbase, TRUE)) |>
    # An Atlas Cross Sport is not an Atlas, and a Carrera 4S is not a Carrera.
    mutate(starts = if_else(str_starts(name_key(label), fixed(name)), nchar(name), 0L)) |>
    filter(starts == max(starts), .by = url) |>
    mutate(detail = coalesce(nchar(version), 0L)) |>
    filter(detail == max(detail), .by = url) |>
    distinct(id, url, .keep_all = TRUE) |>
    mutate(shared = n() > 1, .by = url) |>
    select(id, url, name, label, shared)
}

# One row per EPA ID and trim, with the price net of delivery when we know the fee.
car_and_driver_trims <- function(vehicles, cad, cars) {
  links <- match_car_and_driver(vehicles, cad, cars)
  prices <- cad |>
    transmute(url, year, brand = name_key(make), name = name_key(model), price, horsepower,
              curb_weight_lbs) |>
    remove_delivery(delivery_fees(cad, cars, links, vehicles)) |>
    select(-name)
  links |>
    bind_cols(cad_label(links$label, links$name)) |>
    inner_join(prices, join_by(url)) |>
    # A price far from EPA's belongs to another version. EPA's 2011 prices vary.
    left_join(select(vehicles, id, low = epa_listing_min_usd, high = epa_listing_max_usd),
              join_by(id)) |>
    filter(year == 2011 | is.na(low) | (msrp >= 0.9 * low & msrp <= 1.1 * high)) |>
    mutate(shared = n() > 1, .by = url) |>
    mutate(repeats = n_distinct(msrp) > 1, .by = c(id, short)) |>
    mutate(trim = if_else(repeats, full, short), key = name_key(trim)) |>
    summarise(
      trim = first(trim), source_id = first(url), shared = any(shared), horsepower = consensus(horsepower),
      curb_weight_lbs = consensus(curb_weight_lbs),
      .by = c(id, key, msrp, msrp_includes_delivery)
    ) |>
    filter(n() == 1, !is.na(key), .by = c(id, key))
}

# Fill vehicles that no other source prices.
add_car_and_driver <- function(vehicles, trims) {
  bounds <- trims |>
    summarise(car_and_driver_min_usd = min(msrp), car_and_driver_max_usd = max(msrp),
              cad_delivery = any(msrp_includes_delivery), .by = id)
  vehicles |>
    left_join(bounds, join_by(id), relationship = "one-to-one") |>
    mutate(
      use = is.na(msrp_source) & is.na(listed_msrp_source) & !is.na(car_and_driver_min_usd),
      msrp_source = if_else(use, "car_and_driver", msrp_source),
      msrp_min_usd = if_else(use, car_and_driver_min_usd, msrp_min_usd),
      msrp_max_usd = if_else(use, car_and_driver_max_usd, msrp_max_usd),
      msrp_usd = if_else(msrp_min_usd == msrp_max_usd, msrp_min_usd, NA_real_),
      use = NULL
    )
}

# TRUE when evidence shows that the selected price includes delivery. EPA's 2011
# listings do when both ends equal Car and Driver prices of the same make.
flag_delivery <- function(vehicles, cad, review) {
  cad <- cad |> filter(year == 2011) |> transmute(key = str_c(name_key(make), price))
  fees <- filter(review, explanation == "destination")
  vehicles |>
    left_join(select(fees, id, review_max = observed_max_usd), join_by(id),
              relationship = "one-to-one") |>
    mutate(
      brand = name_key(make),
      msrp_includes_delivery = case_when(
        is.na(coalesce(msrp_source, listed_msrp_source)) ~ NA,
        msrp_source %in% "car_and_driver" ~ cad_delivery,
        msrp_source %in% "epa_listing" & year == 2011 ~
          str_c(brand, msrp_min_usd) %in% cad$key & str_c(brand, msrp_max_usd) %in% cad$key,
        .default = coalesce(coalesce(msrp_max_usd, listed_msrp_usd) == review_max, FALSE)
      ),
      brand = NULL, review_max = NULL, cad_delivery = NULL
    )
}
