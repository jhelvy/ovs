Doubles the trims, from 26,787 to 58,084, and prices 1,621 more vehicles.

- `trims` now covers 26,266 vehicles, up from 14,081. The new ones come from
  CarSheet trims that we could not match before, [EPA listings](https://jhelvy.github.io/ovs/vignettes/sources.html#archived-epa-listings)
  that name one version, and [Car and Driver](https://github.com/jhelvy/car-and-driver) for 2007 to 2023.
- **More 2025 and 2026 trims.** Price lists from Honda, Mazda, Nissan and Subaru add 292 trims on 117 vehicles.
- **2011 to 2016 match much better.** EPA has since restated the MPG ratings of those years. We now
  match on the [window sticker's ratings](https://github.com/jhelvy/ovs/blob/main/data-raw/matching.md#window-sticker-ratings-for-2011-to-2016).
- **Three trims moved.** The 2012 and 2013 S65 AMG and the 2016 Cayenne Turbo S were under the wrong
  vehicle. `OVS-010962`, `OVS-011565` and `OVS-013306` are retired. No other published trim changed.
- **New column `shared` in `trims`.** A trim that fits several EPA IDs is now listed under each one and
  marked `TRUE`. Filter or use `distinct()` before counting retail trims.
- **New column `msrp_includes_delivery` in both tables.** It marks prices that may include the delivery
  fee, which is not part of MSRP: 1,381 trims and 219 vehicles. Of those vehicles, 120 are EPA prices
  from 2011 that earlier releases did not flag.
- **New column `source_id` in `trims`.** It gives the CarSheet or EV Compare ID, or the page URL, behind
  each trim's name and price. See [how to use it](https://jhelvy.github.io/ovs/vignettes/get-started.html#trace-a-trim-to-its-source).
- 30,536 vehicles have a price, up from 28,915.
- A trim name that repeats within a vehicle now says what differs, such as "LX, Coupe".
- **1,938 price intervals changed.** 1,216 are narrower, because trims of other versions no longer
  count. Another 609 now use CarSheet's trim prices in place of EPA's interval for the whole model,
  and 45 use a carmaker's.
- `vehicles` also gains `car_and_driver_min_usd` and `car_and_driver_max_usd`. `carsheet_match` and
  `match_method` have two new values, `alias` and `fuel_label`. `msrp_source` can be `car_and_driver`, and
  `sources` in the trims can include `epa_listing` and `car_and_driver`.

The data are under [CC BY 4.0](https://jhelvy.github.io/ovs/vignettes/license.html).
