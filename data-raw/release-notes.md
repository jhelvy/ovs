Nearly doubles the trims, from 26,787 to 50,886, and prices 1,046 more vehicles.

- `trims` now covers 23,386 vehicles, up from 14,081. No existing trim changed. The new ones come from
  CarSheet trims that we could not match before, [EPA listings](https://jhelvy.github.io/ovs/vignettes/sources.html#archived-epa-listings)
  that name one version, and [Car and Driver](https://github.com/jhelvy/car-and-driver) for 2007 to 2023.
- **New column `shared` in `trims`.** A trim that fits several EPA IDs is now listed under each one and
  marked `TRUE`. Filter or use `distinct()` before counting retail trims.
- **New column `msrp_includes_delivery` in both tables.** It marks prices that may include the delivery
  fee, which is not part of MSRP: 2,304 trims and 257 vehicles. Of those vehicles, 153 are EPA prices
  from 2011 that earlier releases did not flag.
- 29,961 vehicles have a price, up from 28,915.
- A trim name that repeats within a vehicle now says what differs, such as "LX, Coupe".
- **1,018 price intervals changed.** 714 are narrower, because a trim that EPA names, such as the
  SL65 AMG, no longer counts toward its siblings. The other 304 now use CarSheet's trim prices in place
  of EPA's interval for the whole model.
- `vehicles` also gains `car_and_driver_min_usd` and `car_and_driver_max_usd`. `carsheet_match` and
  `match_method` have a new value, `alias`. `msrp_source` can be `car_and_driver`, and `sources` in the
  trims can include `epa_listing` and `car_and_driver`.

The data are under [CC BY 4.0](https://jhelvy.github.io/ovs/vignettes/license.html).
