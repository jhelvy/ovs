Adds 8,326 trims and prices for 806 more vehicles.

- `trims` now has 35,113 rows for 17,951 vehicles, up from 26,787 rows for 14,081. No existing
  trim changed. The new ones come from CarSheet trims that we could not match before and from
  [EPA listings](https://jhelvy.github.io/ovs/vignettes/sources.html#archived-epa-listings) that name one
  version, such as the 2025 BMW 330i.
- A trim name that repeats within a vehicle now says what differs, such as "LX, Coupe".
- 29,721 vehicles have a price, up from 28,915.
- **1,018 price intervals changed.** 714 are narrower, because a trim that EPA names, such as the
  SL65 AMG, no longer counts toward its siblings. The other 304 now use CarSheet's trim prices in place
  of EPA's interval for the whole model.
- `carsheet_match` and `match_method` have a new value, `alias`, and `sources` in the trims has a new
  value, `epa_listing`.

Known issue: at least 156 vehicles from 2011 have an EPA price that includes the delivery fee.

The data are under [CC BY 4.0](https://jhelvy.github.io/ovs/vignettes/license.html).
