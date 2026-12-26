Explains 13 price conflicts and corrects one price.

- The 2023 Mercedes-Benz S 580e 4MATIC (47279) is now $122,550 instead of
  $120,500. This is the price before delivery that
  [Mercedes announced](https://media.mbusa.com/news/mercedes-benz-usa-announces-pricing-for-the-all-new-s-class-plug-in-hybrid)
  in February 2023. `trims.parquet` has the same correction. The sources still
  disagree on this car, so `msrp_conflict` stays `TRUE`.
- `msrp_conflict` is now `FALSE` for 13 more plug-ins. For 12, the sources list
  prices from different dates or model years. For the other, they differ on an
  option's price. The
  [price review](https://github.com/jhelvy/ovs/blob/main/data-raw/price-review.csv)
  gives the evidence for each. The other 17 conflicts stay flagged.
- No other price or range changed. Both tables have the same rows and columns.

The EPA records are still from August 13, 2025. The data are under
[CC BY 4.0](https://jhelvy.github.io/ovs/vignettes/license.html).
