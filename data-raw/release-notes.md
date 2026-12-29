Updates the EPA records to November 20, 2026 and adds model year 2027.

- `vehicles` gains 2,074 vehicles, including 646 plug-ins, for a total of 50,744. EPA
  dropped one ID, the 2025 Porsche 911 Carrera GTS Cabriolet (49036), so it is gone here too.
- 744 more vehicles have a price, 98 of them already in the last release. The prices come from
  [archived EPA listings](https://jhelvy.github.io/ovs/vignettes/sources.html#archived-epa-listings),
  carmakers' announcements, EV Compare and DriveClean. In total, 28,915 vehicles have one.
- `trims` gains 218 trims, for a total of 26,787. Existing trim IDs did not change.
- `afdc_battery_kwh` now covers 486 vehicles, up from 68, using DOE's 2023 to 2025 guides.
- `msrp_conflict` is now `TRUE` for 13 vehicles from the last release, because new EPA listings
  disagree with the price they had. The prices stayed the same.
- No existing price or electric range changed. Both tables have the same columns.

Recent years are still thin. 47% of 2026 vehicles and 10% of 2027 vehicles have a price.

The data are under [CC BY 4.0](https://jhelvy.github.io/ovs/vignettes/license.html).
