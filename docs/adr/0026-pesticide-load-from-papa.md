# 26. Pesticide load of the strata from the JKI PAPA surveys

- Status: accepted
- Date: 2026-12-08
- Code: `R/papa.R`, `strata_features()` and `compute_site_strata()` in
  `R/site_strata.R`, `strata_names()` in `R/strata_export.R`; settings
  `papa_strata`, `papa_root`, `papa_rdata`, `papa_potatoes`, `papa_crops`,
  `papa_proxies` and the scenario setting `pesticide_weight`

## Context

The strata should also reflect where pesticides are applied, as the field
sites of a PLAP-like selection test the leaching of active substances. The
JKI PAPA surveys (Panel Pflanzenschutzmittel-Anwendungen, since 2011) record
every application of panel farms per field, but they are designed for
Germany as a whole: the published amounts are extrapolated for Germany per
crop, year and active substance, with no regional or community level. The
data are confidential. Available: an R data file for winter wheat, winter
barley, maize, sugar beet, rapeseed, apples, wine and hops, and for potatoes
one table per pesticide group and year (2011–2019).

## Decision

- Intensity per crop and pesticide group (herbicides, fungicides,
  insecticides with acaricides and molluscicides, growth regulators):
  the amount applied in Germany (`Schaetzwert`, taken as kg of active
  substance per year; the magnitudes fit kg: sulphur in apples about 15
  kg/ha) divided by the crop's area in the DLR maps of the same year,
  averaged over the years in both. Pheromones are left out: their mass says
  nothing about the chemical pressure. Misspelled group names of the files
  are mapped by their start (`papa_group()`).
- Crops without PAPA data take the intensity of a similar crop
  (`papa_proxies`): rye, other winter cereals, spring barley and oat as
  winter barley, spring wheat as winter wheat, sunflowers as rapeseed,
  vegetables as potatoes. Forage and legumes get none.
- Load of a hexagon: per group the sum over all crops of the crop share
  (crop years / arable years) times the crop's intensity, in kg per hectare
  of arable land and year. It is computed for every scenario (written with
  the hexagons and per stratum in `strata_pesticides.parquet`) but enters the
  clustering only with a `pesticide_weight`: the loads standardised per
  group, scaled as a block like the site and crop blocks; the site
  properties get 1 − crop weight − pesticide weight.
- Scenario `top-crops-pesticides_all-years_k08`: site properties 50 %, crop mix 25 %,
  pesticide load 25 % of the weight; compared with `top-crops_all-years_k08`.
- The data stay on the share: `papa_root` is set in
  `definitions.local.yml`, the scenarios run only with `papa_strata: true`
  (else they are dropped, with their comparisons), and only the intensity
  per crop (`results/pesticides/pesticide_intensity.csv`) and the loads of
  the strata are written.
- Plots: `plots/09_strata/pesticide-intensity.png` (intensity per crop and
  group, load maps per group); in the strata plots the load ratio per group
  below the crops, and in the stratum names the group farthest from the
  national load.

## Consequences

- The intensity is national per crop: the load maps show where the sprayed
  crops are grown, not how farms in a region spray differently (e.g. more
  fungicides in wet regions). A pesticide scenario therefore differs from
  the crop-mix scenarios mainly by weighting the crops by their pressure.
- Amounts are mass, not the treatment index: substances with high rates
  (e.g. sulphur, mancozeb) dominate; per group they weigh equally.
- The proxies, and the DLR areas as the denominator (PAPA extrapolates with
  the official areas), are approximations; potatoes cover 2017–2019 only.
- Tested with dummy files of the same structure; the real values were not
  seen while developing.
