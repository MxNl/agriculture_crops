# 20. Overview of the site profiles: importance ranking and site regions

- Status: accepted
- Date: 2026-12-01
- Code: `R/site_overview.R`, `R/plot_site_overview.R`

## Context

With about 40 site properties, the profiles of ADR 19 (shift heat map,
decile plots per group, one plot per category) show every crop × property
equally; the properties that matter most for a crop do not stand out, and
many properties are strongly correlated (temperature, degree days, hot
days). The findings also need maps.

## Decision

- Importance of a property for a crop: the Hellinger distance between its
  distribution where the crop grows and on all arable land (weights as in
  ADR 19), numeric properties in the ten decile classes, categorical ones in
  their classes (< 0.5 % of the arable land as one class). 0 = same
  distribution, 1 = no overlap; one scale for numeric and categorical
  properties, and sensitive to any difference, not only of the median.
- Redundancy: numeric properties correlated by |Spearman r| ≥
  `site_redundancy_r` (0.8) form a group (complete linkage); per crop only
  the most distinctive property of a group is ranked.
- Rank grid (`plots/site_rank_grid.png`): crops × ranks 1 to `site_rank_n`
  (8), each cell the property with direction (↑/↓ or the most
  over-represented class), its importance, coloured by theme (soil, terrain,
  climate, hydrology), darker = more important.
- Site niches (`plots/site_niches.png`): the shift heat map with crops and
  properties ordered by hierarchical clustering (Ward), with dendrograms.
- Site regions (`plots/site_regions.png`): k-means (`site_regions_k`, 8) of
  the sample points on one property per group (the most distinctive on
  average, values at ≥ 90 % of the points), as normal scores of their ranks;
  a map of the most frequent region per 2 km cell, the regions' mean scores
  and the selection ratio of each crop per region.

## Consequences

- The ranking is descriptive: an important property may stand in for a
  correlated one in another group, or for a regional factor (see ADR 19).
  Model-based importance (step 4) can replace the score in the same chart.
- The Hellinger distance grows somewhat with the number of classes, so
  categorical properties with many classes may rank slightly higher than
  numeric ones with ten.
- Site regions depend on the chosen properties and k; they are a summary
  of the site conditions, not an official classification (compare the
  soil-climate regions of the JKI, Roßberg et al. 2007).
