# 20. Overview of the site profiles: importance ranking and site regions

- Status: accepted
- Date: 2026-12-01
- Code: `R/site_overview.R`, `R/plot_site_overview.R`, `R/plot_property_groups.R`,
  `R/site_residuals.R`, `R/site_bivariate.R`

## Context

With about 40 site properties, the profiles of ADR 19 (shift heat map,
decile plots per group, one plot per category) show every crop × property
equally; the properties that matter most for a crop do not stand out, and
many properties are strongly correlated (temperature, degree days, hot
days). The findings also need maps.

## Decision

- Importance of a property for a crop: the total variation distance
  between its distribution where the crop grows and on all arable land
  (weights as in ADR 19): half the sum of |crop share − arable share| over
  the classes, the share of the crop's area that would have to move to be
  distributed like all arable land. Numeric properties in the ten decile
  classes, categorical ones in their classes (< 0.5 % of the arable land as
  one class); one scale for both, sensitive to any difference, not only of
  the median. As each crop is part of the arable land the distance stays
  well below 1; its size reads as a share. (A first version used the
  Hellinger distance, which ranks almost the same but has no plain
  meaning.)
- Redundancy: numeric properties correlated by |Spearman r| ≥
  `site_redundancy_r` (0.8) form a group (complete linkage); per crop only
  the most distinctive property of a group is ranked. The groups as trees
  (`plots/06_site_profiles/site_property_groups.png`, `R/plot_property_groups.R`):
  left the overview groups, right the stricter groups of the model
  predictors (ADR 22), the property that stands for each group in bold.
- Rank grid (`plots/06_site_profiles/site_rank_grid.png`): crops × ranks 1 to `site_rank_n`
  (8), each cell the property with direction (↑/↓ or the most
  over-represented class), its importance, coloured by theme (soil, terrain,
  climate, hydrology), darker = more important.
- Site niches (`plots/06_site_profiles/site_niches.png`): the shift heat map with crops and
  properties ordered by hierarchical clustering (Ward), with dendrograms.
- Site regions (`plots/07_site_maps/site_regions_k<k>.png`, one map per k): k-means of the sample points on
  one environmental property per group (the most distinctive on average,
  values at ≥ 90 % of the points; non-site drivers excluded), as normal
  scores of their ranks. The numbers of regions `site_regions_k` (6 and 10) are a
  choice of resolution: for k = 4–15 (`site_regions_k_range`) the mean
  silhouette width and the share of explained variance are shown
  (`plots/07_site_maps/site_regions_k_choice.png`); "auto" takes the k with the largest
  silhouette. On a continuum of site conditions without natural groups the
  silhouette falls with k, so "auto" would always take the smallest k. The
  regions are not the soil-climate regions of the JKI (Roßberg et al. 2007);
  a comparison needs their map. The heat map shows the properties with
  ≥ 10 % of their variance between the regions (η²), not a fixed number.
- Residual maps (`plots/07_site_maps/site_residuals.png`): fine site types (k-means,
  `site_types_k`, 100) on the same scores; the expected crop years of a
  point are its arable years times the crop's share in its site type over
  all of Germany. Per hexagon (`site_residual_hex_km2`, 100 km²) observed /
  expected crop share for the `site_map_crops` (8) largest crops, and per
  crop the weighted R² of the hexagon shares explained by the site types.
  Where a crop is grown much more than its sites suggest, other drivers
  (processing plants, biogas, farm structure) are likely; this leads to the
  non-site drivers and the models.

- Bivariate maps (`plots/07_site_maps/site_bivariate.png`): per crop its rank-1 numeric
  property, oriented to the direction the crop prefers, and the crop
  share, per hexagon in thirds of the arable land, in a 3 × 3 colour scheme
  (Stevens): crop and preferred site coincide, crop without preferred site
  (other drivers), preferred site without the crop.

## Consequences

- The ranking is descriptive: an important property may stand in for a
  correlated one in another group, or for a regional factor (see ADR 19).
  Model-based importance (step 4) can replace the score in the same chart.
- The distance grows somewhat with the number of classes, so
  categorical properties with many classes may rank slightly higher than
  numeric ones with ten.
- The expected shares use only the site properties in the scores; a
  residual may also come from a site property not included (e.g. tile
  drainage). With many site types each type has fewer points, and its crop
  shares become noisier; 100 types keep about 10,000 points each.
- Site regions depend on the chosen properties and k; they are a summary
  of the site conditions, not an official classification (compare the
  soil-climate regions of the JKI, Roßberg et al. 2007).
