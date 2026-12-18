# 25. Plot folders by topic and method

- Status: accepted
- Date: 2026-12-07
- Code: all `R/plot_*.R` and `R/site_*.R`, `R/papa.R`, `R/strata_scorecard.R`, `save_plot()` in `R/functions.R`,
  `fixed_legend()` in `R/strata_export.R`

## Context

With the site analyses, models and strata the project writes many figures.
All in one folder `plots/`, related figures were hard to find, and the order
of the analysis was not visible.

## Decision

The figures go to numbered subfolders of `plots/` in the order of the
analysis, from the crops to the strata and the site selection:

| Folder | Content |
|---|---|
| `01_crop_maps` | maps of the top crops; `top_crops_cumulative.png`: cumulative share of the arable area by crop type class |
| `02_crop_change` | change between the periods |
| `03_specialty_regions` | specialty crop regions |
| `04_field_sizes` | field sizes |
| `05_site_data` | the site layers |
| `06_site_profiles` | site profiles of the crops, rank grid, niches, shapes, property groups |
| `07_site_maps` | site regions, residuals, bivariate maps |
| `08_site_models` | GAM and random-forest models |
| `09_strata` | strata, their choice of k, structure, comparisons, sensitivity, pesticide load |
| `10_site_selection` | strata of the chosen scenario merged until each has a consensus core, candidate sites (ADR 31) |

`save_plot()` creates the folders. The file names stay as they were,
except in `09_strata`, where many figures show the same for different
scenarios: there a name is made of parts separated by `_`, with `-` only
within a part, the kind of figure first and then the scenario (its
features, e.g. `top-crops`; since ADR 28 the number of strata comes from
the data and the periods are sensitivity variants, so neither is part of
the name), so the figures of one kind sort together:
`strata-map_`, `strata-k_`, `strata-stability_`, `strata-structure_<scenario>.png`,
`compare-scenarios_<a>_vs_<b>.png`, `compare-bkr_<scenario>.png`, `compare-cepi_<scenario>.png`,
`sensitivity_<base scenario>.png`, `strata-consensus_<base scenario>.png`,
`pesticide-intensity.png`, `strata-scorecard.png`; the same in
`10_site_selection`: `selection-merges_<scenario>.png`,
`selection-strata_<scenario>.png`, `selection-profiles_<scenario>.png`,
`selection-representativeness_<scenario>.png`, `selection-core-min_<scenario>.png`,
`selection-candidates_<scenario>.png`, `selection-merges-sankey_<scenario>.png`.

The labels of the figures use the same terms throughout:

| Term | Meaning |
|---|---|
| sample point | one of the random arable 10 m DLR pixels of the site sample (never a bare "point" or "unit") |
| 500 m cell | a cell of the crop statistics grid (ADR 3) |
| hexagon (25 / 100 / 400 km²) | a cell of the map aggregations and strata, always with its size where it is not given in the subtitle |
| crop type class | a class of the DLR legend |
| stratum | a group of hexagons of the strata (ADR 24) |

## Consequences

- Figures of an earlier run in the flat `plots/` folder are no longer
  targets; they can be removed (`tar_prune()` does not delete them).
- A new topic gets the next number.
- Maps compared side by side (strata of the scenarios, site regions of
  several k; e.g. in the Quarto report) have a fixed size and position: the
  legend is a plot of its own with room for 12 strata or regions, and the
  map and the charts beside it are fixed cells, so neither the number of
  strata nor the length of the labels on the right moves the map. Checked
  in pixels on the six strata scenarios and the regions with k = 6 and 10.
