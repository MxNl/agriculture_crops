# agriculture_crops

Crop maps, field sizes, site profiles, models of the crop locations and
strata of the German arable land for a PLAP-like selection of field sites.
The pipeline is a [targets](https://docs.ropensci.org/targets/) pipeline
(`_targets.R`); its settings are in `definitions.yml`, local paths in
`definitions.local.yml` (not in git).

```r
targets::tar_make()
```

The methods are documented as architecture decision records in
[`docs/adr/`](docs/adr/README.md), the pipeline diagrams in
[`docs/diagrams/`](docs/diagrams/README.md).

## Outputs

- `plots/`: the figures, in numbered folders by topic (ADR 25), from
  `01_crop_maps` to `10_site_selection`
- `results/`: tables and rasters of the analyses, e.g. the arable crop
  type classes ranked by their mean area with their cumulative share of the
  arable area (`results/top_crops_cumulative.csv`, plot
  `plots/01_crop_maps/top_crops_cumulative.png`: why the site models and
  strata use the `site_map_crops` largest, ADR 2), the site table,
  the models (`results/models/`), the strata per scenario
  (`results/strata/<scenario>/`) and their sensitivity to the choices of the
  method with the consensus core of the chosen scenario
  (`results/strata/sensitivity/`, ADR 30); the site selection of the chosen
  scenario (`site_selection_scenario`): its strata merged until each has at
  least half of its arable land in the consensus core, and candidate
  hexagons for the field sites (`results/selection/`, ADR 31, see below);
  with the PAPA data
  (`papa_strata: true` and `papa_root` in `definitions.local.yml`, ADR 26)
  the pesticide intensity per crop (`results/pesticides/`); the scorecard
  of the strata scenarios (`results/strata/strata_scorecard.csv`:
  scenario, k, measure, value and the baselines with the same k, also for
  the site regions and the soil-climate and CEPI regions; ADR 28, 30);
  the plausibility checks of the
  results (`results/checks/result_checks.csv`, ADR 27; the warnings also in
  the log of `tar_make()`)

### Site selection

Written by target `site_selection` (`R/site_selection.R`, ADR 31) for the
chosen scenario (`site_selection_scenario` in `definitions.yml`, also the
base of the sensitivity analysis). The final strata are labelled A, B, ...
by arable share; `members` lists the strata of the scenario they are made
of (numbers as in `plots/09_strata/strata-map_<scenario>.png`). Plots in
`plots/10_site_selection/`.

| File | Content |
|---|---|
| `results/selection/selection_strata.csv` | one row per final stratum: `scenario`, `selection_stratum`, `members` (e.g. `1 + 6`), `name` and `colour` (of its largest member), `arable_share`, `hexagons`, `area_km2` (area of its hexagons), `stability` (Jaccard index in the bootstrap, recomputed for a merged stratum), `core_share` (share of its arable land in the consensus core), `medoid_hex` (typical hexagon of the whole stratum) |
| `results/selection/selection_merges.csv` | one row per merge: `step`, `stratum` and `core_share` (the stratum merged), `into` and `core_share_into` (its neighbour in the tree), `cost` (increase of the within-stratum variance, Ward) |
| `results/selection/selection_steps.parquet` | per step and stratum: `members`, `base` (arable weight), `hexagons`, `jaccard`, `core_share` before the merge of the step; the last step holds the final strata |
| `results/selection/selection_hexagons.parquet` | per hexagon: `hex`, `stratum` (of the scenario), `selection_stratum`, `base`, `stability` and `agreement` (recomputed for the final strata), `core`, `distance` (to the centre of its final stratum, in units of the stratum's mean distance) |
| `results/selection/selection_profiles.csv` | what the final strata stand for: per final stratum and site property (`kind` `site`) the `median` in the unit of the property, the mean normal `score` (0: German median, ±1: about one standard deviation) and `germany_median`; per final stratum and crop (`kind` `crop`) the `share` of the arable years, its `ratio` to `germany_share` |
| `results/selection/selection_capture.csv` | per `partition` (the strata of the scenario, the final strata, a geographic baseline with the k of the final strata) and `measure` (`site`, `crops`): the share of the variance between the hexagons that lies between the strata (as in the scorecard) |
| `results/selection/selection_sites.csv` | per site property (without `site_selection$representativeness_exclude`, the slope aspect) and crop: the German mean (`germany`; normal scores, crop shares), the estimate from the typical sites weighted by the arable share of their strata (`typical_sites`), `difference_sd` (in standard deviations of the hexagons) `random_abs_difference_sd` (mean absolute difference of as many random hexagons, `site_selection$random_sites` draws) and `random_q10`, `random_q90` (10th and 90th percentile of the absolute differences of the draws) |
| `results/selection/selection_candidate_sites.csv` | per candidate (`selection_stratum`, `rank`, `hex`, `weight`: the arable share of its stratum among the final strata) and site property or crop (`kind`, `variable`, `label`): `difference_sd`, the difference of its hexagon from the German mean, and `typical_difference_sd_if_chosen`, the difference of the typical sites if it replaced the rank 1 of its stratum (in standard deviations of the hexagons) |
| `results/selection/selection_core_min.csv` | the final strata for each value of `site_selection$core_min_sensitivity`: `core_min`, `members`, `arable_share`, `hexagons`, `core_share`, `stability`, `k_final`, `chosen`, `same_as_chosen` (the same final strata as with the chosen `core_min`) |
| `results/selection/selection_candidates.csv` | per final stratum the `site_selection$candidates` hexagons of its core closest to its centre: `selection_stratum`, `rank`, `hex`, `distance`, `stability`, `agreement`, `longitude`, `latitude` (centre of the hexagon, WGS 84), `state` |

### Strata for the interactive map of the Quarto report

Written by target `strata_map_export` (`R/strata_export.R`); stratum
numbers, names and colours are those of the plots
`plots/09_strata/strata-map_<scenario>.png`.

| File | Content |
|---|---|
| `results/strata/strata_hexagons.gpkg` | one feature per hexagon of any scenario: `hex` and the polygon in EPSG:4326 (layer `strata_hexagons`) |
| `results/strata/strata_map.csv` | one row per scenario and hexagon: `scenario`, `hex`, `stratum`, `name`, `colour` (#RRGGBB, matched across scenarios), `medoid` (typical hexagon of the stratum), `stability` (Jaccard index of the stratum in the bootstrap), `hex_stability` (share of the resamples in which the hexagon fell into the new cluster most similar to its stratum), `stability_class` (`core` ≥ 0.75, `transition` 0.5–0.75, `unstable` < 0.5), `colour_stability` (the stratum's colour shaded by the class, as in the stability maps, for a map that colours one stratum at a time and the others grey), `crops` (the three largest crop shares of the stratum), `pesticide_kg_ha` (pesticide load of the stratum, kg/ha of arable land and year; empty without the PAPA data), `consensus_core` (TRUE/FALSE for the chosen scenario, the base of the sensitivity analysis, before any merge: the hexagon is stable in the bootstrap and keeps its stratum in at least `consensus_share` (75 %) of the method variants, ADR 30; empty for the other scenarios) |
| `results/strata/strata_scenarios.csv` | one row per scenario in the order of `site_strata_scenarios`: `scenario`, `label` (for a button), `k` (from the data unless the scenario fixes it, ADR 28; may differ between scenarios), `crop_weight`, `pesticide_weight`, `first_year`, `last_year`, `k_supported` (the k is a local peak of the silhouette), `silhouette_peaks` (all such k in `site_strata_k_range`; k is chosen up to `site_strata_k_max`), `mean_stability` (mean Jaccard index of the strata) |
| `results/strata/strata_summary.csv` | one row per scenario and stratum: `scenario`, `stratum`, `name`, `colour`, `arable_share` (share of the scenario's arable land), `stability` (Jaccard index), `share_core`, `share_transition`, `share_unstable` (share of the stratum's arable land per stability class of its hexagons), `consensus_core_share` (chosen scenario only, before any merge), `medoid_hex` (typical hexagon), `crops`, `pesticide_kg_ha` |

The CSV files are UTF-8, comma-separated, with a decimal point.
