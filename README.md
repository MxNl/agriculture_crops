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
  `01_crop_maps` to `09_strata`
- `results/`: tables and rasters of the analyses, e.g. the site table,
  the models (`results/models/`), the strata per scenario
  (`results/strata/<scenario>/`) and their sensitivity to the choices of the
  method with the consensus core of the base scenario
  (`results/strata/sensitivity/`, ADR 30); with the PAPA data
  (`papa_strata: true` and `papa_root` in `definitions.local.yml`, ADR 26)
  the pesticide intensity per crop (`results/pesticides/`); the scorecard
  of the strata scenarios (`results/strata/strata_scorecard.csv`:
  scenario, k, measure, value and the baselines with the same k, also for
  the site regions and the soil-climate and CEPI regions; ADR 28, 30);
  the plausibility checks of the
  results (`results/checks/result_checks.csv`, ADR 27; the warnings also in
  the log of `tar_make()`)

### Strata for the interactive map of the Quarto report

Written by target `strata_map_export` (`R/strata_export.R`); stratum
numbers, names and colours are those of the plots
`plots/09_strata/strata-map_<scenario>.png`.

| File | Content |
|---|---|
| `results/strata/strata_hexagons.gpkg` | one feature per hexagon of any scenario: `hex` and the polygon in EPSG:4326 (layer `strata_hexagons`) |
| `results/strata/strata_map.csv` | one row per scenario and hexagon: `scenario`, `hex`, `stratum`, `name`, `colour` (#RRGGBB, matched across scenarios), `medoid` (typical hexagon of the stratum), `stability` (Jaccard index of the stratum in the bootstrap), `hex_stability` (share of the resamples in which the hexagon fell into the new cluster most similar to its stratum), `stability_class` (`core` ≥ 0.75, `transition` 0.5–0.75, `unstable` < 0.5), `colour_stability` (the stratum's colour shaded by the class, as in the stability maps, for a map that colours one stratum at a time and the others grey), `crops` (the three largest crop shares of the stratum), `pesticide_kg_ha` (pesticide load of the stratum, kg/ha of arable land and year; empty without the PAPA data), `consensus_core` (TRUE/FALSE for the base scenario of the sensitivity analysis: the hexagon is stable in the bootstrap and keeps its stratum in at least `consensus_share` (75 %) of the method variants, ADR 30; empty for the other scenarios) |
| `results/strata/strata_scenarios.csv` | one row per scenario in the order of `site_strata_scenarios`: `scenario`, `label` (for a button), `k` (from the data unless the scenario fixes it, ADR 28; may differ between scenarios), `crop_weight`, `pesticide_weight`, `first_year`, `last_year`, `k_supported` (the k is a local peak of the silhouette), `silhouette_peaks` (all such k in `site_strata_k_range`; k is chosen up to `site_strata_k_max`), `mean_stability` (mean Jaccard index of the strata) |
| `results/strata/strata_summary.csv` | one row per scenario and stratum: `scenario`, `stratum`, `name`, `colour`, `arable_share` (share of the scenario's arable land), `stability` (Jaccard index), `share_core`, `share_transition`, `share_unstable` (share of the stratum's arable land per stability class of its hexagons), `consensus_core_share` (base scenario of the sensitivity only), `medoid_hex` (typical hexagon), `crops`, `pesticide_kg_ha` |

The CSV files are UTF-8, comma-separated, with a decimal point.
