# 24. Strata for the field-site selection

- Status: accepted; partly superseded by ADR 28 (weights without the model R², k from the
  data, five scenarios, scorecard)
- Date: 2026-12-07
- Code: `R/site_strata.R`, `R/site_strata_compare.R`, `R/strata_export.R`,
  `R/site_strata_structure.R`, `R/site_strata_sensitivity.R`

## Context

Field sites are to be selected in a data-driven way, similar to the PLAP
sites in Denmark: first strata that are representative of the arable land
with its main crops (this step), then within each stratum the most
vulnerable locations (a separate later step). The strata should follow from
the data but be labelled and checked by experts (option C of the planning:
data-driven regions with expert labels).

## Decision

- Units: hexagons of `site_strata_hex_km2` (100 km²) with ≥
  `site_strata_min_points` (30) arable sample points.
- Site: per hexagon the mean of each numeric model predictor (ADR 22: one
  environmental property per group of correlated ones, without the non-site
  drivers) as normal scores of its ranks, weighted by its importance in the
  models of the top crops (mean share of |SHAP|, weighted by crop area;
  until ADR 28 also times the R² of the crop's model on the hexagons of the
  strata, negative R² as 0). With that factor a crop the site properties
  hardly explain hardly decided
  which properties shape the strata: the hexagon R² (100 km², spatial
  cross-validation, 100,000 sample points) is 0.69–0.78 for maize, winter
  wheat, rapeseed and winter rye, 0.50 for sugar beet and 0.25–0.41 for
  the others, e.g. potatoes and vegetables, whose areas follow farms,
  processing plants and contracts more than the site.
- Crop mix: the shares of the top crops, square-root transformed.
- Both blocks scaled to the same total variance and weighted 1 −
  `site_strata_crop_weight` and `site_strata_crop_weight` (0.5).
- Ward clustering: nested strata, so experts can merge neighbouring strata
  in the tree. No spatial constraint: a stratum may consist of separate
  areas with the same setting.
- k strata: until ADR 28 `site_strata_k` (10), now chosen per scenario
  from the silhouette (`choose_k()`, up to `site_strata_k_max`, 12). Diagnostics for k = 4–20 (silhouette,
  explained variance) and the coverage of the top crops' area by the
  largest strata (`plots/09_strata/strata-k_<scenario>.png`).
- Names from the two most distinctive site properties (weighted by
  importance) and the most over-represented crop, as a starting point for
  expert labels.

- Scenarios (`site_strata_scenarios`), compared with the first:
  - `top-crops`: the `site_map_crops` (8) largest crops, weighted by area
    (importance weights by crop area; square-root shares centred, so the
    large crops dominate the crop mix);
  - `plus-potatoes-vegetables`: plus potatoes and vegetables
    (`site_crops_extra`, modelled in addition) for their high pesticide
    pressure, every crop equally (importance and standardised shares), as
    area weights would leave them about 2 % of the weight;
  - `site-only`: crop weight 0, the strata from the site alone, to see
    how much the crop mix shapes them; the site properties keep their
    weights from the crop models (importance × crop area; × hexagon R²
    until ADR 28), so
    "site only" means site, weighted by its relevance for the crops;
  - until ADR 28 (now variants of the sensitivity analysis): `site-equal`: crop weight 0 and every site property weighted equally
    (`equal_predictors`), a site-only reference independent of the crop
    models (as the site regions of ADR 20, but on the hexagons and with
    Ward); compared with `site-only` (k = 8);
  - until ADR 28 (now variants of the sensitivity analysis): periods `_2017-2020` and `_2021-2025`: the crop mix of two periods only
    (`years`), to check that the strata are stable in time.
- Until ADR 28 (now five scenarios, names without period and k): scenario matrix (December 2026, 21 scenarios, plus the two-level one): the crop sets `top-crops`
  and `plus-potatoes-vegetables`, each with k = 6, 8 and 11, each for all
  years and both periods; `site-only` with k = 6, 8 and 11, without periods
  (with crop weight 0 the years do not enter the clustering). The first,
  `top-crops_all-years_k08`, is the reference of the colours. Compared
  (`site_strata_comparisons`, 16 pairs): neighbouring k of a crop set, the
  crop sets at the same k, and the two periods of each scenario.
- Two levels, sandy and loamy soils (`sandy_loamy_apart: arable` in a
  scenario, `sandy-loamy-apart`; first a fixed split 3 : 5, see below): as the PLAP sites are
  chosen on sandy and loamy soils, the hexagons are first split by the mean
  sand content of their arable points (SoilGrids, 0–30 cm) at
  `site_strata_texture_sand` (50 %), the trough between the two modes of
  the sample points (20–30 % and 60–75 % sand; 40 % of the points above
  50 %, clay-rich soils ≥ 35 % clay only 2 %, so with the loamy ones). Then
  Ward within each class; the sandy strata numbered first, names starting
  with "Sandy" or "Loamy", and the purity of each stratum (share of its
  arable points in its class) in the legend. Stability by reclustering
  within the classes; the diagnostics over k split k between the classes in
  the same proportion. **The split of the strata** between the classes
  follows their share of the arable land (arable weight of the sandy
  hexagons; k sandy strata = round(k × share), at least one per class), so
  a sandy and a loamy stratum stand for about the same arable area. It
  replaces the fixed proportion 3 : 5 (`{sandy: 3, loamy: 5}`, still
  possible), which was set by hand when every scenario had k = 8 (40 % of
  the points sandy: 3.2 of 8) and was not argued in this ADR; once k came
  from the data (ADR 28) it was applied as a proportion, so the 9 strata
  of the full run split 3 + 6, fewer sandy strata than the about 40 %
  sandy arable land gives (round(9 × 0.40) = 4 + 5). The split also enters
  the silhouette of each k, so it can move the k chosen: on the test
  sample (42 % sandy) 4 + 5 at k = 9 separates worse (silhouette 0.148
  against 0.155 for 3 + 6), and the data now choose k = 8, split 3 + 5.
  Weighting the texture properties more was
  considered but not chosen: Ward still cuts a continuous gradient, so
  strata could mix sandy and loamy hexagons. SoilGrids smooths the texture
  at 250 m; the topsoil texture of the BÜK200 (KA5) would be more accurate
  and can replace it later.
- Per scenario optional `crop_weight` and `years` override
  `site_strata_crop_weight` and the full period.
- Stability (Hennig 2007, as in `fpc::clusterboot`): the hexagons are
  resampled `site_strata_bootstrap` (50) times with replacement, reclustered,
  and per stratum the mean Jaccard index with its best-matching new cluster
  is given (> 0.75 stable, < 0.5 dissolved) in the legend and the k figure.
- Typical hexagon (medoid) per stratum: the hexagon closest to the stratum
  mean in the clustering space, outlined on the map, with the mean distance
  of the stratum's hexagons as spread
  (`results/strata/<scenario>/strata_medoids.parquet`). A first candidate
  area for the field sites, before the vulnerability step.
- Map accuracy: the F1 score of each crop class in the DLR maps (mean over
  the years, `ACCURACIES_CropTypes_Germany.txt`) is shown with the crops in
  the strata and model figures, so classes with weaker maps (forage,
  other winter cereals) are read with care.
- Until ADR 28: each scenario had its own number of strata `k`; in December 2026 chosen
  from the silhouette peaks on the v2.1 data: `top-crops` with 8 and 11,
  `plus-potatoes-vegetables` with 11 (site regions: 10); k = 6 and the
  remaining combinations added for a complete scenario matrix.
- Pesticide load (ADR 26): with the PAPA data, scenario
  `pesticides` adds the load per pesticide group of the
  hexagons as a third block of the features.
- Until ADR 28 (now k is the peak with the highest silhouette up to
  `site_strata_k_max`):
  whether the data support a scenario's k is marked, not enforced: a k is
  supported where the mean silhouette is a local peak in k = 4–20 (at least
  that of both neighbours, `silhouette_peaks()`), i.e. the strata separate
  better than with one more or one fewer. The k figure circles the peaks
  and says in its title whether the chosen k is one; the export gives
  `k_supported`, the peaks and the mean stability per scenario, so the
  report can grey out or hide the other scenarios. They stay in the matrix
  as comparisons at the same k; to remove one, delete its entry in
  `site_strata_scenarios`. On the test sample (100,000 points, v2.0, with
  elevation) the silhouette curves are flat (neighbouring k differ by
  ≤ 0.02) and their peaks shift between the periods: 5 of 22 scenarios had
  a supported k (top-crops 8 and 11, top-crops 11 in 2021–2025, plus
  potatoes and vegetables 11 in 2021–2025, site only 6). Without elevation
  (ADR 22) the peaks of top-crops moved to 7, 11 and 17, so the marks must
  be read from the current run.
- Colours: the first scenario has the standard colours; a stratum of
  another scenario gets the colour of the first scenario's stratum it
  overlaps most (Jaccard index), further strata matched to the same one
  (splits) lighter and darker shades, strata without a counterpart
  (Jaccard < 0.15) colours of their own. Similar strata thus look alike
  across the maps, and the nesting of 8 and 11 strata is visible.
- Structure of the strata of each scenario
  (`plots/09_strata/strata-structure_<scenario>.png`), in the feature
  space of the clustering (saved as `strata_features.parquet`): the Ward
  tree above the chosen k, the distances between the stratum centres and
  the spread within, the hexagons on the first two principal components,
  the silhouette widths per stratum, and each feature's share of the
  variance between the strata. Neighbours that merge low in the tree, with
  close centres and many negative silhouettes, are candidates for merging.
- Sensitivity (`site_strata_sensitivity`, target `strata_sensitivity`,
  `plots/09_strata/sensitivity_<base scenario>.png`): the base scenario
  recomputed with one choice changed at a time, each with the k of the
  base (crop weight 0.3 and 0.7, site properties weighted equally, hexagons
  of 50 and 200 km², half of the sample points, k-means instead of Ward;
  since ADR 28 also the crop mix of 2017–2020 and of 2021–2025, since
  ADR 30 the weights from the forests), compared with the base on the
  arable sample points (each with the stratum of its hexagon, so hexagon
  sizes can be compared): adjusted Rand index and, per base stratum, the
  Jaccard index of its best match, beside the bootstrap stability as the
  reference for the change from resampling alone. Since ADR 30 the
  crop weight and the period are marked as design variants: shown, but
  not counted for the consensus core.
- Comparisons (`plots/09_strata/compare-scenarios_<a>_vs_<b>.png` for
  the pairs in `site_strata_comparisons`,
  `plots/09_strata/compare-bkr_<scenario>.png` when `bkr_compare`,
  `compare-cepi_<scenario>.png` when `cepi_compare`): agreement of two partitions of
  the hexagons as adjusted Rand index and Cramér's V; shape matching as the
  best-matching class of the other partition per stratum by the Jaccard
  index of their arable area (overlap / union). The pairs of scenarios in
  `site_strata_comparisons`, and each scenario with the soil-climate regions of the JKI (Boden-Klima-Räume,
  Roßberg et al. 2007; `bkr_path`, `bkr_field`) and with the CEPI regions
  of the JKI (soil-climate regions combined with the pesticide intensity;
  `cepi_path` in `definitions.local.yml`, `cepi_field`); region of a
  hexagon: the one its centre lies in. The CEPI regions are the closest
  existing counterpart of the scenario with the pesticide load (ADR 26).
  Maps of these comparisons: up to `compare_regions_facets_max` (12)
  regions one small map per region with the strata of its hexagons (the
  other hexagons grey), so the strata within each region can be read
  directly; with more regions one map with the region boundaries. (An
  exploded map, each part of a region moved away from the centre, was
  dropped: regions of several separate parts did not move apart clearly.)

- Stability of each hexagon (`plots/09_strata/strata-stability_<scenario>.png`,
  column `stability` of `strata_hexagons.parquet`, `hex_stability` in the
  export): in the same bootstrap as the stability of the strata, the share
  of the resamples a hexagon was drawn in where it fell into the new
  cluster most similar to its stratum. Mapped as one small map per
  stratum, its hexagons in three shades of its colour: full colour = the
  core of the stratum (≥ 0.75), paler = 0.5–0.75 and unstable (< 0.5),
  mostly at the transitions between strata; the other strata grey, so the
  classes stay apart also for pale strata. The share of each class is in
  the title of each map.
  Field sites are best chosen in the core. On 100,000 sample points about
  64 % of the hexagons are core and 12–19 % unstable (< 0.5).

## Consequences

- On 200,000 real sample points (v2.0) the silhouette is about 0.15–0.18,
  with a plateau for k = 6–11 and a drop at 12; 7 of 10 strata cover about
  80 % of the top crops' area. The strata match known landscapes (e.g. the
  Brandenburg rye region, the loess Börden with sugar beet, northwest Lower
  Saxony with maize, the Alpine foreland).
- With potatoes and vegetables (200,000 real points, v2.0): adjusted Rand
  index 0.51 against the base; new strata for potatoes (sandy lowlands of
  northern Lower Saxony) and vegetables (Rhine valley, Pfalz, Lower Rhine);
  the rye, loess and Alpine-foreland strata stay almost unchanged.
- The strata depend on the predictors, their weights and the crop weight;
  changing `site_strata_crop_weight` shifts them between site regions and
  cropping regions.
- The non-site drivers are left out of the models and the strata: whether
  the crops follow processing and biogas plants and livestock, or these the
  crops, is not clear.
- Stability on 200,000 real points (v2.0, 50 resamples): mean Jaccard
  0.53–0.59 per scenario. With 8 strata the maize stratum of the northwest
  (0.87) and the rye stratum of the northeast (0.72) are stable, the loess
  and sugar-beet strata (0.40–0.45) are not: they are close to each other
  and trade hexagons. The strata are thus a basis for the expert labelling
  rather than fixed units; unstable neighbours are candidates for merging.
- Sensitivity (200,000 real points, v2.0, base `top-crops_all-years_k08`): adjusted
  Rand index 0.41–0.56 for every change, about as much change as the
  bootstrap alone; the largest change from small hexagons (50 km²: 0.41,
  fewer points per hexagon) and from equal predictor weights (0.43). The
  maize stratum of the northwest (Jaccard 0.75–0.94) and the rye stratum of
  the northeast (0.53–0.82) hold in every variant; the loess and sugar-beet
  strata (0.22–0.66) and the two upland strata (0.34–0.63) shift. The strata
  are thus robust in their core regions and uncertain at the boundaries
  between similar strata, which supports labelling and merging by experts
  over a fixed partition.
- Structure (`top-crops_all-years_k08`): the strata hold 54 % of the variance, mean
  silhouette 0.16; maize, winter rye and winter wheat shares, elevation,
  silt and pH separate them most; strata 1 and 3 (cooler rapeseed and
  winter-cereal regions) and the sugar-beet strata 6 and 7 merge lowest in
  the tree.
- Two levels (200,000 real points, v2.0, `top-crops-sandy-loamy-apart_all-years_k08`): mean
  stability 0.70 against 0.56 for `top-crops_all-years_k08`, purity 85–100 %;
  adjusted Rand index 0.51 against `top-crops_all-years_k08`. Two strata of
  `top-crops_all-years_k08` are mixed in texture (53 % and 72 % sandy hexagons) and are
  split here; the sandy strata are the rye region of the northeast, the
  maize region of the northwest and the sandy rapeseed region of the north.
- Time: 2017–2020 against 2021–2025 gives an adjusted Rand index of 0.56;
  most strata keep 77–93 % of their area, two split between two strata of
  the other period.
- Export for the interactive comparison map of the Quarto report
  (target `strata_map_export`, `R/strata_export.R`):
  `results/strata/strata_hexagons.gpkg` (hexagons in EPSG:4326),
  `results/strata/strata_map.csv` (scenario x hexagon: stratum, name,
  colour, typical hexagon, stability of the stratum and of the hexagon, the
  three largest crop shares, the pesticide load, the stability class of
  the hexagon and its shade of the stratum's colour as in the stability
  maps, the consensus core),
  `results/strata/strata_scenarios.csv` (button label and settings per
  scenario, `k_supported`, the silhouette peaks, the mean stability) and
  `results/strata/strata_summary.csv` (scenario x stratum: share of the
  arable land, stability, share per stability class, share in the
  consensus core, typical hexagon) for a map that colours one stratum at a
  time by the stability of its hexagons. Names and colours come from the same functions as the plots
  (`strata_names()`, `scenario_colours()`), so map and plots agree.
