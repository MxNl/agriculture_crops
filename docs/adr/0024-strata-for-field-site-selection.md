# 24. Strata for the field-site selection

- Status: accepted
- Date: 2026-12-07
- Code: `R/site_strata.R`, `R/site_strata_compare.R`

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
- Site: per hexagon the mean of each model predictor (ADR 22: one
  environmental property per group of correlated ones, without the non-site
  drivers) as normal scores of its ranks, weighted by its importance in the
  models of the top crops (mean share of |SHAP|, weighted by crop area).
- Crop mix: the shares of the top crops, square-root transformed.
- Both blocks scaled to the same total variance and weighted 1 −
  `site_strata_crop_weight` and `site_strata_crop_weight` (0.5).
- Ward clustering: nested strata, so experts can merge neighbouring strata
  in the tree. No spatial constraint: a stratum may consist of separate
  areas with the same setting.
- `site_strata_k` (10) strata. Diagnostics for k = 4–20 (silhouette,
  explained variance) and the coverage of the top crops' area by the
  largest strata (`plots/site_strata_k.png`).
- Names from the two most distinctive site properties (weighted by
  importance) and the most over-represented crop, as a starting point for
  expert labels.

- Scenarios (`site_strata_scenarios`), compared with the first:
  - `top_crops`: the `site_map_crops` (8) largest crops, weighted by area
    (importance weights by crop area; square-root shares centred, so the
    large crops dominate the crop mix);
  - `with_potatoes_vegetables`: plus potatoes and vegetables
    (`site_crops_extra`, modelled in addition) for their high pesticide
    pressure, every crop equally (importance and standardised shares), as
    area weights would leave them about 2 % of the weight.
- Each scenario has its own number of strata `k`; in December 2026 chosen
  from the silhouette peaks on the v2.1 data: `top_crops` with 8 and 11,
  `with_potatoes_vegetables` with 11 (site regions: 10).
- Colours: the first scenario has the standard colours; a stratum of
  another scenario gets the colour of the first scenario's stratum it
  overlaps most (Jaccard index), further strata matched to the same one
  (splits) lighter and darker shades, strata without a counterpart
  (Jaccard < 0.15) colours of their own. Similar strata thus look alike
  across the maps, and the nesting of 8 and 11 strata is visible.
- Comparisons (`plots/site_strata_scenarios_<a>_vs_<b>.png` for every pair,
  `plots/site_strata_bkr_<scenario>.png`): agreement of two partitions of
  the hexagons as adjusted Rand index and Cramér's V; shape matching as the
  best-matching class of the other partition per stratum by the Jaccard
  index of their arable area (overlap / union). Every pair of scenarios,
  and each scenario with the soil-climate regions of the JKI (Boden-Klima-Räume,
  Roßberg et al. 2007; `bkr_path`, `bkr_field`; region of a hexagon: the
  one its centre lies in).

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
