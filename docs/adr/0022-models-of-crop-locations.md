# 22. Models of the crop locations: GAM and random forest

- Status: accepted
- Date: 2026-12-02
- Code: `R/site_models.R`, `R/site_model_diagnostics.R`

## Context

The descriptive profiles (ADR 19, 20) show each property on its own; many
are correlated, and the non-site drivers (ADR 21) overlap with them. To
choose the properties that define the strata of the field-site selection,
the joint effect of all properties per crop is needed, in a form experts can
follow.

## Decision

- Per crop (the `site_map_crops` largest): the share of years with the crop
  at a sample point (crop years / arable years), on a random subsample of
  `site_model_n` (200,000) arable points.
- Predictors: one numeric property per group of properties correlated by
  |Spearman r| ≥ `site_model_redundancy_r` (0.6; the most distinctive of
  the group), the categorical properties (classes < 1 % as
  "other", missing values as "missing"; numeric gaps filled with the
  median). Of two nearly identical categorical properties (Cramér's V ≥
  0.8, e.g. rock consolidation and aquifer type) only the one with more
  classes. A first version used the 0.8 groups of the overview: correlated
  predictors (temperature, growing degree days, frost days) then split
  their joint effect into opposite curves, and two identical categories got
  large opposite effects.
- GAM (`mgcv::bam`, binomial, one smooth per numeric property, k = 6;
  categorical properties as random effects, i.e. shrunk):
  response curves, and SHAP values: in an additive model the SHAP value of
  a property is exactly its centred term (link scale), so the mean |SHAP|
  ranks the properties without an approximation.
- Random forest (`ranger`, regression of the share weighted by the arable
  years, 300 trees): permutation importance, as a check that does not
  assume additive effects. Model-agnostic SHAP for the forest (kernelshap)
  was left out: for about 30 properties it takes hours per crop.
- Spatial block cross-validation: blocks of `site_model_block_km` (50 km)
  in `site_model_folds` (5) folds; the weighted R² of the shares on the
  held-out blocks for both models.
- The non-site drivers (processing and biogas plants, livestock) are not
  predictors: whether the crops follow them or they the crops is not clear.
  Without them the R² of maize falls from 0.32 to 0.29; the other crops
  change little.
- Properties in `site_model_exclude` are not predictors: elevation, a
  proxy for several others (Spearman r with frost days 0.77, radiation
  0.65, slope 0.44; it stood for coarse fragments and valley bottom, with a
  concurvity of 0.89). With it, elevation was the most important property
  (mean SHAP share 0.11), which says little about which site conditions
  matter. On 100,000 real sample points (v2.0) leaving it out changed the
  cross-validated R² by at most 0.014 (sugar beet: GAM 0.191 to 0.177);
  the properties it stood for took its share (autumn precipitation, growing
  degree days, silt, pH, radiation, summer water balance, and valley
  bottom as the new representative of its group). The strata changed
  moderately (top_crops_k8: adjusted Rand index 0.67 with the strata with
  elevation; mean stability 0.56 to 0.64).
- Each predictor stands for its group: the plots name the group members
  (curve panels: "Frost days (+ Temperature, …)"; importance plot: a note
  below). Checked on 200,000 real sample points: with the stricter grouping
  the artefacts of the first version disappeared (winter rye: aquifer and
  rock 40 % each; sugar beet: share falling with degree days), at the same
  cross-validated R².
- Diagnostics (`plots/08_site_models/site_models_diagnostics.png`,
  `site_models_residuals.png`): the R² of each fold beside the overall R²
  (how much it depends on the region held out), and the R² of the
  out-of-block predictions summed to hexagons of `site_residual_hex_km2`
  (100 km², ≥ 20 points; the crop share of a region, the scale of the
  strata); the deviance explained by
  the GAM; calibration of the out-of-block predictions in ten bins of equal
  arable weight; concurvity of the GAM terms (mgcv "estimate", the
  nonlinear analogue of collinearity; the "worst" case is near 1 for nearly
  every term with the categorical random effects); maps of the out-of-block
  residuals per hexagon, relative to the crop's national share (a ratio of
  observed to predicted explodes for rare crops), with Moran's I of the
  residuals of neighbouring hexagons. The models keep the out-of-block
  predictions for this.
- Plots: importance per crop and property (share of the crop's total, both
  models), and the GAM response curves of each crop's four most important
  numeric properties.

## Consequences

- The R² describes single points, whose crop in a given year depends much
  on rotation and the farm; low values are expected even where a property
  clearly shifts the crop share.
- Importances depend on the representative chosen per group; a high value
  for e.g. temperature stands for its whole group (degree days, hot days).
- Effects are associations; the drivers reduce but do not remove regional
  confounding.
- Needs the R packages mgcv (part of R) and ranger.
- Diagnostics on 100,000 real sample points (v2.0): R² of the GAM 0.29–0.32
  for maize, winter wheat and winter rye, 0.19–0.23 for sugar beet and
  rapeseed, ≤ 0.1 for the others; the forest is 0.01–0.06 higher (most for
  potatoes and sugar beet: some interactions). Both are well calibrated.
  Concurvity is high (0.85–0.94) for the climate properties, elevation,
  terrain position and aquifer cavities: their curves share much and must
  be read as a joint climate–terrain effect; soil, wetness and aspect stay
  below 0.6. The residuals cluster (Moran's I 0.3–0.5; sugar beet and
  potatoes 0.65), most for sugar beet and potatoes in their processing
  regions, i.e. drivers outside the site properties.
- At the scale of the strata the models explain much more: R² of the GAM
  per hexagon of 100 km² 0.68–0.78 for maize, winter wheat, rapeseed and
  winter rye, 0.53 for sugar beet, 0.26–0.42 for the others (forest
  higher). The low R² of single points is mostly the farm's rotation, not
  missing site properties.
