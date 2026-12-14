# 29. Models of the crop locations with tidymodels

- Status: accepted; changes how the models of ADR 22 are fitted and
  validated, not what they are
- Date: 2026-12-14
- Code: `R/site_models.R` (`prepare_model_data()`, `register_model_engines()`,
  `crop_workflows()`, `fit_crop_models()`)

## Context

The models of the crop locations (ADR 22) were fitted with hand-written
loops: own spatial blocks, own cross-validation and own R². That is code
others have to read and trust. tidymodels offers the same steps as
standard, documented building blocks.

## Decision

- **Folds**: `spatialsample::spatial_block_cv()` (squares of
  `site_model_block_km`, assigned at random to `site_model_folds` folds);
  the fold of each point is saved with the model data, so every crop is
  validated on the same folds.
- **Models**: parsnip specifications (`gen_additive_mod()` for the GAM,
  `rand_forest()` for the forest) in workflows with the share as outcome
  and the arable years as case weights (`hardhat::frequency_weights()`).
  Both run on own engines (`bam`, `ranger_weighted`) registered in
  `register_model_engines()`: parsnip's own engines cannot fit a
  quasibinomial `bam()` with `discrete = TRUE` and the convergence check
  (ADR 22), nor a ranger forest with case weights and the number of
  threads from the settings. The engines call the same fitting functions
  as before, so the models are the same.
- **Validation**: `tune::fit_resamples()` on the saved folds
  (`rsample::manual_rset()`), R² with `yardstick::rsq_trad_vec()` weighted
  by the arable years; the convergence of each GAM is extracted from the
  resamples.
- What follows the fits (concurvity, SHAP, curves with bands, the
  diagnostics) is unchanged.

## Consequences

- On the test sample (100,000 points, 7 of 10 crops compared; sugar beet,
  maize silage and vegetables did not finish in time) the cross-validated R²
  differs from the hand-written code by at most 0.005 (GAM) and 0.008
  (forest), only through the other folds; the dispersion and the
  importance of the predictors (share of |SHAP|, top three per crop) are
  the same, as the final models are fitted on the same data by the same
  functions.
- The packages tidymodels (parsnip, workflows, rsample, tune, yardstick,
  hardhat) and spatialsample have to be installed.
- The folds differ from those of earlier runs (other random blocks), so
  the R² per fold differs a little; the R² over all folds stays the same.

## Alternatives considered

- parsnip's `mgcv` engine: fits `gam()`, not `bam()` with discretisation,
  which is many times slower on 200,000 points.
- `spatialsample::spatial_clustering_cv()`: clusters of points instead of
  squares; the blocks of ADR 22 are easier to explain and to map.
