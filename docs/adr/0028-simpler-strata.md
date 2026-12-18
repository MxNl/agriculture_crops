# 28. Simpler strata: elevation back, k from the data, five scenarios, scorecard

- Status: accepted; supersedes parts of ADR 24 (predictor weights, number
  of strata, scenario matrix) and of ADR 22 (elevation left out)
- Date: 2026-12-14
- Code: `R/site_strata.R` (`choose_k()`, `scenarios_k()`), `R/strata_scorecard.R`
  (target `strata_scorecard_plots`), `R/site_strata_sensitivity.R`;
  `site_model_exclude`, `site_strata_k_max`, `site_strata_scenarios`,
  `site_strata_comparisons`, `site_strata_sensitivity` in `definitions.yml`

## Context

After several additions the strata had become harder to explain and to
choose from: 24 scenarios (crop sets × k = 6, 8, 11 × periods), a fixed k
per scenario that the silhouette often did not support, predictor weights
that included the hexagon R² of each crop's model, and maps that looked
more scattered than earlier ones. The method has to be explained to
stakeholders, so additions have to earn their place.

## Decision

- **Elevation back in the models and the strata** (`site_model_exclude:
  []`). It was left out as a proxy for several properties (ADR 22). It is
  the only difference in the features between the earlier, more connected
  strata maps and the later ones; it varies smoothly in space. Elevation is
  easy to explain; the curves of the properties it stands for are read with
  that in mind.
- **Predictor weights without the model R²**: the importance of a predictor
  is its mean share of |SHAP| in the crop models, weighted by crop area (or
  every crop equally), as before ADR 24's addition. On the test sample the
  R² factor changed the weights by at most 0.01 and the maps not visibly.
- **k from the data** (`choose_k()`): per scenario the local peak of the
  mean silhouette (k = 4–20, `silhouette_peaks()`) with the highest
  silhouette up to `site_strata_k_max` (12); without a peak the highest
  silhouette up to 12. A scenario can still fix its k. The silhouette is
  flat (about 0.15–0.19: the site conditions change gradually), so its
  peaks are where the strata separate best, not natural groups, and they
  can shift between runs. The scenarios may thus have different k; the
  colours are matched across scenarios by overlap as before, and the
  export gives each scenario's k.
- **Five scenarios, one per question** (names without period and k):
  `top-crops` (reference), `plus-potatoes-vegetables`, `site-only`,
  `sandy-loamy-apart` (the strata split between sandy and loamy
  hexagons, first 3 : 5, since by their share of the arable land, ADR 24) and `pesticides` (with the PAPA data). Compared with the
  reference, and site only with sandy and loamy apart.
- **Robustness in the sensitivity analysis** instead of scenarios: the
  periods 2017–2020 and 2021–2025 (`years` variants), equal predictor
  weights (formerly the scenario `site-equal`), crop weights 0.3 and 0.7,
  hexagons of 50 and 200 km², half of the points, k-means.
- **Scorecard** (`plots/09_strata/strata-scorecard.png`,
  `results/strata/strata_scorecard.csv`): every scenario on the same
  yardsticks, as their own silhouettes are not comparable (each clusters
  other features): the share of the variance between the hexagons that
  lies between the strata for the site properties (model predictors, each
  equally), for the crop mix (modelled crops, each equally) and for the
  pesticide load (with PAPA); the mean bootstrap stability; and the
  connectedness (share of neighbouring hexagons in the same stratum).
  More strata capture more variance by themselves, so k is shown with each
  scenario. A scenario that does well on all yardsticks is preferred;
  otherwise the choice is a stated trade-off. ADR 30 adds baselines with
  the same k, the existing regionalisations and a decision rule.

## Consequences

- On the test sample (100,000 points, 7 crops) the data chose k = 7 for
  `top-crops` (peaks 7, 10), 5 for `plus-potatoes-vegetables`, 6 for
  `site-only` and 7 for `sandy-loamy-apart` (3 sandy, 4 loamy). The maps are
  as connected as before ADR 24's additions (connectedness 0.82–0.89).
- Scorecard on the test sample: site properties captured 0.36–0.40, crop
  mix 0.25 (`site-only`) to 0.40 (`top-crops`), stability 0.59–0.64. No
  scenario is best everywhere: `top-crops` captures the crop mix best,
  `site-only` is the most connected, `sandy-loamy-apart` the most stable.
- The periods move the strata noticeably (adjusted Rand index 0.63 for
  2017–2020 and 0.55 for 2021–2025 against all years): the crop mix shifts
  over time, so the strata use all years.

- The report's comparison map gets fewer, clearer scenarios; scenarios
  with different k are compared by their matched colours.
- The peaks of the silhouette, and so k, can change with new data; the k
  figure of each scenario shows the curve, so the choice can be checked.
