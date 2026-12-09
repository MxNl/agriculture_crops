# 19. Descriptive site profiles: shifts and selection ratios

- Status: accepted
- Date: 2026-11-30
- Code: `R/site_profiles.R`, `R/plot_site_profiles.R`

## Context

Before any model, the site conditions of each crop are to be described in a
way that is easy to follow: where is a crop grown, compared with where
arable crops are grown at all (preference relative to availability).

## Decision

- Weights: each sample point (ADR 17) counts for a crop with the number of
  years it grew the crop, and for the baseline, all arable land, with its
  number of years with an arable crop. Crop rotation is averaged out, and
  the profiles are proportional to the crop areas of 2017–2025.
- Shift per crop and numeric variable: the weighted percentile of the
  baseline at which the crop's median lies, minus 50 (+35 = the typical
  field of the crop lies at the 85th percentile of all arable land). Units
  cancel, so variables can be compared in one heat map, and the shift is
  bounded (±50). A first version divided the difference of the medians by
  the baseline's interquartile range; that was inflated for variables with
  a narrow or discrete distribution (vegetation begin, root zone depth).
- Selection ratio per decile: each variable split into ten classes of equal
  weight on the baseline; ratio = the crop's share in a class / the
  baseline's share (0.1). 1 = as often as on all arable land, 2 = twice;
  shown on a log scale (½ and 2 equally far from 1).
- Categorical variables (soil type and groundwater level class of the
  BÜK200): the same selection ratio per class, for classes with ≥ 0.5 % of
  the arable land. Numeric variables with values at < 50 % of the points
  are left out (e.g. the groundwater level, if only groundwater soils
  have one).

## Consequences

- The profiles describe associations ("grown mainly on …"), not causes,
  and do not separate site from region: a crop grown mainly in one region
  shows that region's soils and climate. Separating them is the task of the
  models (step 4).
- Deciles show non-linear preferences (e.g. intermediate values) that the
  shift of the median misses.
- Rare crops have few points and noisy ratios.

## Alternatives considered

- Means and standard deviations: sensitive to skewed variables (slope,
  distance to streams).
- Densities (ridgelines) per crop and variable: 18 crops × 25 variables
  are too many panels to compare; the heat maps summarise them.
