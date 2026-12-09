# 17. Site profiles from a random sample of arable pixels

- Status: accepted
- Date: 2026-11-25
- Code: `R/site_sample.R`, `R/functions.R` (`arable_values`); settings
  `site_sample_n`, `site_sample_seed`

## Context

The crops are to be linked to the properties of the sites where they grow
(soil, terrain, climate) and to non-site drivers (e.g. biogas plants, sugar
factories). The site data have different resolutions, from 25 m (terrain)
to 1 km (climate) and map scales of 1:250 000 (soil). Aggregating crops and
site properties to a common grid (e.g. the 500 m cells of ADR 3) would
average different soils or slopes within a cell.

## Decision

- Sample 10 m pixels of the DLR maps at random, uniformly over the arable
  land: pixels that grew an arable crop in at least one year
  (`site_sample_n` = 1 000 000 pixels, seed `site_sample_seed`). The sample is
  proportional to the area, so crop shares in the sample estimate the crop
  areas.
- Keep the class of every year per pixel (2017–2025), so the profiles can
  count how often a crop grew at a site, not only whether it did in one year.
- Arable crops are all crops (ADR 2) except the permanent crops vineyard and
  hops (`arable_values`); all of them are analysed, not only the largest.
- The site properties will be read at each sampled point at their own
  resolution.
- A check compares the crop shares of the sample with the pixel counts of
  the full maps per year (`site_sample_check`).

## Consequences

- No averaging of site properties within cells; each property keeps its
  resolution, and the coarsest one (soil maps, climate) limits what can be
  resolved for it.
- With 10^6 points, crops with ≥ 0.1 % of the arable land still get about
  1 000 points; rarer crops (e.g. lupins, soybeans) get fewer and wider
  uncertainty.
- Neighbouring points are not independent (spatial autocorrelation); this
  matters for statistical tests and models, not for descriptive profiles.

## Alternatives considered

- The 500 m cells with crop shares (ADR 3): exact areas, but site
  properties averaged within cells.
- Field polygons with one crop (ADR 11): field-exact, but only single-crop
  polygons and one year of crops.
