# 27. Plausibility checks of the results

- Status: accepted
- Date: 2026-12-09
- Code: `R/result_checks.R` (target `result_checks`), `checks` in
  `definitions.yml`

## Context

A full run of the pipeline takes hours and writes hundreds of figures and
tables. Implausible results (a sample that misses a crop's share, a model
that did not converge, a stratum that dissolves in the bootstrap, a PAPA
amount in the wrong unit) were found only by chance in the plots.

## Decision

The target `result_checks` reads the results after each run and writes one
row per check and crop, scenario or pesticide group to
`results/checks/result_checks.csv`: check, scope, value, limit, status
(`ok` or `warn`) and what a warning means. The warnings are also messages in
the log of `tar_make()`. The limits are in `definitions.yml` (`checks`):

| Check | Warn when | Why |
|---|---|---|
| sample: crop share vs the maps | > 1 pp in a year | the sample does not represent the crops (ADR 17) |
| model: R² of the GAM in hexagons of `site_strata_hex_km2` | < 0.3 | the site properties explain little of where the crop grows, but its importances still weight the strata by its area (ADR 28), so its curves and weights are read with care; the R² of single points is low by nature, as the crop of a field also depends on the rotation |
| model: R² forest minus GAM | > 0.1 | the GAM misses structure (interactions) |
| model: dispersion | > 10 | the bands of the curves are wide |
| model: share of the location smooth | > 0.4 | the location explains much beyond the properties (ADR 22) |
| model: fits not converged | > 0 | the last estimate is kept |
| strata: hexagons of the smallest stratum | < 20 | too small to choose a site from |
| strata: lowest Jaccard index | < 0.6 | Hennig (2007): doubtful below 0.6, dissolved below 0.5 |
| strata: arable land with hexagon stability < 0.5 | > 25 % | much of the area at transitions |
| strata: k not at a peak of the silhouette | no peak | no peak up to `site_strata_k_max` (the highest silhouette taken, ADR 28) or k fixed by the scenario |
| strata: sum of the crop shares | > 1 | inconsistent shares |
| selection: share of a final stratum in the consensus core | < `site_selection$core_min` (0.5) | still hinges on the method after the merges (ADR 31) |
| selection: stability of a final stratum | < 0.5 | dissolves in the bootstrap (rule 3, ADR 30) |
| selection: share of the strata merged away | > 50 % | many strata hinge on the method: fewer strata for the scenario? (ADR 31) |
| selection: final strata at the neighbouring values of core_min | > 0 values with other final strata | the final strata hinge on the exact threshold of the core (ADR 31) |
| pesticides: kg/ha of a crop and group | < 0 or > 20 | unit or area of the PAPA amounts |
| pesticides: kg/ha of a crop, and load of a stratum | > 30 | as above |

The checks stop nothing: a warning is a reason to look at the named plot or
table, not necessarily an error. Of the PAPA data only the kg/ha per crop and
the loads of the strata are checked, as in the results (ADR 26).

## Consequences

- After a run, `result_checks.csv` (or the log) says where to look first.
- The limits are judgements; they can be changed in `definitions.yml`
  without rerunning more than the checks.
- On the test sample of 100,000 points the checks flag winter barley,
  potatoes and vegetables (hexagon R² 0.25–0.30) and, in each scenario, one
  stratum with a Jaccard index below 0.6.
