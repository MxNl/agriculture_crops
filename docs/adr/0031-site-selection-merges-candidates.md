# 31. Site selection: weak strata merged, candidate sites

- Status: accepted
- Date: 2026-12-16
- Code: `R/site_selection.R` (targets `site_selection`, `selection_representativeness`,
  `plots_site_selection`), `strata_bootstrap()` and `bootstrap_stability()`
  in `R/site_strata.R`, `sensitivity_overlap.parquet` in
  `R/site_strata_sensitivity.R`, the selection checks in
  `R/result_checks.R`, `strata_yardsticks()` in `R/strata_scorecard.R`;
  `site_selection_scenario`, `site_selection$core_min`,
  `site_selection$candidates`, `site_selection$random_sites`,
  `site_selection$core_min_sensitivity`,
  `checks$selection_merged_share` in
  `definitions.yml`

## Context

The decision rule of ADR 30 ends with two steps that the pipeline only
reported: a stratum with less than half of its arable land in the consensus
core is merged with its neighbour in the tree (rule 4), and the field sites
are placed in the core near the typical hexagon of the stratum (rule 5). On
the full data four of the nine strata of sandy-loamy-apart failed rule 4
(core shares 0.34, 0.38, 0.41 and 0). Merging all of them at once would
merge too much: a merged stratum often finds its counterpart in the
method variants, so one merge can lift its neighbour above the limit. The
choice of the scenario is to be discussed with colleagues, so the steps
must follow whichever scenario is chosen.

## Decision

- **Chosen scenario** in one setting, `site_selection_scenario`; it is
  also the base of the sensitivity analysis (replaces
  `site_strata_sensitivity$base`). Every step after the scenarios
  (sensitivity, merges, candidates, their plots and checks) follows it. A
  scenario with a pesticide load cannot be chosen, as the sensitivity does
  not recompute the load.
- **Merges one at a time** (rule 4): the stratum with the smallest core
  share joins its neighbour in the tree of the strata, the stratum Ward
  clustering would join it with (the smallest increase of the
  within-stratum variance, n_a n_b / (n_a + n_b) times the squared
  distance of the centres in the feature space; with sandy and loamy apart
  within the texture class while it has another stratum). Then the
  consensus core is recomputed for the merged strata, until every stratum
  has at least `site_selection$core_min` (0.5) in its core.
- **Sensitivity to `core_min`:** the threshold of 50 % is a convention
  (the majority of a stratum's arable land robust to the choices of the
  method), not a value from the literature: Hennig (2007) gives limits for
  the stability of a whole cluster, not for the share of its robust
  members, and the core share also depends on the two thresholds of the
  core (0.75). So the merges also run for the values of
  `site_selection$core_min_sensitivity` (0.30–0.70 in steps of 0.05),
  from the same cores (`selection_core_min.csv`, selection-core-min plot),
  and a result check warns when the neighbouring values give other final
  strata than the chosen one.
- **The core of a merged stratum** from the same data as before any merge,
  without new clustering:
  - bootstrap stability: the same resamples as the scenario (same seed,
    same reclustering); each stratum is matched to its most similar new
    cluster, a merged stratum to the new clusters of its members, and a
    hexagon stays if its new cluster is one of them;
  - agreement of the method variants: the sensitivity saves, per method
    variant, the arable weight of each base hexagon in each of its strata
    (`sensitivity_overlap.parquet`); each variant stratum is matched to the
    merged stratum it overlaps most.
  Before any merge both equal those of the scenario and the sensitivity
  exactly (checked on the test sample).
- **Final strata** are labelled A, B, ... by arable share, with the strata
  of the scenario they are made of (`members`, e.g. `4 + 5 + 7 + 9`), and
  the name and colour of their largest member.
- **Candidates** (rule 5): per final stratum the `site_selection$candidates`
  (5) hexagons of its core closest to its centre in the feature space;
  rank 1 is the typical hexagon of the core. With the position (centre of
  the hexagon in WGS 84) and the state.
- **Representativeness** of the final strata, with the yardsticks of the
  scorecard (`strata_yardsticks()`, shared with it):
  - what each final stratum stands for: its area (share of the arable
    land, area of its hexagons), the median of each site property in its
    unit with the mean normal score (0: German median), and its crop
    shares against Germany;
  - how much of the site and crop differences between the hexagons the
    final strata capture, against the strata of the scenario before the
    merges and a geographic baseline with the same k;
  - how well the typical sites (rank 1), weighted by the arable share of
    their strata, reproduce the German mean of each site property and crop
    share, against as many hexagons drawn at random
    (`site_selection$random_sites`, 200 draws): the distance of their
    mean from the German mean against the mean and the middle 80% of the
    distances of the random draws. Without the properties of
    `site_selection$representativeness_exclude` (eastness and northness:
    the slope aspect averaged over a hexagon is close to 0 everywhere, so
    the spread between the hexagons is tiny and small differences read as
    many standard deviations; dropped after the full run);
  - every candidate as the typical site of its stratum
    (`selection_candidate_sites.csv`, selection-candidates plot): the
    difference of its hexagon from the German mean per property and crop,
    and the difference of the typical sites if it replaced the rank 1 of
    its stratum, the other strata kept (the weighted mean shifts by the
    weight of the stratum times the change). It shows which site pulls the
    mean away from Germany and whether a lower-ranked candidate, farther
    from the centre of its stratum, would be a better sample of Germany:
    a trade-off between typicality for the stratum and representativeness
    for Germany that the pipeline shows but does not decide (rank 1 stays
    the typical site).
- Outputs in `results/selection/`, plots in `plots/10_site_selection/`
  (merge steps, with a row per stratum of the scenario in every step and an
  arrow from the stratum merged to the one it joins; final strata with
  their core and candidates; profiles; representativeness; the
  candidates as typical sites; the merges also as a Sankey diagram, a
  column per step with the strata as boxes by their arable share and the
  flows in the colour of the stratum of the scenario they come from). The result
  checks test the final strata (core share, stability) and warn when more
  than half of the strata are merged away
  (`checks$selection_merged_share`).

## Consequences

On the test sample (sandy-loamy-apart, 9 strata, 10 bootstrap resamples, 3
method variants):

- Four merges: 8 (core 0) into 6; 4 (0.40) into 9; 4 + 9 (0.45) into 7;
  5 (0.49) into 4 + 7 + 9. Five final strata remain, with core shares
  0.51–0.83 and stabilities 0.56–0.82.
- The merges cascade: a stratum below the limit that joins a neighbour can
  pull it below the limit too (4 + 9 at 0.45), and the next weak stratum
  then joins the grown stratum. On the sample one final stratum
  (A, loamy, 4 + 5 + 7 + 9) holds 44 % of the arable land. A large stratum
  is a stratum without a stable inner boundary for the methods, not
  necessarily a homogeneous one; for a proportional allocation it gets
  more than one site, which its candidates (spread over the core) allow.
- The merges cost representativeness: on the sample the strata of the
  scenario (k = 9) capture 0.43 of the site and 0.41 of the crop
  differences between the hexagons, the five final strata 0.26 and 0.32,
  against 0.27 and 0.14 for five compact regions. For the crop mix the
  final strata stay well above the geographic baseline, for the site
  properties they fall to it: what the merged strata kept apart were
  mainly site differences that the method variants do not reproduce. The
  typical sites, weighted by their strata, reproduce the German mean of
  most properties and crops within a quarter of a standard deviation
  (random sites: about a third on average), but not the terrain position
  (−0.88) and the CEC (−0.55) on the sample: with one site per stratum,
  a large merged stratum is represented by a single hexagon. A choice
  between robustness (merging) and representativeness (more strata, or
  more sites in large strata) remains, and the plots show both.
- The sensitivity to `core_min` on the sample: 8 final strata for 0.30–0.40,
  6 for 0.45, 5 for 0.50, 3 for 0.55–0.60 and 2 for 0.65–0.70. The final
  strata hinge on the exact threshold: around 0.5 several strata lie
  just above or below it (5 at 0.49, 2 and 6 + 8 at 0.51). The result
  check flags this; the choice of the threshold then has to be argued
  from the purpose (how many sites, how robust each must be), with the
  plot showing what each value gives. What does not change: the sandy
  strata 1 and 3 stay apart from the loamy ones up to 0.60, and the
  loamy strata 4, 5, 7 and 9 are the first to merge.
On the full run (sandy-loamy-apart with the split by the share of the
arable land of ADR 24: k = 10, 4 sandy + 6 loamy strata):

- Six final strata: 1 + 4 (sandy, core 0.53), 2 (sandy, 0.66), 3 (sandy,
  0.89), 5 (0.72), 6 + 9 (0.64) and 7 + 8 + 10 (0.81); three sandy and
  three loamy, the sandy ones 40 % of the arable land.
- The sensitivity to `core_min`: 8 final strata for 0.30–0.35, 7 at 0.40,
  6 for 0.45–0.50, 5 for 0.55–0.60 and 4 for 0.65–0.70. The chosen 0.5 lies
  at the upper edge of its range: the sandy stratum 1 + 4 (0.53) joins 2
  at 0.55 (1 + 2 + 4, 0.85 together), and the result check warns. The
  loamy strata are the same from 0.40 to 0.60; from 0.65 on 5 joins
  6 + 9. So what hinges on the threshold is whether the sandy land of the
  northeast (1, 2, 4) gets one site or two.
- In the scorecard the scenario now has the largest gain over the
  geographic baseline (+0.32: site 0.42, crop mix 0.46, stability 0.65),
  at the price of the lowest connectedness (0.76).
- The typical sites are closer to the German mean than the random draws
  for 22 of 25 properties and crops (without the slope aspect). The CEC
  is lower than in Germany again (about −0.6 standard deviations), mainly
  from the typical site of B (5, weight 0.20, −1.6); the rank-3 candidate
  of B (+0.7) would avoid it without being worse on the other properties
  and crops (22 of 25 as well).
- The first full run, with the fixed split (9 strata, 3 sandy + 6 loamy),
  gave five final strata stable for `core_min` 0.45–0.60, with two sandy
  final strata for about 40 % sandy land.
- Strata are only merged, never split or reclustered, so the final strata
  remain unions of the scenario's strata, and their profiles and crop mixes
  can be read from those of their members.
- Changing `site_selection_scenario` reruns the sensitivity (the
  expensive part) and the selection; changing `site_selection` reruns only
  the selection.

## Alternatives considered

- Merging all strata below the limit at once: merges too much, since
  merges change the core shares of the remaining strata.
- A smaller k for the scenario instead of merges: reclusters everything,
  so the strata, their stability and the sensitivity would have to be
  recomputed and judged again; merging keeps the strata of the chosen
  scenario and changes only the weak ones.
- Merging by geographic adjacency: the strata are not contiguous regions,
  and the tree of the strata is the neighbourhood the clustering itself
  defines.
