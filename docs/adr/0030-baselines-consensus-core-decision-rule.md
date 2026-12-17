# 30. Choosing a scenario: baselines, consensus core and a decision rule

- Status: accepted, amended after the first full run (see Amendment):
  the consensus core counts the method variants only
- Date: 2026-12-15
- Code: `R/strata_scorecard.R` (baselines, regionalisations),
  `R/site_strata_sensitivity.R` (consensus core, variant `forest-weights`,
  design variants), `R/site_selection.R` (rules 4 and 5, ADR 31),
  `R/result_checks.R` (checks of the final strata),
  `R/strata_export.R` (`consensus_core`, `consensus_core_share`);
  `site_strata_scorecard_random`, `site_strata_sensitivity$consensus_share`,
  `site_strata_sensitivity$variants[]$design`, `site_selection_scenario`,
  `site_selection$core_min`, `site_regions_k` in `definitions.yml`

## Context

The scorecard (ADR 28) compares the scenarios with each other, but not
with what any partition of the same size would give: "0.40 of the site
variance captured" has no reference. The bootstrap and the sensitivity
analysis (ADR 24) show how much the strata move, but not where a field
site can be placed regardless of these moves. The site conditions change
gradually, so there is no "true" partition to find; a choice is sound if
it beats simple alternatives, does not hinge on arbitrary choices of the
method, and is made by a rule fixed before the result is known.

For a stratified selection every partition that covers the arable land is
statistically valid (no bias); better strata only make it more efficient.
A share c of a variable's variance between the strata makes a stratified
selection about 1 / (1 − c) times as efficient as sites chosen at random.

## Decision

- **Baselines in the scorecard**, each with the same k as the scenario:
  - geographic: k-means on the hexagon centres, compact regions that know
    nothing of the data;
  - random: the mean of `site_strata_scorecard_random` (20) random
    partitions, what k strata capture by chance;
  - the existing regionalisations (soil-climate regions, CEPI regions,
    where compared) and the site regions of this project (k-means of the
    arable points on their site properties, `site_regions_k`; each hexagon
    in the region of most of its arable land) as further rows, with the
    baselines at their number of regions.
  The scorecard marks the baselines on each bar and sorts the rows by the
  gain over the geographic baseline (value minus baseline), summed over
  site properties and crop mix, the yardsticks of rule 1 below (the
  pesticide load needs the PAPA data and is the target of one scenario,
  the regionalisations have no bootstrap stability); the gain rather than
  the value, as more strata capture more by themselves. Each captured
  share shows its gain in brackets, e.g. 0.43 (+0.11). Connectedness was
  first summed in as well and is now left out of the sort: rule 1 does not
  use it, and compact regions are connected by construction, so its gain
  is a near-constant penalty that only shuffles rows a few hundredths
  apart (a trade-off for rule 2, not a ranking). The scenario of the site
  selection (`site_selection_scenario`) is marked on its row: gains a few
  hundredths apart do not rank the scenarios, and among those close at the
  top it was chosen by rule 2. The csv has the columns `geographic` and
  `random`.
- **Consensus core** of the base scenario of the sensitivity analysis
  (the chosen scenario, `site_selection_scenario`; before ADR 31
  `site_strata_sensitivity$base`): the
  hexagons stable in the bootstrap (hexagon stability ≥ 0.75) that keep
  their stratum in at least `consensus_share` (75 %) of the method
  variants (those without `design: true`, see Amendment; a
  variant's strata matched to the base stratum they overlap most; a
  hexagon keeps its stratum where most of its arable points do). Map and
  share per stratum in `plots/09_strata/strata-consensus_<base>.png`,
  `results/strata/sensitivity/sensitivity_consensus.parquet`, and the
  column `consensus_core` of the export. The sensitivity now also
  recomputes scenarios with sandy and loamy apart as such.
- **Variant `forest-weights`**: the predictor weights from the permutation
  importance of the forests instead of the |SHAP| of the GAMs. The forest
  explains the crops slightly better (R² +0.01–0.06, potatoes +0.12), but
  its permutation importance is less clean with correlated predictors;
  the variant shows whether the choice of model moves the strata.
- **Decision rule** (accepted; amended once after the first full run, see
  Amendment, and not changed again):
  1. The scenario captures clearly more than the geographic baseline with
     the same k for the site properties and the crop mix, and gains at
     least as much over its baseline as the soil-climate and CEPI regions
     over theirs (more regions capture more by themselves, so the shares
     are not compared directly).
  2. Among the scenarios that pass 1: the one that does well on all
     yardsticks of the scorecard; a trade-off is stated.
  3. No stratum used for a site has a bootstrap stability < 0.5.
  4. Every stratum used for a site has at least `site_selection$core_min`
     (50 %; before ADR 31 `checks$consensus_core_min`) of its arable land
     in the consensus core; a stratum below is merged with its neighbour in
     the tree rather than given a site of its own (done by the pipeline
     since ADR 31).
  5. Field sites are placed in the consensus core, preferably near the
     typical hexagon (medoid) of the stratum (candidates since ADR 31).

## Consequences

On the test sample (models of the 10 crops; stand-ins for the soil-climate
and CEPI regions):

- Baselines: the scenarios capture 0.36–0.40 of the site variance against
  0.27–0.32 for the geographic baseline with the same k, and 0.25–0.40 of
  the crop mix against 0.14–0.21; random partitions capture almost
  nothing (< 0.01). The gain lies mainly in the crop mix: compact regions
  already capture much of the site properties, as these change gradually.
  The stand-in regionalisations stay below their geographic baselines
  (soil-climate stand-in, 38 regions: site 0.47 against 0.51; CEPI
  stand-in, 7 regions: 0.28 against 0.32).
- Consensus core: base sandy-loamy-apart (3 variants) 14–95 % of a
  stratum's arable land in the core, two of the seven strata below 50 %;
  base top-crops (10 variants) 0–92 %, one stratum (4 % of the arable
  land, bootstrap stability 0.33) without any core.
- Forest weights: adjusted Rand index 0.60 (sandy-loamy-apart) and 0.53
  (top-crops) against the base, in the range of the other variants
  (0.45–0.68). The choice of model moves the strata about as much as the
  other choices of the method, not more.

- The choice can be justified against simple alternatives and the
  existing regionalisations, and the sites do not depend on the choices
  of the method (predictor weights, hexagon size, sample, clustering
  method, model).
- All checks are internal: the strata are tested with the data they are
  built from. An independent check against a variable not used in the
  strata (e.g. pesticide findings in groundwater monitoring, or the
  leaching vulnerability from a FOCUS-type model per stratum) remains the
  strongest evidence and is a later step.

## Amendment after the first full run (2026-12-15)

The rule was changed after its first result was seen; this is recorded
here so the choice can be judged with that in mind.

On the full data (base top-crops, 10 variants) four of the eight strata
had less than 50 % of their arable land in the consensus core (33 %,
40 %, 40 %, 0 %), so rule 4 would have left four or five strata. The
variants that moved the strata most were those that change *what* is
clustered: the crop weight (adjusted Rand index 0.38 at 30 %, 0.43 at
70 %) and the period of the crop mix (0.56, 0.52); the variants that
change *how* (weights from the forest 0.65, hexagon size 0.57 and 0.46,
half of the points 0.71, k-means 0.62, site properties weighted equally
0.51) moved them less. A stratum that reacts to a different crop weight
or period follows a deliberate change of the target, not an arbitrary
choice of the method.

- Variants with `design: true` (crop weight, period) are shown in the
  sensitivity plot, marked "(design)", but do not count for the
  consensus core; the core needs agreement in 75 % of the method
  variants. The crop weight and the period are fixed once for the
  scenario and stated with it.
- The base of the sensitivity is set to sandy-loamy-apart, the scenario
  that rules 1 and 2 favour on the full data (best for the crop mix 0.43,
  site properties 0.41, stability 0.64; trade-off: the lowest connectedness, 0.80).
- The thresholds (stability 0.75, agreement 75 %, core 50 %) are
  unchanged and are not changed again after this run.
