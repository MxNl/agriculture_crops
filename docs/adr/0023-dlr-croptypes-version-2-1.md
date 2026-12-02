# 23. DLR CropTypes version 2.1 with 2025

- Status: accepted (supersedes the version in ADR 1)
- Date: 2026-12-02
- Code: `R/croptypes.R`, `R/functions.R`, `definitions.yml`

## Context

DLR published version 2.1 of the CropTypes maps of Germany, covering
2017–2025. According to its readme it relies on more LPIS-based training
and validation samples (20,000 per class) than version 2.0; method, input
data, classes, class codes, resolution (10 m) and projection (EPSG:32632)
are unchanged.

## Decision

- Use version 2.1 for all years (`CROPTYPES_DE_P1Y_<year>_V021`, legend
  `LEGEND_CropTypes_v21.txt`) and add 2025 to `years`.
- Grid plot rows 2017, 2021, 2025; change periods 2017–2020 vs 2021–2025
  (four vs five years; the change maps compare mean shares, so the periods
  need not be equally long).
- The reprojected maps get the version in their file names, so the
  version 2.0 files are not reused; they can be deleted once version 2.1 has
  run through.

## Consequences

- Every result is recomputed: pixel counts, change statistics, field
  crops, site sample and everything built on it.
- Results of version 2.0 and 2.1 differ slightly for the same year (more
  training data), not only by the added year.
