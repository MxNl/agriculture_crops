# 21. Non-site drivers: processing plants, biogas plants, livestock

- Status: accepted
- Date: 2026-12-01
- Code: `R/site_drivers.R`, `R/remote_zip.R`

## Context

Where a crop is grown depends not only on the site: sugar beet and starch
potatoes are grown within reach of their factories, silage maize around
biogas plants and in livestock regions. Without these drivers, models and
strata would attribute their effect to site properties that happen to
correlate. The residual maps (ADR 20) show where crops are grown more than
their sites suggest.

## Decision

- Districts and municipalities: BKG VG250 (land areas), for the fallback
  location of biogas units and the livestock data per district.
- Biogas plants: the full export of the Marktstammdatenregister (MaStR),
  the units with main fuel "Biogas" in operation (not biomethane from the
  grid, sewage, landfill gas or wood) with their gross capacity; units
  without coordinates (about 2 %) at the centre of their municipality.
  Only the two needed files are read from the 3+ GB export, by HTTP range
  requests (`R/remote_zip.R`, a few MB instead of the archive; no 4 GB limit).
- Processing plants: OpenStreetMap, Germany extract of Geofabrik (the
  Europe file on the fileshare is from 2020). Sugar and starch factories by
  names and tags (Zucker, Suiker, sugar, Cosun; Stärke, starch, Avebe),
  industrial features only; features of a type within 2 km are one plant.
- Variables per sample point (group "agriculture"): distance to the nearest
  sugar and starch factory (km, straight line) and the biogas capacity
  within `driver_radius_km` (10 km; 1 km grid, circular moving sum).
- The drivers are profiled and ranked like site properties (profiles, rank
  grid; not in the bivariate maps), but are not part of the site scores, so the site
  regions and the expected crop shares of the residual maps stay site-only.
- Livestock units (GV) per ha of farmland (LF) of the district of each
  point, from table 41141-04-02-4 of the agricultural census 2020
  (Regionaldatenbank). The table is downloaded once by hand as CSV onto the
  fileshare: the API does not accept the guest account, and the data
  change only with the next census. District rows have a regional key of
  4–5 digits (the export drops the leading zero; padded to the 5-digit AGS
  of VG250); "-" means zero, "." unknown or secret.

## Consequences

- Straight-line distances ignore roads; for factories with catchments of
  50–100 km this is a minor error.
- OSM completeness: factories mapped without a name or tags that mention
  sugar or starch are missed; the extracted plants should be checked once
  against the known list of sugar factories (about 20 in Germany).
- The MaStR export changes daily; the newest file in the data folder is
  used, so a new export is read only after deleting the old file.
