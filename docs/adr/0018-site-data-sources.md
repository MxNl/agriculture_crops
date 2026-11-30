# 18. Site data: sources, resolution and storage

- Status: accepted
- Date: 2026-11-30
- Code: `R/site_data.R`; settings `fileshare_root`, `site_data_root`

## Context

The site profiles (ADR 17) need soil, terrain, climate and hydrology data
for all of Germany. Much of it is on the institute's fileshare already;
missing or newer data has to be downloaded without storing data twice. The
site data differ in resolution and map scale.

## Decision

- Read data on the fileshare in place (`fileshare_root`, read only):
  - soil: BGR maps 1:1 000 000 as 250 m rasters (available water capacity
    of the root zone, field capacity, effective root zone depth);
  - terrain: EU-DEM v1.1, 25 m (elevation); KIT rasters, 100 m (topographic
    wetness index, distance to streams);
  - hydrology: BGR groundwater recharge and seepage rate (1 km / 250 m).
- Download what is missing or newer into `site_data_root`, in the folder
  structure of the fileshare, so the files can be moved there or the
  setting pointed at the fileshare; existing files are kept, never
  overwritten:
  - soil: SoilGrids 2.0 (250 m) clay, sand, silt, pH, organic carbon and
    coarse fragments, depth-weighted mean of 0–30 cm (the topsoil, the
    plough layer);
  - climate: DWD multi-annual grids 1991–2020 (1 km; the fileshare holds
    the normals up to 1981–2010 only): mean temperature, precipitation,
    climatic water balance, frost days.
- Read every variable at each sample point at its own resolution (nearest
  cell, the points projected into the raster's CRS); no common grid.

## Consequences

- No data stored twice; newer data are added next to the old ones.
- The resolution differs by variable: terrain resolves differences between
  fields, climate (1 km) and the BGR soil maps (1:1 000 000) mainly
  between regions. Soil effects are therefore weakened compared to
  terrain and climate; SoilGrids (250 m) is finer, but modelled.
- The values of SoilGrids are model predictions with local uncertainty;
  they describe typical soils of an area rather than the soil of a field.

## Alternatives considered

- BÜK200 / BÜK250 soil types: categorical and of similar scale; can be
  added as a categorical variable.
- Geomorpho90m (90 m) for terrain derivatives: planned; the European 30 m
  derivatives of Hengl & Parente (2021) are an alternative at finer
  resolution (open question).
