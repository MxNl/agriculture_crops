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
  - terrain: EU-DEM v1.1, 25 m (elevation); KIT raster, 100 m (distance to
    streams);
  - soil types and groundwater: BGR soil map 1:250 000 (BÜK250) polygons
    with the attribute database of the BÜK200 (Access; its tables
    `tblZuordnungGLE_BLE` and `tblProfile` exported as Excel files next to
    it). Each point gets the map unit of its polygon (`TKLE_NR`), which
    leads via the legend unit (`GEN_ID`) to the dominant soil (`BOF_NR` =
    1): its soil type (`BODTYP`, KA5, categorical), mean groundwater level
    (`MGW`, class mean in dm) and groundwater level class (`GWS`). The two
    tables are converted once to parquet. This replaces the BÜK1000 soil
    units (72 associations), too coarse for field-scale differences;
  - hydrology: BGR groundwater recharge and seepage rate (1 km / 250 m).
- Download what is missing or newer into `site_data_root`, in the folder
  structure of the fileshare, so the files can be moved there or the
  setting pointed at the fileshare; existing files are kept, never
  overwritten:
  - soil: SoilGrids 2.0 (250 m) sand, silt, clay (coarse to fine), pH,
    organic carbon, coarse fragments, bulk density and cation exchange
    capacity, depth-weighted mean of 0–30 cm (the topsoil, the plough
    layer);
  - soil quality: Müncheberg Soil Quality Rating of the BGR (SQR1000, 250 m,
    0–102 points), the yield potential of arable soils; rated on cropland
    only (CORINE 2006), so points outside it have no value;
  - hydrogeology: HÜK250 v1.0.3 (newer than the HÜK200 v3 on the
    fileshare): the polygon of each point, and from its attributes the
    consolidation (loose or solid rock), geochemical rock type (silicate,
    carbonate, ...), permeability class and cavity type (pores, fissures,
    karst) of the upper aquifer, as categorical variables;
  - climate: DWD multi-annual grids 1991–2020 (1 km; the fileshare holds
    the normals up to 1981–2010 only). Besides annual values (mean
    temperature, precipitation, climatic water balance, frost and hot days,
    global radiation, begin and end of the vegetation period), the seasons
    that matter for arable crops, summed from monthly grids: precipitation
    at the sowing of winter crops (Sep–Oct) and spring crops (Mar–Apr), in
    winter (Dec–Feb), during the main growth of cereals (Apr–Jul) and the
    summer of maize and sugar beet (Jun–Aug), and the climatic water
    balance of the last two. Annual sums hide the seasonal distribution: a
    wet winter does not help a crop in a dry spring. Growing degree days
    (Apr–Oct, base 5 °C) are approximated from the monthly mean
    temperatures. The grids get the 7-parameter DHDN datum shift
    (EPSG:31467 cannot be transformed without a PROJ grid file);
  - terrain derivatives of the European DTM, Hengl & Parente (2021, Zenodo
    4495449): slope, northness, eastness (30 m), topographic wetness index
    (50 m; replaces the 100 m KIT index), topographic position index and
    valley bottom flatness (100 m). Each European layer is downloaded,
    cropped to Germany and deleted; reading only the window over HTTP is
    limited by the number of requests and takes far longer. Stored values
    are scaled integers (slope ×2, northness/eastness 0–200 for −1 to 1,
    wetness ×10, position and valley flatness ×100); the scales are inferred
    from the value ranges and the dataset description.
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
- Geomorpho90m (Amatulli et al. 2020, 90 m) for terrain derivatives: the
  European derivatives are finer (30–100 m) and derived from a European DTM
  that matches the EU-DEM elevation; Geomorpho90m would only add curvature
  measures, which matter little at the scale of the soil and climate data.
- The 1 km terrain variables of Amatulli et al. (2018) on the fileshare: too
  coarse for fields.
