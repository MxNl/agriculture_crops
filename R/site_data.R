# Site properties of the sampled pixels (R/site_sample.R): soil, terrain,
# climate and hydrology, read at each point at their own resolution.
#
# The data are partly on the fileshare (fileshare_root in definitions.yml,
# read in place) and partly downloaded (into site_data_root, in the folder
# structure of the fileshare, so they can be stored there; files that exist
# are kept). site_variables() lists all variables with their source.
#
# - target site_layer: one prepared raster per downloaded variable
# - target site_values: per variable the values at all sample points,
#   results/site_values/<variable>.parquet (point, value)
# - target site_table: all variables per point, results/site_table.parquet

# variables ----------------------------------------------------------------------

# name, group, label (with unit), source ("share": a raster on the fileshare,
# path relative to fileshare_root; "download": prepared by
# prepare_site_layer(), path relative to site_data_root), and scale and
# offset to convert the stored values to the unit of the label
# (value = stored * scale + offset). Categorical variables are polygon maps
# whose attribute `field` holds the class of a point
site_variables <- function() {
  terrain <- "digital_elevation_model_derived_products/europe/time_invariant/raster/hengl_parente_2021/data"
  tribble(
    ~name, ~group, ~label, ~source, ~path, ~scale,
    # soil: BGR maps 1:1 000 000 as 250 m rasters (fileshare)
    "awc_rootzone", "soil", "Available water capacity, root zone (mm)", "share",
    "soil_field_capacity_effective/germany/time_invariant/raster/field_capacity/data/NFKWe1000_250.tif", 1,
    "field_capacity", "soil", "Field capacity, 0-10 dm (mm)", "share",
    "soil_field_capacity/germany/time_invariant/raster/field_capacity/data/FK10dm1000_250.tif", 1,
    "rootzone_depth", "soil", "Effective root zone depth (dm)", "share",
    "soil_root_zone_depth_effective/germany/time_invariant/raster/root_zone_depth_effective/data/we1000_250.tif", 1,
    # soil: SoilGrids 2.0, 250 m, mean of 0-30 cm (download)
    # texture from coarse to fine
    "sand", "soil", "Sand, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/sand_0-30cm_mean.tif", 0.1,
    "silt", "soil", "Silt, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/silt_0-30cm_mean.tif", 0.1,
    "clay", "soil", "Clay, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/clay_0-30cm_mean.tif", 0.1,
    "ph", "soil", "pH (H2O), 0-30 cm", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/phh2o_0-30cm_mean.tif", 0.1,
    "soc", "soil", "Organic carbon, 0-30 cm (g/kg)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/soc_0-30cm_mean.tif", 0.1,
    "coarse_fragments", "soil", "Coarse fragments, 0-30 cm (vol. %)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/cfvo_0-30cm_mean.tif", 0.1,
    "bulk_density", "soil", "Bulk density, 0-30 cm (g/cm\u00B3)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/bdod_0-30cm_mean.tif", 0.01,
    "cec", "soil", "Cation exchange capacity, 0-30 cm (cmol(c)/kg)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/cec_0-30cm_mean.tif", 0.1,
    # yield potential of arable soils: Muencheberg Soil Quality Rating, BGR
    # 1:1 000 000, 250 m (download)
    "soil_quality", "soil", "Soil quality rating (SQR, 0-102)", "download",
    "soil_quality_rating/germany/time_invariant/raster/sqr1000/data/sqr1000_250_v10.tif", 1,
    # terrain: EU-DEM 25 m (fileshare), KIT 100 m (fileshare)
    "elevation", "terrain", "Elevation (m)", "share",
    "digital_elevation_model/germany/time_invariant/gridded_grid/eudem/data", 1,
    # terrain: derivatives of the European DTM, Hengl & Parente (2021),
    # 30-100 m (download; stored scaled to integers)
    "slope", "terrain", "Slope (%)", "download",
    file.path(terrain, "slope_percent_30m_germany.tif"), 0.5,
    "northness", "terrain", "Northness (-1 south to 1 north)", "download",
    file.path(terrain, "northness_30m_germany.tif"), 0.01,
    "eastness", "terrain", "Eastness (-1 west to 1 east)", "download",
    file.path(terrain, "easterness_30m_germany.tif"), 0.01,
    "wetness_index", "terrain", "Topographic wetness index", "download",
    file.path(terrain, "topidx_50m_germany.tif"), 0.1,
    "terrain_position", "terrain", "Topographic position index (+ ridge, - hollow)", "download",
    file.path(terrain, "tpi_100m_germany.tif"), 0.01,
    "valley_bottom", "terrain", "Valley bottom flatness (MRVBF)", "download",
    file.path(terrain, "vbf_100m_germany.tif"), 0.01,
    "stream_distance", "terrain", "Distance to streams (m)", "share",
    "kit_raster/raster/stream_dist.tif", 1,
    # climate: DWD normals 1991-2020, 1 km (download); the year, and the
    # seasons that matter for arable crops: sowing of winter crops (Sep-Oct)
    # and of spring crops (Mar-Apr), the main growth of cereals (Apr-Jul),
    # the summer of the late crops maize and sugar beet (Jun-Aug), winter
    "temperature", "climate", "Mean air temperature (\u00B0C)", "download",
    "temperature/germany/longterm/gridded/dwd/data/air_temp_mean_1991-2020_17.tif", 0.1,
    "growing_degree_days", "climate", "Growing degree days, Apr-Oct, base 5 \u00B0C (\u00B0C d)", "download",
    "temperature/germany/longterm/gridded/dwd/data/growing_degree_days_04-10_1991-2020.tif", 1,
    "frost_days", "climate", "Frost days (days/year)", "download",
    "frost_days/germany/longterm/gridded/dwd/data/frost_days_1991-2020_17.tif", 1,
    "hot_days", "climate", "Hot days, max. \u2265 30 \u00B0C (days/year)", "download",
    "hot_days/germany/longterm/gridded/dwd/data/hot_days_1991-2020_17.tif", 1,
    "vegetation_begin", "climate", "Begin of the vegetation period (day of year)", "download",
    "vegetation_period/germany/longterm/gridded/dwd/data/vegetation_begin_1992-2020.tif", 1,
    "vegetation_end", "climate", "End of the vegetation period (day of year)", "download",
    "vegetation_period/germany/longterm/gridded/dwd/data/vegetation_end_1992-2020.tif", 1,
    "radiation", "climate", "Global radiation (kWh/m\u00B2/year)", "download",
    "radiation_global/germany/longterm/gridded/dwd/data/radiation_global_1991-2020.tif", 1,
    "precipitation", "climate", "Precipitation (mm/year)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_1991-2020_17.tif", 1,
    "precipitation_sowing_autumn", "climate", "Precipitation, Sep-Oct (mm)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_09-10_1991-2020.tif", 1,
    "precipitation_winter", "climate", "Precipitation, Dec-Feb (mm)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_12-02_1991-2020.tif", 1,
    "precipitation_sowing_spring", "climate", "Precipitation, Mar-Apr (mm)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_03-04_1991-2020.tif", 1,
    "precipitation_growth", "climate", "Precipitation, Apr-Jul (mm)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_04-07_1991-2020.tif", 1,
    "precipitation_summer", "climate", "Precipitation, Jun-Aug (mm)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_06-08_1991-2020.tif", 1,
    "water_balance", "climate", "Climatic water balance (mm/year)", "download",
    "water_balance/germany/longterm/gridded/dwd/data/water_balance_1991-2020_17.tif", 1,
    "water_balance_growth", "climate", "Climatic water balance, Apr-Jul (mm)", "download",
    "water_balance/germany/longterm/gridded/dwd/data/water_balance_04-07_1991-2020.tif", 1,
    "water_balance_summer", "climate", "Climatic water balance, Jun-Aug (mm)", "download",
    "water_balance/germany/longterm/gridded/dwd/data/water_balance_06-08_1991-2020.tif", 1,
    # hydrology: BGR 1:1 000 000 (fileshare)
    "recharge", "hydrology", "Groundwater recharge (mm/year)", "share",
    "groundwater_recharge/germany/nearly_time_invariant/raster/bgr/data/GWN1000__3034_v1_raster1.tif", 1,
    "seepage", "hydrology", "Seepage rate (mm/year)", "share",
    "seepage_rate/germany/nearly_time_invariant/raster/bgr/data/swr1000_250.tif", 1,
    # hydrogeological map 1:250 000, HUEK250 v1.0.3 (download; newer than the
    # HUEK200 v3 on the fileshare): the polygon of a point (OBJECTID), and
    # attributes of its uppermost hydrogeological unit
    "huek250_unit", "hydrology", "Hydrogeological unit (H\u00DCK250)", "download",
    "hydrogeological_map/germany/time_invariant/shape/huek250_bgr/data/huek250__25832_v103_poly.shp", 1,
    "rock_consolidation", "hydrology", "Rock consolidation (H\u00DCK250)", "attribute", NA, 1,
    "rock_geochemistry", "hydrology", "Geochemical rock type (H\u00DCK250)", "attribute", NA, 1,
    "aquifer_permeability", "hydrology", "Permeability of the upper aquifer, m/s (H\u00DCK250)", "attribute", NA, 1,
    "aquifer_cavity", "hydrology", "Cavity type of the upper aquifer (H\u00DCK250)", "attribute", NA, 1,
    # map units of the BGR soil map 1:250 000 (fileshare): the key TKLE_NR of
    # the polygon of a point, for the attributes of the BUEK200 database
    "buek250_unit", "soil", "Map unit (B\u00DCK250)", "share",
    "soil_type/germany/time_invariant/shape/buek250/data/buek250_mg_utm_v55.shp", 1,
    # derived from the BUEK200 database via buek250_unit (derive_buek200()):
    # attributes of the dominant soil (Leitboden) of the map unit
    "soil_type", "soil", "Soil type (B\u00DCK200, dominant soil)", "buek200", NA, 1,
    "groundwater_level", "hydrology", "Mean groundwater level (dm below surface)", "buek200", NA, 1,
    "groundwater_class", "hydrology", "Groundwater level class (B\u00DCK200)", "buek200", NA, 1,
    # non-site drivers (R/site_drivers.R): processing plants (OSM), biogas
    # plants (MaStR)
    "sugar_factory_distance", "agriculture", "Distance to a sugar factory (km)", "driver", NA, 1,
    "starch_factory_distance", "agriculture", "Distance to a starch factory (km)", "driver", NA, 1,
    "biogas_capacity", "agriculture", "Biogas capacity within 10 km (kW)", "driver", NA, 1,
    "livestock_density", "agriculture", "Livestock units per ha farmland (district, 2020)", "driver", NA, 1
  ) |>
    mutate(
      # northness and eastness are stored as 0-200 for -1 to 1
      offset = if_else(name %in% c("northness", "eastness"), -1, 0),
      # key: a polygon attribute that is not analysed itself, only joined
      type = case_when(
        name %in% c("buek250_unit", "huek250_unit") ~ "key",
        source %in% c("buek200", "attribute") & name != "groundwater_level" ~ "categorical",
        .default = "numeric"
      ),
      # the polygon attribute of a key, or of an attribute variable
      field = unname(c(
        buek250_unit = "TKLE_NR", huek250_unit = "OBJECTID",
        rock_consolidation = "VF_bez", rock_geochemistry = "GC_bez",
        aquifer_permeability = "kf_bez", aquifer_cavity = "HA_bez"
      )[name]),
      # attribute variables: the key variable whose polygons hold them
      key = if_else(source == "attribute", "huek250_unit", NA_character_),
      short = coalesce(unname(site_short_names[name]), name),
      # CRS of layers whose file has none or a wrong one
      crs = if_else(name == "recharge", "EPSG:3034", NA_character_)
    )
}

# short names for compact charts (rank grid, region profiles)
site_short_names <- c(
  awc_rootzone = "AWC root zone", field_capacity = "Field capacity",
  rootzone_depth = "Root zone depth", sand = "Sand", silt = "Silt", clay = "Clay",
  ph = "pH", soc = "Organic carbon", coarse_fragments = "Coarse fragments",
  bulk_density = "Bulk density", cec = "CEC", soil_quality = "Soil quality",
  soil_type = "Soil", elevation = "Elevation", slope = "Slope",
  northness = "Northness", eastness = "Eastness", wetness_index = "Wetness index",
  terrain_position = "Terrain position", valley_bottom = "Valley bottom",
  stream_distance = "Stream distance", temperature = "Temperature",
  growing_degree_days = "Growing degree days", frost_days = "Frost days", hot_days = "Hot days",
  vegetation_begin = "Veg. period begin", vegetation_end = "Veg. period end",
  radiation = "Radiation", precipitation = "Precip. year",
  precipitation_sowing_autumn = "Precip. Sep\u2013Oct",
  precipitation_winter = "Precip. Dec\u2013Feb",
  precipitation_sowing_spring = "Precip. Mar\u2013Apr",
  precipitation_growth = "Precip. Apr\u2013Jul",
  precipitation_summer = "Precip. Jun\u2013Aug", water_balance = "Water bal. year",
  water_balance_growth = "Water bal. Apr\u2013Jul",
  water_balance_summer = "Water bal. Jun\u2013Aug", recharge = "GW recharge",
  seepage = "Seepage", groundwater_level = "GW depth", groundwater_class = "GW class",
  rock_consolidation = "Rock", rock_geochemistry = "Rock chemistry",
  aquifer_permeability = "Permeability", aquifer_cavity = "Aquifer",
  sugar_factory_distance = "Sugar factory dist.", starch_factory_distance = "Starch factory dist.",
  biogas_capacity = "Biogas nearby", livestock_density = "Livestock density"
)

# the variables read from a layer (all but the derived ones)
site_layer_variables <- function(variables) {
  variables |> filter(!source %in% c("buek200", "attribute", "driver"))
}

# full path of a variable's raster
site_layer_path <- function(variable, definitions) {
  root <- if (variable$source == "share") definitions$fileshare_root else definitions$site_data_root
  file.path(root, variable$path)
}

# preparation of downloaded variables ---------------------------------------------

# Germany with a margin (5.5-15.5 E, 47-55.2 N), in the CRS of a raster
germany_window <- function(crs) {
  ext(5.5, 15.5, 47, 55.2) |>
    as.polygons(crs = "EPSG:4326") |>
    project(crs) |>
    ext()
}

# SoilGrids 2.0: the Germany window of the depths 0-5, 5-15 and 15-30 cm,
# averaged weighted by depth (stored values, as in SoilGrids; scale converts)
prepare_soilgrids <- function(property, path_out, crs_reference) {
  url <- "/vsicurl/https://files.isric.org/soilgrids/latest/data"
  # the Germany window reads many tiles over HTTP; retry dropped reads
  setGDALconfig("GDAL_HTTP_MAX_RETRY", "5")
  setGDALconfig("GDAL_HTTP_RETRY_DELAY", "3")
  depths <- c("0-5cm" = 5, "5-15cm" = 10, "15-30cm" = 15)
  layers <- map(names(depths), \(d) {
    r <- rast(str_glue("{url}/{property}/{property}_{d}_mean.vrt"))
    crop(r, germany_window(crs(r)))
  })
  mean_0_30 <- reduce(map2(layers, depths, `*`), `+`) / sum(depths)
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  # to the reference CRS at the SoilGrids resolution
  project(
    mean_0_30, str_c("EPSG:", crs_reference), res = 250, method = "bilinear",
    filename = path_out, overwrite = TRUE, gdal = "COMPRESS=DEFLATE"
  )
  path_out
}

# DWD multi-annual grids (1 km, ASCII grid in Gauss-Krueger zone 3,
# EPSG:31467; gzipped or zipped), stored as GeoTIFF. Several files (months)
# are combined: "sum" (precipitation, water balance of a season) or "gdd"
# (growing degree days from monthly mean temperatures in 0.1 degC: per month
# max(T - 5, 0) * days, an approximation of the daily sum)
prepare_dwd <- function(files, path_out, combine = c("sum", "gdd")) {
  combine <- match.arg(combine)
  base <- "https://opendata.dwd.de/climate_environment/CDC/grids_germany/multi_annual"
  grids <- map(files, \(file) {
    path_dl <- tempfile(fileext = str_c(".", tools::file_ext(file)))
    status <- curl::multi_download(str_c(base, "/", file), path_dl, progress = FALSE)
    if (!status$success) stop("Download failed: ", file)
    if (str_ends(file, "\\.zip")) {
      # zipped grids (radiation) start with a text header before the ASCII
      # grid: dropped, the grid written to a plain .asc
      lines <- read_lines(unz(path_dl, str_replace(basename(file), "\\.zip$", ".asc")))
      path_asc <- tempfile(fileext = ".asc")
      write_lines(lines[seq(str_which(lines, "^NCOLS")[1], length(lines))], path_asc)
      r <- rast(path_asc) * 1
      unlink(path_asc)
    } else {
      # GDAL reads the gzipped grid directly
      r <- rast(str_c("/vsigzip/", path_dl))
    }
    # Gauss-Krueger zone 3 (EPSG:31467) with the standard 7-parameter DHDN
    # datum shift: needs no PROJ grid file (without one EPSG:31467 cannot be
    # transformed) and is accurate to a few metres, well below the 1 km cells
    crs(r) <- str_c(
      "+proj=tmerc +lat_0=0 +lon_0=9 +k=1 +x_0=3500000 +y_0=0 +ellps=bessel ",
      "+towgs84=598.1,73.7,418.2,0.202,0.045,-2.455,6.7 +units=m +no_defs"
    )
    # in memory, so the downloaded file can be deleted
    r <- classify(r, cbind(-999, NA)) * 1
    unlink(path_dl)
    r
  })
  r <- if (combine == "sum") {
    reduce(grids, `+`)
  } else {
    days <- c(31, 28.25, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
    months <- as.integer(str_extract(files, "(?<=_)\\d{2}(?=\\.asc)"))
    reduce(map2(grids, days[months], \(g, d) max(g / 10 - 5, 0) * d), `+`)
  }
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  writeRaster(r, path_out, overwrite = TRUE, gdal = "COMPRESS=DEFLATE")
  path_out
}

# a zipped BGR dataset (download.bgr.de): the files of the layer (all files
# named like path_out, e.g. .shp, .dbf, .shx, .prj) unpacked next to
# path_out
prepare_bgr_zip <- function(url, path_out) {
  path_zip <- tempfile(fileext = ".zip")
  on.exit(unlink(path_zip))
  status <- curl::multi_download(url, path_zip, progress = FALSE)
  if (!status$success) stop("Download failed: ", url)
  stem <- tools::file_path_sans_ext(basename(path_out))
  files <- unzip(path_zip, list = TRUE)$Name
  # names as latin1 for matching only (other files in the archives have
  # names in a DOS code page, invalid as UTF-8)
  names <- basename(iconv(files, from = "latin1", to = "UTF-8"))
  files <- files[str_starts(names, fixed(str_c(stem, ".")))]
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  unzip(path_zip, files = files, exdir = dirname(path_out), junkpaths = TRUE)
  if (!file.exists(path_out)) stop("Not in ", url, ": ", basename(path_out))
  path_out
}

# terrain derivatives of the European DTM (Hengl & Parente 2021, Zenodo
# 4495449): the European file is downloaded and cropped to Germany (EPSG:3035
# kept, the points are projected into it); reading only the window over HTTP
# takes much longer, as it is limited by the number of requests. The
# European file is deleted afterwards
prepare_hengl <- function(file, path_out) {
  url <- str_glue(
    "https://zenodo.org/records/4495449/files/",
    "{file}_0..0cm_2000..2018_eumap_epsg3035_v0.2.tif?download=1"
  )
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  # next to the output: the European file is large (up to 5.5 GB)
  path_europe <- str_c(path_out, ".europe.tif")
  on.exit(unlink(path_europe))
  status <- curl::multi_download(url, path_europe, resume = TRUE, progress = FALSE)
  if (!status$success) stop("Download failed: ", url)

  r <- rast(path_europe)
  crop(r, germany_window(crs(r)), filename = path_out, overwrite = TRUE,
       datatype = datatype(r), gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  path_out
}

# how each downloaded variable is prepared
prepare_site_layer <- function(variable, definitions) {
  path_out <- site_layer_path(variable, definitions)
  if (file.exists(path_out)) return(path_out)
  message(str_glue("{format(Sys.time(), '%H:%M')} preparing {variable$name}"))
  crs_reference <- definitions$crs_reference

  # DWD: files below multi_annual/ and how they are combined
  months <- \(folder, stem, m) sprintf("%s/grids_germany_multi_annual_%s_%02d.asc.gz", folder, stem, m)
  precip <- \(m) months("precipitation", "precipitation_1991-2020", m)
  balance <- \(m) months("water_balance", "water_balance_1991-2020", m)
  dwd <- list(
    temperature = months("air_temperature_mean", "air_temp_mean_1991_2020", 17),
    growing_degree_days = months("air_temperature_mean", "air_temp_mean_1991_2020", 4:10),
    frost_days = months("frost_days", "frost_days_1991-2020", 17),
    hot_days = months("hot_days", "hot_days_1991-2020", 17),
    vegetation_begin = "vegetation_begin/grids_germany_multi_annual_vegetation_begin_1992-2020.asc.gz",
    vegetation_end = "vegetation_end/grids_germany_multi_annual_vegetation_end_1992-2020.asc.gz",
    radiation = "radiation_global/grids_germany_multi_annual_radiation_global_1991_2020.zip",
    precipitation = precip(17),
    precipitation_sowing_autumn = precip(9:10),
    precipitation_winter = precip(c(12, 1, 2)),
    precipitation_sowing_spring = precip(3:4),
    precipitation_growth = precip(4:7),
    precipitation_summer = precip(6:8),
    water_balance = balance(17),
    water_balance_growth = balance(4:7),
    water_balance_summer = balance(6:8)
  )
  bgr <- c(
    soil_quality = "https://download.bgr.de/bgr/Boden/SQR1000/geotiff/sqr1000_250_v10.zip",
    huek250_unit = "https://download.bgr.de/bgr/Grundwasser/huek250/shp/huek250.zip"
  )
  hengl <- c(
    slope = "dtm_slope.percent_gedi.eml_m_30m",
    northness = "dtm_northness_gedi.grass7_m_30m",
    eastness = "dtm_easterness_gedi.grass7_m_30m",
    wetness_index = "dtm_topidx_gedi.eml_m_50m",
    terrain_position = "dtm_tpi_gedi.saga.gis_m_100m",
    valley_bottom = "dtm_vbf_gedi.saga.gis_m_100m"
  )
  soilgrids <- c(
    sand = "sand", silt = "silt", clay = "clay", ph = "phh2o", soc = "soc",
    coarse_fragments = "cfvo", bulk_density = "bdod", cec = "cec"
  )

  if (variable$name %in% names(dwd)) {
    prepare_dwd(dwd[[variable$name]], path_out,
                combine = if (variable$name == "growing_degree_days") "gdd" else "sum")
  } else if (variable$name %in% names(bgr)) {
    prepare_bgr_zip(bgr[[variable$name]], path_out)
  } else if (variable$name %in% names(hengl)) {
    prepare_hengl(hengl[[variable$name]], path_out)
  } else if (variable$name %in% names(soilgrids)) {
    prepare_soilgrids(soilgrids[[variable$name]], path_out, crs_reference)
  } else {
    stop("No preparation for ", variable$name)
  }
}

# EU-DEM v1.1 tiles on the fileshare as one virtual raster, kept in cache/
# (the fileshare is only read)
prepare_eudem_vrt <- function(variable, definitions) {
  folder <- site_layer_path(variable, definitions)
  tiles <- list.files(folder, "^eu_dem_v11_E\\d+N\\d+\\.TIF$", full.names = TRUE,
                      ignore.case = TRUE)
  if (length(tiles) == 0) stop("No EU-DEM tiles in ", folder)
  dir.create("cache/site", showWarnings = FALSE, recursive = TRUE)
  path_vrt <- "cache/site/eu_dem_v11_germany.vrt"
  vrt(tiles, path_vrt, overwrite = TRUE)
  path_vrt
}

# the raster of a variable, prepared if it is a download; returns the path
get_site_layer <- function(variable, definitions) {
  if (variable$source == "download") {
    prepare_site_layer(variable, definitions)
  } else if (variable$name == "elevation") {
    prepare_eudem_vrt(variable, definitions)
  } else {
    path <- site_layer_path(variable, definitions)
    if (!file.exists(path)) stop("Not on the fileshare: ", path)
    path
  }
}

# values at the sample points ---------------------------------------------------------

path_site_values <- \(name) str_glue("results/site_values/{name}.parquet")

# the value of a variable at every sample point (nearest cell; the points
# are moved into the raster's CRS); returns the path
extract_site_values <- function(layer, variable, site_sample, crs_reference) {
  message(str_glue("{format(Sys.time(), '%H:%M')} extracting {variable$name}"))
  points <- arrow::read_parquet(site_sample, col_select = c(point, x, y))
  dir.create("results/site_values", showWarnings = FALSE, recursive = TRUE)

  # categorical or key: the attribute of the polygon a point lies in (one
  # spatial join with a spatial index), as text
  if (variable$type %in% c("categorical", "key")) {
    polygons <- st_read(layer, quiet = TRUE) |>
      select(class = all_of(variable$field)) |>
      mutate(class = str_trim(as.character(class)))
    xy <- st_as_sf(points, coords = c("x", "y"), crs = crs_reference) |>
      st_transform(st_crs(polygons))
    joined <- st_join(xy, polygons, join = st_intersects, left = TRUE) |>
      st_drop_geometry() |>
      # points on a polygon border: the first polygon
      distinct(point, .keep_all = TRUE)
    tibble(point = points$point, value = joined$class[match(points$point, joined$point)]) |>
      arrow::write_parquet(path_site_values(variable$name))
    return(path_site_values(variable$name))
  }

  r <- read_site_raster(layer, variable)
  xy <- vect(as.data.frame(points), geom = c("x", "y"), crs = str_c("EPSG:", crs_reference))
  xy <- project(xy, crs(r))

  values <- as_numbers(terra::extract(r, xy, ID = FALSE)[[1]]) * variable$scale + variable$offset
  tibble(point = points$point, value = values) |>
    arrow::write_parquet(path_site_values(variable$name))
  path_site_values(variable$name)
}

# all variables per point, one column each
path_site_table <- "results/site_table.parquet"

# site_values and site_layers: one file per variable of
# site_layer_variables(variables); the BUEK200 variables are derived from the
# BUEK250 map unit, the attribute variables from the polygons of their key
build_site_table <- function(site_values, site_layers, variables, site_sample, buek200_tables,
                             driver_values) {
  table <- arrow::read_parquet(site_sample)
  layer_variables <- site_layer_variables(variables)
  for (i in seq_len(nrow(layer_variables))) {
    values <- arrow::read_parquet(site_values[i])
    table[[layer_variables$name[i]]] <- values$value[match(table$point, values$point)]
  }
  table <- derive_buek200(table, buek200_tables)
  table <- derive_attributes(table, variables, site_layers)
  # non-site drivers (R/site_drivers.R)
  drivers <- arrow::read_parquet(driver_values)
  for (n in setdiff(names(drivers), "point")) {
    table[[n]] <- drivers[[n]][match(table$point, drivers$point)]
  }

  # check: share of points without a value per variable. Some gaps are
  # expected (the soil quality rating covers cropland only, the groundwater
  # level only soils with groundwater, the BGR maps have gaps); a variable
  # (almost) without values points to a problem of its source (e.g. a wrong
  # CRS or nodata value)
  missing <- map_dbl(variables$name, \(n) mean(is.na(table[[n]]))) |> set_names(variables$name)
  message("Site variables, share of points without a value:\n",
          str_flatten(str_c("  ", names(missing), ": ",
                            scales::label_percent(accuracy = 0.1)(missing)), "\n"))
  if (any(missing > 0.9)) {
    warning(
      "Site variables without values at > 90% of the points (check the source): ",
      str_flatten_comma(str_c(names(missing)[missing > 0.9], " (",
                              scales::label_percent(accuracy = 1)(missing[missing > 0.9]), ")"))
    )
  }

  arrow::write_parquet(table, path_site_table)
  path_site_table
}

# attribute variables: the attribute (field) of the polygon whose key is in
# the table; "no data" and water bodies are missing values
derive_attributes <- function(table, variables, site_layers) {
  layer_variables <- site_layer_variables(variables)
  attributes <- variables |> filter(source == "attribute")
  for (k in unique(attributes$key)) {
    key <- layer_variables |> filter(name == k)
    # the attribute table only, without geometries
    polygons <- terra::vect(site_layers[match(k, layer_variables$name)], what = "attributes")
    i <- match(normalize_key(table[[k]]), normalize_key(polygons[[key$field]]))
    for (v in attributes$name[attributes$key == k]) {
      value <- str_squish(polygons[[attributes$field[attributes$name == v]]])[i]
      table[[v]] <- if_else(value %in% c("keine Angaben", "Gew\u00E4sser"), NA_character_, value)
    }
  }
  table
}

# a variable's raster (first layer), with the CRS of the registry where it
# is set, and numeric values where the file stores categories
read_site_raster <- function(layer, variable) {
  r <- rast(layer)[[1]]
  if (!is.na(variable$crs)) crs(r) <- variable$crs
  if (is.factor(r)) r <- numeric_from_categories(r, variable$name)
  r
}

# values that terra still returns as categories (factor): their labels as
# numbers, single values or class ranges (see parse_class_range())
as_numbers <- function(x) {
  if (!is.factor(x) && !is.character(x)) return(x)
  labels <- as.character(x)
  value <- suppressWarnings(as.numeric(str_replace(labels, ",", ".")))
  if (mean(is.na(value[!is.na(labels)])) > 0.5) value <- parse_class_range(labels)
  value
}

# a raster with a value table (categories): the numbers in its first column
# of labels, single values or class ranges ("50 - 100" -> 75, see
# parse_class_range()); without such a column the stored values. Columns
# of the table structure (IDs, counts) are no labels
numeric_from_categories <- function(r, name) {
  table <- cats(r)[[1]]
  columns <- names(table)[-1]
  columns <- columns[!str_detect(str_to_lower(columns), "^(value|id|oid|objectid|count|histogram)$")]
  levels(r) <- NULL
  for (column in columns) {
    labels <- as.character(table[[column]])
    value <- suppressWarnings(as.numeric(str_replace(labels, ",", ".")))
    if (mean(is.na(value)) > 0.5) value <- parse_class_range(labels)
    if (mean(is.na(value)) <= 0.5) {
      message(name, ": values from the column ", column, " of the raster's value table")
      return(subst(r, table[[1]], value))
    }
  }
  message(name, ": raster with a value table without numbers; stored values used")
  r
}
