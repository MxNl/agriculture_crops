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
    "clay", "soil", "Clay, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/clay_0-30cm_mean.tif", 0.1,
    "sand", "soil", "Sand, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/sand_0-30cm_mean.tif", 0.1,
    "silt", "soil", "Silt, 0-30 cm (%)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/silt_0-30cm_mean.tif", 0.1,
    "ph", "soil", "pH (H2O), 0-30 cm", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/phh2o_0-30cm_mean.tif", 0.1,
    "soc", "soil", "Organic carbon, 0-30 cm (g/kg)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/soc_0-30cm_mean.tif", 0.1,
    "coarse_fragments", "soil", "Coarse fragments, 0-30 cm (vol. %)", "download",
    "soil_properties/global/time_invariant/raster/soilgrids/data/cfvo_0-30cm_mean.tif", 0.1,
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
    # climate: DWD normals 1991-2020, 1 km (download)
    "temperature", "climate", "Mean air temperature (°C)", "download",
    "temperature/germany/longterm/gridded/dwd/data/air_temp_mean_1991-2020_17.tif", 0.1,
    "precipitation", "climate", "Precipitation (mm/year)", "download",
    "precipitation/germany/longterm/gridded/dwd/data/precipitation_1991-2020_17.tif", 1,
    "water_balance", "climate", "Climatic water balance (mm/year)", "download",
    "water_balance/germany/longterm/gridded/dwd/data/water_balance_1991-2020_17.tif", 1,
    "frost_days", "climate", "Frost days (days/year)", "download",
    "frost_days/germany/longterm/gridded/dwd/data/frost_days_1991-2020_17.tif", 1,
    # hydrology: BGR 1:1 000 000 (fileshare)
    "recharge", "hydrology", "Groundwater recharge (mm/year)", "share",
    "groundwater_recharge/germany/nearly_time_invariant/raster/bgr/data/GWN1000__3034_v1_raster1.tif", 1,
    "seepage", "hydrology", "Seepage rate (mm/year)", "share",
    "seepage_rate/germany/nearly_time_invariant/raster/bgr/data/swr1000_250.tif", 1,
    # map units of the BGR soil map 1:250 000 (fileshare): the key TKLE_NR of
    # the polygon of a point, for the attributes of the BUEK200 database
    "buek250_unit", "soil", "Map unit (B\u00DCK250)", "share",
    "soil_type/germany/time_invariant/shape/buek250/data/buek250_mg_utm_v55.shp", 1,
    # derived from the BUEK200 database via buek250_unit (derive_buek200()):
    # attributes of the dominant soil (Leitboden) of the map unit
    "soil_type", "soil", "Soil type (B\u00DCK200, dominant soil)", "buek200", NA, 1,
    "groundwater_level", "hydrology", "Mean groundwater level (dm below surface)", "buek200", NA, 1,
    "groundwater_class", "hydrology", "Groundwater level class (B\u00DCK200)", "buek200", NA, 1
  ) |>
    mutate(
      # northness and eastness are stored as 0-200 for -1 to 1
      offset = if_else(name %in% c("northness", "eastness"), -1, 0),
      # key: a polygon attribute that is not analysed itself, only joined
      type = case_when(
        name == "buek250_unit" ~ "key",
        name %in% c("soil_type", "groundwater_class") ~ "categorical",
        .default = "numeric"
      ),
      field = if_else(name == "buek250_unit", "TKLE_NR", NA_character_),
      # CRS of layers whose file has none or a wrong one
      crs = if_else(name == "recharge", "EPSG:3034", NA_character_)
    )
}

# the variables read from a layer (all but the derived ones)
site_layer_variables <- function(variables) {
  variables |> filter(source != "buek200")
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
# EPSG:31467), stored as GeoTIFF
prepare_dwd <- function(folder, file, path_out) {
  url <- str_glue(
    "https://opendata.dwd.de/climate_environment/CDC/grids_germany/multi_annual/",
    "{folder}/{file}"
  )
  path_gz <- tempfile(fileext = ".asc.gz")
  on.exit(unlink(path_gz))
  status <- curl::multi_download(url, path_gz, progress = FALSE)
  if (!status$success) stop("Download failed: ", url)

  # GDAL reads the gzipped grid directly
  r <- rast(str_c("/vsigzip/", path_gz))
  # Gauss-Krueger zone 3 (EPSG:31467) with the standard 7-parameter DHDN
  # datum shift: needs no PROJ grid file (without one EPSG:31467 cannot be
  # transformed) and is accurate to a few metres, well below the 1 km cells
  crs(r) <- str_c(
    "+proj=tmerc +lat_0=0 +lon_0=9 +k=1 +x_0=3500000 +y_0=0 +ellps=bessel ",
    "+towgs84=598.1,73.7,418.2,0.202,0.045,-2.455,6.7 +units=m +no_defs"
  )
  r <- classify(r, cbind(-999, NA))
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  writeRaster(r, path_out, overwrite = TRUE, gdal = "COMPRESS=DEFLATE")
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

  dwd <- c(
    temperature = "air_temperature_mean/grids_germany_multi_annual_air_temp_mean_1991_2020_17.asc.gz",
    precipitation = "precipitation/grids_germany_multi_annual_precipitation_1991-2020_17.asc.gz",
    water_balance = "water_balance/grids_germany_multi_annual_water_balance_1991-2020_17.asc.gz",
    frost_days = "frost_days/grids_germany_multi_annual_frost_days_1991-2020_17.asc.gz"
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
    clay = "clay", sand = "sand", silt = "silt", ph = "phh2o", soc = "soc",
    coarse_fragments = "cfvo"
  )

  if (variable$name %in% names(dwd)) {
    parts <- str_split_1(dwd[[variable$name]], "/")
    prepare_dwd(parts[1], parts[2], path_out)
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

  values <- terra::extract(r[[1]], xy, ID = FALSE)[[1]] * variable$scale + variable$offset
  tibble(point = points$point, value = values) |>
    arrow::write_parquet(path_site_values(variable$name))
  path_site_values(variable$name)
}

# all variables per point, one column each
path_site_table <- "results/site_table.parquet"

# site_values: one file per variable of site_layer_variables(variables);
# the BUEK200 variables are derived from the BUEK250 map unit
build_site_table <- function(site_values, variables, site_sample, buek200_tables) {
  table <- arrow::read_parquet(site_sample)
  layer_variables <- site_layer_variables(variables)
  for (i in seq_len(nrow(layer_variables))) {
    values <- arrow::read_parquet(site_values[i])
    table[[layer_variables$name[i]]] <- values$value[match(table$point, values$point)]
  }
  table <- derive_buek200(table, buek200_tables)

  # check: share of points without a value per variable (outside a source's
  # coverage, its nodata, or a wrong CRS); many missing values point to a
  # problem of the source
  missing <- map_dbl(variables$name, \(n) mean(is.na(table[[n]]))) |> set_names(variables$name)
  message("Site variables, share of points without a value:\n",
          str_flatten(str_c("  ", names(missing), ": ",
                            scales::label_percent(accuracy = 0.1)(missing)), "\n"))
  if (any(missing > 0.05)) {
    warning(
      "Site variables without values at > 5% of the points: ",
      str_flatten_comma(str_c(names(missing)[missing > 0.05], " (",
                              scales::label_percent(accuracy = 1)(missing[missing > 0.05]), ")"))
    )
  }

  arrow::write_parquet(table, path_site_table)
  path_site_table
}

# a variable's raster, with the CRS of the registry where it is set
read_site_raster <- function(layer, variable) {
  r <- rast(layer)
  if (!is.na(variable$crs)) crs(r) <- variable$crs
  r
}
