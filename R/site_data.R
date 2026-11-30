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
# path relative to fileshare_root; "download": prepared by prepare_<name>()
# or a shared preparation, path relative to site_data_root) and the factor
# to convert the stored values to the unit of the label
site_variables <- function() {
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
    "twi", "terrain", "Topographic wetness index", "share",
    "kit_raster/raster/TWI.tif", 1,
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
    "seepage_rate/germany/nearly_time_invariant/raster/bgr/data/swr1000_250.tif", 1
  )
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
  soilgrids <- c(
    clay = "clay", sand = "sand", silt = "silt", ph = "phh2o", soc = "soc",
    coarse_fragments = "cfvo"
  )

  if (variable$name %in% names(dwd)) {
    parts <- str_split_1(dwd[[variable$name]], "/")
    prepare_dwd(parts[1], parts[2], path_out)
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
  r <- rast(layer)
  points <- arrow::read_parquet(site_sample, col_select = c(point, x, y))
  xy <- vect(as.data.frame(points), geom = c("x", "y"), crs = str_c("EPSG:", crs_reference))
  xy <- project(xy, crs(r))

  values <- terra::extract(r[[1]], xy, ID = FALSE)[[1]] * variable$scale
  dir.create("results/site_values", showWarnings = FALSE, recursive = TRUE)
  tibble(point = points$point, value = values) |>
    arrow::write_parquet(path_site_values(variable$name))
  path_site_values(variable$name)
}

# all variables per point, one column each
path_site_table <- "results/site_table.parquet"

build_site_table <- function(site_values, variables, site_sample) {
  table <- arrow::read_parquet(site_sample)
  for (i in seq_len(nrow(variables))) {
    values <- arrow::read_parquet(site_values[i])
    table[[variables$name[i]]] <- values$value[match(table$point, values$point)]
  }
  arrow::write_parquet(table, path_site_table)
  path_site_table
}
