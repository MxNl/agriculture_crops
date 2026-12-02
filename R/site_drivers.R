# Non-site drivers of the crop locations: processing plants, biogas plants
# and livestock, as variables of the sample points (group "agriculture"),
# beside the site properties of R/site_data.R.
#
# Sources (downloaded into site_data_root in the fileshare's folder
# structure; a file that exists is used, nothing is overwritten):
# - districts: BKG VG250 (31.12.), districts (Kreise) and municipalities
# - biogas plants: Marktstammdatenregister (MaStR), full export; the units
#   with main fuel biogas in operation, their gross capacity; the few units
#   without coordinates at the centre of their municipality. Only the two
#   needed files are read from the export (R/remote_zip.R)
# - processing plants: OpenStreetMap, Germany extract of Geofabrik; sugar
#   and starch factories (names and tags), features within 2 km merged
# - livestock: Regionaldatenbank (regionalstatistik.de), table 41141-04-02-4
#   of the agricultural census 2020 (livestock units and farmland per
#   district), downloaded by hand as CSV onto the fileshare (the API needs a
#   registered account)
#
# Variables per sample point:
# - sugar_factory_distance, starch_factory_distance (km, straight line)
# - biogas_capacity: gross capacity of the biogas plants within
#   driver_radius_km (kW)
# - livestock_density: livestock units per ha of farmland of the district

# the newest file in a folder of site_data_root matching pattern, or NA
latest_download <- function(folder, pattern) {
  files <- sort(list.files(folder, pattern, full.names = TRUE))
  if (length(files) == 0) NA_character_ else tail(files, 1)
}

# districts and municipalities ---------------------------------------------------------

path_vg250 <- "administrative_borders/germany/yearly/vector/bkg_vg250/data/vg250_districts_municipalities.gpkg"

# VG250: land areas (GF 4) of the districts (layer districts: ags, name) and
# municipalities (layer municipalities: ags, name), in the reference CRS
get_vg250 <- function(definitions) {
  path_out <- file.path(definitions$site_data_root, path_vg250)
  if (file.exists(path_out)) return(path_out)
  url <- "https://daten.gdz.bkg.bund.de/produkte/vg/vg250_ebenen_1231/aktuell/vg250_12-31.utm32s.gpkg.ebenen.zip"
  dir_tmp <- tempfile("vg250")
  path_gpkg <- remote_zip_extract(url, "DE_VG250\\.gpkg$", dir_tmp)
  on.exit(unlink(dir_tmp, recursive = TRUE))
  dir.create(dirname(path_out), showWarnings = FALSE, recursive = TRUE)
  for (layer in c("districts", "municipalities")) {
    st_read(path_gpkg, c(districts = "vg250_krs", municipalities = "vg250_gem")[[layer]],
            quiet = TRUE) |>
      filter(GF == 4) |>
      select(ags = AGS, name = GEN) |>
      st_transform(definitions$crs_reference) |>
      st_write(path_out, layer, quiet = TRUE, append = FALSE)
  }
  path_out
}

# biogas plants ----------------------------------------------------------------------------

dir_mastr <- "biogas_plants/germany/yearly/vector/mastr/data"

# URL of the latest MaStR full export (from the download page)
mastr_export_url <- function() {
  page <- curl::curl_fetch_memory("https://www.marktstammdatenregister.de/MaStR/Datendownload")
  urls <- str_extract_all(rawToChar(page$content),
                          "https://download\\.marktstammdatenregister\\.de/Gesamtdatenexport_\\d{8}_[0-9.]+\\.zip")[[1]]
  if (length(urls) == 0) stop("No MaStR export found on the download page")
  sort(unique(urls), decreasing = TRUE)[1]
}

# the biogas units in operation as points (gpkg: mastr, kw, commissioning,
# located = from coordinates or municipality); the newest existing file is
# used, else the latest export is read
get_biogas_plants <- function(definitions, vg250) {
  folder <- file.path(definitions$site_data_root, dir_mastr)
  existing <- latest_download(folder, "^mastr_biogas_\\d{8}\\.gpkg$")
  if (!is.na(existing)) return(existing)

  url <- mastr_export_url()
  date <- str_extract(url, "(?<=Gesamtdatenexport_)\\d{8}")
  dir_tmp <- tempfile("mastr")
  on.exit(unlink(dir_tmp, recursive = TRUE))
  files <- remote_zip_extract(url, "^(EinheitenBiomasse\\d*|Katalogwerte)\\.xml$", dir_tmp)

  catalogue <- xml2::read_xml(files[basename(files) == "Katalogwerte.xml"])
  codes <- tibble(
    id = xml2::xml_text(xml2::xml_find_all(catalogue, "//Katalogwert/Id")),
    value = xml2::xml_text(xml2::xml_find_all(catalogue, "//Katalogwert/Wert"))
  )
  # (a value can have an id in several catalogue categories)
  codes_of <- \(value) codes$id[codes$value == value]

  units <- files[str_detect(basename(files), "^EinheitenBiomasse")] |>
    map(\(f) {
      nodes <- xml2::xml_find_all(xml2::read_xml(f), "/EinheitenBiomasse/EinheitBiomasse")
      field <- \(n) xml2::xml_text(xml2::xml_find_first(nodes, n))
      tibble(
        mastr = field("EinheitMastrNummer"),
        status = field("EinheitBetriebsstatus"),
        fuel = field("Hauptbrennstoff"),
        kw = as.numeric(field("Bruttoleistung")),
        commissioning = as.Date(field("Inbetriebnahmedatum")),
        lon = as.numeric(field("Laengengrad")),
        lat = as.numeric(field("Breitengrad")),
        ags = field("Gemeindeschluessel")
      )
    }) |>
    list_rbind() |>
    # agricultural biogas in operation (not biomethane from the grid, sewage
    # or landfill gas, wood)
    filter(status %in% codes_of("In Betrieb"), fuel %in% codes_of("Biogas"), kw > 0)
  if (nrow(units) == 0) stop("No biogas units in operation found in the MaStR export ", date)

  # units without coordinates: centre of their municipality
  municipalities <- st_read(vg250, "municipalities", quiet = TRUE)
  centres <- st_point_on_surface(st_set_agr(municipalities, "constant"))
  with_xy <- units |>
    filter(!is.na(lon), !is.na(lat)) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    st_transform(definitions$crs_reference) |>
    mutate(located = "coordinates")
  without_xy <- units |>
    filter(is.na(lon) | is.na(lat)) |>
    select(-lon, -lat) |>
    inner_join(centres |> select(ags), by = "ags") |>
    st_as_sf() |>
    mutate(located = "municipality")
  plants <- bind_rows(with_xy, without_xy) |>
    select(mastr, kw, commissioning, located)
  message(str_glue(
    "MaStR {date}: {nrow(plants)} biogas units in operation, ",
    "{round(sum(plants$kw) / 1000)} MW; {sum(plants$located == 'municipality')} ",
    "located at their municipality"
  ))

  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  path_out <- file.path(folder, str_glue("mastr_biogas_{date}.gpkg"))
  st_write(plants, path_out, quiet = TRUE)
  path_out
}

# processing plants -----------------------------------------------------------------------

dir_osm <- "osm_data/germany/yearly/vector/geofabrik/data"
dir_plants <- "processing_plants/germany/yearly/vector/osm/data"

# the Germany extract of OpenStreetMap (Geofabrik); the newest existing file
# is used, else today's extract is downloaded
get_osm_germany <- function(definitions) {
  folder <- file.path(definitions$site_data_root, dir_osm)
  existing <- latest_download(folder, "^germany-\\d{8}\\.osm\\.pbf$")
  if (!is.na(existing)) return(existing)
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  path_out <- file.path(folder, str_glue("germany-{format(Sys.Date(), '%Y%m%d')}.osm.pbf"))
  status <- curl::multi_download(
    "https://download.geofabrik.de/europe/germany-latest.osm.pbf", str_c(path_out, ".part"),
    resume = TRUE, progress = FALSE
  )
  if (!status$success) stop("Download of the OSM Germany extract failed: ", status$error)
  file.rename(str_c(path_out, ".part"), path_out)
  path_out
}

# sugar and starch factories of an OSM file as points (gpkg: type, name,
# features); features of a type within 2 km of each other are one plant
extract_processing_plants <- function(pbf, definitions) {
  date <- str_extract(basename(pbf), "\\d{8}")
  folder <- file.path(definitions$site_data_root, dir_plants)
  path_out <- file.path(folder, str_glue("processing_plants_{date}.gpkg"))
  if (file.exists(path_out)) return(path_out)

  # the configuration of GDAL's OSM driver (which tags become columns), in
  # case GDAL does not find its data folder (e.g. when terra set another one)
  osmconf <- c(
    file.path(Sys.getenv("GDAL_DATA"), "osmconf.ini"),
    file.path(system.file("gdal", package = "sf"), "osmconf.ini"),
    file.path(system.file("gdal", package = "terra"), "osmconf.ini"),
    "/usr/share/gdal/osmconf.ini"
  )
  osmconf <- osmconf[file.exists(osmconf) & osmconf != "osmconf.ini"]
  if (length(osmconf) > 0) Sys.setenv(OSM_CONFIG_FILE = osmconf[1])
  # the node index in memory (MB; GDAL's default of 100 MB spills the
  # hundreds of millions of nodes of Germany to a temporary file on disk,
  # which makes the pass take hours), compressed
  Sys.setenv(OSM_MAX_TMPFILE_SIZE = 8000, OSM_COMPRESS_NODES = "YES")

  # candidates by name and tags (OGR SQL: ILIKE ignores case, LIKE does not
  # since GDAL 3.1); one pass over the file per layer
  terms <- c("zucker", "suiker", "sugar", "cosun", "st\u00E4rke", "staerke", "starch", "avebe")
  where <- str_flatten(c(str_glue("name ILIKE '%{terms}%'"), str_glue("other_tags ILIKE '%{terms}%'")),
                       " OR ")
  features <- map(c("points", "multipolygons"), \(layer) {
    x <- st_read(pbf, query = str_glue("SELECT * FROM {layer} WHERE {where}"), quiet = TRUE)
    if (nrow(x) == 0) return(NULL)
    tags <- st_drop_geometry(x) |>
      select(any_of(c("name", "man_made", "landuse", "building", "shop", "amenity", "other_tags")))
    text <- do.call(paste, c(map(tags, \(v) coalesce(as.character(v), "")), sep = " "))
    is_shop <- if ("shop" %in% names(tags)) !is.na(tags$shop) else rep(FALSE, nrow(tags))
    x |>
      transmute(
        name = coalesce(name, ""),
        # industrial features only (works, industrial land or buildings, a
        # product tag), not e.g. confectioners' shops
        industrial = str_detect(text, "works|industrial|factory|\"product\"=>") &
          !str_detect(text, "\"shop\"=>") & !is_shop,
        type = case_when(
          str_detect(str_to_lower(text), "zucker|suiker|sugar|cosun") ~ "sugar",
          str_detect(str_to_lower(text), "st\u00E4rke|staerke|starch|avebe") ~ "starch"
        )
      ) |>
      filter(industrial, !is.na(type)) |>
      st_transform(definitions$crs_reference) |>
      st_set_agr("constant") |>
      st_point_on_surface()
  }) |>
    compact() |>
    bind_rows()

  plants <- features |>
    group_by(type) |>
    group_modify(\(d, key) {
      clusters <- st_cast(st_union(st_buffer(d, 1000)), "POLYGON")
      cluster <- st_intersects(d, clusters) |> map_int(1)
      d |>
        mutate(cluster = cluster) |>
        st_drop_geometry() |>
        summarise(
          name = first(name[name != ""], default = ""),
          features = n(),
          .by = cluster
        ) |>
        mutate(geometry = st_centroid(clusters)[cluster])
    }) |>
    ungroup() |>
    select(-cluster) |>
    st_as_sf(crs = definitions$crs_reference)
  message("Processing plants from OSM: ", str_flatten_comma(str_c(
    names(table(plants$type)), ": ", table(plants$type)
  )))

  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  st_write(plants, path_out, quiet = TRUE)
  path_out
}

# livestock ----------------------------------------------------------------------------------

path_livestock_table <- "livestock/germany/2020/table/regionalstatistik/data/41141-04-02-4.csv"

# the census table on the fileshare (target driver_livestock_table)
livestock_table_file <- function(definitions) {
  path <- file.path(definitions$fileshare_root, path_livestock_table)
  if (!file.exists(path)) stop("Not on the fileshare: ", path)
  path
}

# livestock units (GV) per ha of farmland (LF) per district from the CSV
# export of table 41141-04-02-4 (semicolon separated, Windows code page).
# District rows: regional key of 4-5 digits (leading zero dropped by the
# export, padded to the AGS of VG250). "-" = zero, "." = unknown or secret.
# Writes results/livestock_density.csv (ags, livestock_density); returns the
# path
prepare_livestock <- function(path_csv, vg250) {
  lines <- read_lines(path_csv, locale = locale(encoding = "windows-1252"))
  # (exports in UTF-8 read as such)
  if (all(validUTF8(read_lines(path_csv)))) lines <- read_lines(path_csv)
  rows <- lines |>
    str_remove_all("\"") |>
    str_split(";") |>
    map(str_trim)
  header <- rows[[which(map_lgl(rows, \(r) "Viehbestand" %in% r))[1]]]
  col_lf <- which(str_detect(header, "^Landwirtschaftlich genutzte Fl"))[1]
  col_gv <- match("Viehbestand", header)
  if (is.na(col_lf) || is.na(col_gv)) {
    stop("Livestock table: columns not found in the header: ", str_flatten(header, " | "))
  }
  number <- \(x) as.numeric(if_else(str_trim(x) == "-", "0", na_if(str_trim(x), ".")))
  # (with a name, unlike e.g. the line of the census year above the header)
  districts <- keep(rows, \(r) str_detect(str_trim(r[1]), "^\\d{4,5}$") && length(r) >= col_gv &&
                      str_trim(r[2]) != "")
  density <- tibble(
    ags = str_pad(map_chr(districts, \(r) str_trim(r[1])), 5, pad = "0"),
    livestock_density = number(map_chr(districts, col_gv)) / number(map_chr(districts, col_lf))
  )

  # districts of VG250 without a value (e.g. reforms since 2020)
  ags_vg250 <- st_read(vg250, "districts", quiet = TRUE)$ags
  unmatched <- setdiff(ags_vg250, density$ags[!is.na(density$livestock_density)])
  if (length(unmatched) > 0) {
    message("Livestock: no value for ", length(unmatched), " of ", length(ags_vg250),
            " VG250 districts: ", str_flatten_comma(head(unmatched, 10)))
  }

  dir.create("results", showWarnings = FALSE)
  path <- "results/livestock_density.csv"
  write_csv(density, path)
  path
}

# values at the sample points ------------------------------------------------------------

path_driver_values <- "results/driver_values.parquet"

# straight-line distance (km) of points (x, y) to the nearest of targets
nearest_distance_km <- function(x, y, targets) {
  if (nrow(targets) == 0) return(rep(NA_real_, length(x)))
  xy <- st_coordinates(targets)
  d <- rep(Inf, length(x))
  for (i in seq_len(nrow(xy))) d <- pmin(d, sqrt((x - xy[i, 1])^2 + (y - xy[i, 2])^2))
  d / 1000
}

# the driver variables at every sample point; returns the path
extract_driver_values <- function(site_sample, biogas, plants, livestock, vg250, definitions) {
  points <- arrow::read_parquet(site_sample, col_select = c(point, x, y))
  crs_ref <- str_c("EPSG:", definitions$crs_reference)
  radius <- definitions$driver_radius_km * 1000

  factories <- st_read(plants, quiet = TRUE)
  values <- tibble(
    point = points$point,
    sugar_factory_distance = nearest_distance_km(points$x, points$y, filter(factories, type == "sugar")),
    starch_factory_distance = nearest_distance_km(points$x, points$y, filter(factories, type == "starch"))
  )

  # biogas capacity within the radius: the capacity summed on a 1 km grid,
  # then a circular moving sum
  units <- st_read(biogas, quiet = TRUE) |> vect()
  # (extent snapped to whole km, so the cells are square)
  w <- as.vector(germany_window(crs_ref))
  grid <- rast(
    ext(floor(w[1] / 1000) * 1000, ceiling(w[2] / 1000) * 1000,
        floor(w[3] / 1000) * 1000, ceiling(w[4] / 1000) * 1000),
    resolution = 1000, crs = crs_ref
  )
  capacity <- rasterize(units, grid, field = "kw", fun = "sum", background = 0)
  window <- focalMat(capacity, radius, "circle")
  window[window > 0] <- 1
  capacity_radius <- focal(capacity, window, fun = "sum", na.rm = TRUE)
  xy <- vect(as.data.frame(points), geom = c("x", "y"), crs = crs_ref)
  values$biogas_capacity <- terra::extract(capacity_radius, xy, ID = FALSE)[[1]]

  # livestock units per ha of farmland of the district of each point
  if (!is.null(livestock)) {
    districts <- st_read(vg250, "districts", quiet = TRUE)
    density <- read_csv(livestock, col_types = cols(ags = "c", .default = "d"))
    district <- st_join(st_as_sf(points, coords = c("x", "y"), crs = crs_ref),
                        districts |> select(ags), join = st_intersects) |>
      distinct(point, .keep_all = TRUE)
    values$livestock_density <- density$livestock_density[match(district$ags, density$ags)]
  }

  dir.create("results", showWarnings = FALSE)
  arrow::write_parquet(values, path_driver_values)
  path_driver_values
}
