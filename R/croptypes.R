# DLR CropTypes maps of Germany (version 2.1, 10 m, 2017-2025): the legend and the yearly maps,
# downloaded into cache/croptypes_dlr/ and reprojected to the reference CRS
# in data/ (targets legend_file and croptypes, one branch per year).
#
# Source: https://download.geoservice.dlr.de/CROPTYPES/files/

url_croptypes <- "https://download.geoservice.dlr.de/CROPTYPES/files"
dir_croptypes_raw <- "cache/croptypes_dlr"

# the legend file (path_legend); kept once downloaded
download_croptypes_legend <- function() {
  dir.create(dir_croptypes_raw, showWarnings = FALSE, recursive = TRUE)
  if (!file.exists(path_legend)) {
    download.file(
      file.path(url_croptypes, "LEGEND_CropTypes_v21.txt"),
      path_legend,
      mode = "wb"
    )
  }
  path_legend
}

# the class accuracies of the maps (F1 scores per class and year, from
# samples not used for training); kept once downloaded
download_croptypes_accuracy <- function() {
  dir.create(dir_croptypes_raw, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir_croptypes_raw, "ACCURACIES_CropTypes_Germany.txt")
  if (!file.exists(path)) {
    download.file(file.path(url_croptypes, "ACCURACIES_CropTypes_Germany.txt"), path, mode = "wb")
  }
  path
}

# the mean F1 score of each class over the years (value, f1)
read_crop_accuracy <- function(path) {
  lines <- read_lines(path)
  header <- str_which(lines, "^class\\t")[1]
  read_tsv(I(lines[header:length(lines)]), show_col_types = FALSE) |>
    pivot_longer(-class, values_to = "f1") |>
    summarise(f1 = mean(f1, na.rm = TRUE), .by = class) |>
    transmute(value = as.integer(class), f1)
}

download_croptypes <- function(year) {
  dir.create(dir_croptypes_raw, showWarnings = FALSE, recursive = TRUE)
  name <- str_glue("CROPTYPES_DE_P1Y_{year}_V021")
  path_raw <- file.path(dir_croptypes_raw, str_glue("{name}.tif"))

  # resume = TRUE continues interrupted downloads and is a no-op once complete.
  # The server limits parallel downloads (HTTP 429 "Too Many Requests", also
  # 503): the error page is deleted and the download retried after a growing
  # wait (1, 2, 4, ... minutes, with a random part, so the years running in
  # parallel do not retry at the same moment)
  for (attempt in 1:8) {
    status <- curl::multi_download(
      str_glue("{url_croptypes}/{name}/{name}.tif"),
      path_raw,
      resume = TRUE,
      progress = FALSE
    )
    if (!isTRUE(status$status_code %in% c(429, 503))) break
    unlink(path_raw)
    wait <- 60 * 2^(attempt - 1) * runif(1, 0.75, 1.25)
    message(str_glue("{year}: server busy (HTTP {status$status_code}), retry in ",
                     "{round(wait / 60, 1)} min"))
    Sys.sleep(wait)
  }
  if (!status$success) {
    stop("Download failed for ", year, ": ", status$error)
  }
  # an error page of a server or proxy instead of the map, or a broken file:
  # deleted, so the next run downloads it again
  map <- tryCatch(rast(path_raw), error = \(e) NULL)
  if (is.null(map) || nrow(map) < 1e4) {
    size <- file.size(path_raw)
    start <- rawToChar(readBin(path_raw, "raw", 200)[readBin(path_raw, "raw", 200) != 0])
    unlink(path_raw)
    stop(str_glue(
      "The download for {year} is no valid map (HTTP {status$status_code}, {size} bytes), ",
      "deleted. It starts with: {str_squish(start)}"
    ))
  }

  path_raw
}

# the reprojected map of a year in data/ (as path_croptypes()). The file
# name holds the year and the CRS, so an existing file is kept (delete it to
# download and reproject again)
prepare_croptypes <- function(year, crs_reference) {
  path_out <- file.path(
    "data",
    str_glue("CROPTYPES_DE_P1Y_{year}_V021_epsg{crs_reference}.tif")
  )

  # the download only when the reprojected map is missing
  if (!file.exists(path_out)) {
    path_raw <- download_croptypes(year)
    dir.create("data", showWarnings = FALSE)
    # gdalwarp streams block by block; terra::project() would need ~56 GB RAM
    # for the 7 billion cells. Categorical classes -> nearest neighbour,
    # snapped to a clean 10 m grid
    sf::gdal_utils(
      "warp",
      source = path_raw,
      destination = path_out,
      options = c(
        "-t_srs", str_c("EPSG:", crs_reference),
        "-r", "near",
        "-tr", "10", "10",
        "-tap",
        "-ot", "Byte",
        "-multi",
        "-wo", "NUM_THREADS=ALL_CPUS",
        "-wm", "1024",
        "-co", "COMPRESS=DEFLATE",
        "-co", "TILED=YES",
        "-co", "BIGTIFF=YES"
      )
    )
  }

  path_out
}
