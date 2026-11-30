# Crop change statistics from the 10 m DLR CropTypes rasters of all years in
# definitions.yml, computed block-wise (one 500 m row of cells at a time, all
# years read together) and cached in results/:
#
# - results/croptypes_dlr_<year>_500m_class_counts.tif: per 500 m cell the
#   number of 10 m pixels of each class (layers class_<code>) and of farmland
#   (layer farmland = pixels != 0)
# - results/croptypes_dlr_<first>-<last>_500m_repeat.tif: per 500 m cell and
#   change crop the number of pixels that grew the crop at least once
#   (<code>_n_ever) and the summed number of years with the crop
#   (<code>_sum_years)
# - results/croptypes_dlr_transitions_<first>-<last>.csv: national pixel
#   counts of crop transitions between consecutive years (year_from, from, to)
#
# The rows of the 500 m grid are split into change_stats_bands bands that are
# computed in parallel (targets change_setup, change_band) and merged
# (target change_stats; returns the paths of all outputs). The whole pass
# reads ~7 billion cells per year.

path_class_counts <- \(year) str_glue("results/croptypes_dlr_{year}_500m_class_counts.tif")
dir_change_bands <- "results/change_bands"

# grid, crops and bands ------------------------------------------------------------

# croptypes_files and pixel_count_files: the targets this step reads (by
# their paths, path_croptypes() and count_classes()). Returns the setup of
# the bands: the 500 m grid, the change crops, the classes and the bands
# (ranges of 500 m rows)
setup_change_stats <- function(croptypes_files, pixel_count_files, definitions, legend_file) {
  use_context(definitions, legend_file)
  block <- 50 # 10 m * 50 = 500 m cells, same grid as the plotting rasters

  counts <- map(years, count_classes) |> list_rbind()
  change_crops <- rank_crops_overall(counts) |>
    slice_head(n = definitions$change_top_n) |>
    pull(value)

  sources <- map(croptypes_files, rast)
  src <- sources[[1]]
  # all years must share one 10 m grid (same warp settings, R/croptypes.R)
  walk(sources[-1], \(r) compareGeom(r, src))

  # 500 m grid snapped to multiples of 500 m, like gdalwarp -tap
  res_out <- block * res(src)[1]
  e <- ext(src)
  grid <- ext(
    floor(xmin(e) / res_out) * res_out,
    ceiling(xmax(e) / res_out) * res_out,
    floor(ymin(e) / res_out) * res_out,
    ceiling(ymax(e) / res_out) * res_out
  )
  template <- rast(grid, resolution = res_out, crs = crs(src))

  n_bands <- min(definitions$change_stats_bands %||% 1, nrow(template))
  bands <- tibble(row = seq_len(nrow(template))) |>
    mutate(band = cut(row, n_bands, labels = FALSE)) |>
    group_by(band) |>
    summarise(row_from = min(row), row_to = max(row))

  list(
    grid = as.vector(grid),
    res_out = res_out,
    crs = crs(src),
    block = block,
    change_crops = change_crops,
    class_codes = setdiff(legend$value, 0L),
    bands = bands
  )
}

# the 500 m template of the setup
change_template <- function(setup) {
  rast(ext(setup$grid), resolution = setup$res_out, crs = setup$crs)
}

repeat_layer_names <- function(change_crops) {
  c(str_c(change_crops, "_n_ever"), str_c(change_crops, "_sum_years"))
}

# one band ------------------------------------------------------------------------

# the statistics of the 500 m rows row_from to row_to: class counts per year
# and repeat cultivation as rasters of the band, transitions as a table;
# returns the paths
compute_change_band <- function(band, setup, croptypes_files) {
  sources <- map(croptypes_files, rast)
  src <- sources[[1]]
  template <- change_template(setup)
  block <- setup$block
  n_blocks <- ncol(template)
  change_crops <- setup$change_crops
  class_codes <- setup$class_codes
  n_pairs <- length(sources) - 1

  # 500 m column of every 10 m column, and 10 m rows of every 500 m row
  e <- ext(src)
  col_offset <- round((xmin(e) - xmin(template)) / res(src)[1])
  col_block <- (seq_len(ncol(src)) - 1 + col_offset) %/% block + 1
  row_offset <- round((ymax(template) - ymax(e)) / res(src)[2])
  rows <- tibble(row_out = seq(band$row_from, band$row_to)) |>
    mutate(
      first = pmax((row_out - 1) * block - row_offset + 1, 1),
      last = pmin(row_out * block - row_offset, nrow(src)),
      n = last - first + 1
    )

  # lookup class value -> bit of the change crop (0 for all other classes)
  crop_bits <- integer(256)
  crop_bits[change_crops + 1] <- 2L^(seq_along(change_crops) - 1)

  walk(sources, readStart)
  on.exit(walk(sources, readStop))

  counts_rows <- vector("list", nrow(rows))
  repeat_rows <- vector("list", nrow(rows))
  transitions <- matrix(0, nrow = 256^2, ncol = n_pairs)

  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    if (r$n < 1) {
      # 500 m rows beyond the 10 m raster (edge of the snapped grid)
      counts_rows[[i]] <- map(sources, \(s) matrix(0L, n_blocks, length(class_codes) + 1))
      repeat_rows[[i]] <- matrix(0L, n_blocks, 2 * length(change_crops))
      next
    }
    vals <- map(sources, \(s) coalesce(readValues(s, row = r$first, nrows = r$n), 0))
    cb <- rep(col_block, times = r$n)

    # class counts per 500 m cell: one tabulate per year for all classes,
    # column v + 1 holds class v
    tables <- map(vals, \(v) {
      matrix(tabulate(cb + n_blocks * v, n_blocks * 256), nrow = n_blocks)
    })
    counts_rows[[i]] <- map(tables, \(m) cbind(rowSums(m[, -1]), m[, class_codes + 1]))

    # repeat cultivation: pixels that grew the crop at least once, and the
    # summed years with the crop (= sum of the yearly class counts). Each
    # change crop gets one bit; the per-pixel bitmask over all years is
    # tabulated once per 500 m cell
    mask <- vals |>
      map(\(v) crop_bits[v + 1L]) |>
      reduce(bitwOr)
    mask_table <- matrix(
      tabulate(cb + n_blocks * mask, n_blocks * 2^length(change_crops)),
      nrow = n_blocks
    )
    n_ever <- map(seq_along(change_crops), \(j) {
      has_crop <- bitwAnd(seq_len(ncol(mask_table)) - 1L, 2L^(j - 1)) > 0
      rowSums(mask_table[, has_crop, drop = FALSE])
    })
    sum_years <- map(change_crops, \(k) {
      tables |> map(\(m) m[, k + 1]) |> reduce(`+`)
    })
    repeat_rows[[i]] <- do.call(cbind, c(n_ever, sum_years))

    # transitions between consecutive years, coded as from * 256 + to
    transitions <- transitions + do.call(cbind, map(seq_len(n_pairs), \(j) {
      tabulate(vals[[j]] * 256 + vals[[j + 1]] + 1, 256^2)
    }))
  }

  # rasters of the band: rows row_from to row_to of the template
  top <- ymax(template) - (band$row_from - 1) * setup$res_out
  bottom <- ymax(template) - band$row_to * setup$res_out
  band_template <- rast(
    ext(xmin(template), xmax(template), bottom, top),
    resolution = setup$res_out, crs = setup$crs
  )
  write_band <- function(row_values, names, path) {
    out <- rast(band_template, nlyrs = length(names), names = names)
    # values by cell (row-wise) and layer
    values(out) <- do.call(rbind, row_values)
    writeRaster(out, path, datatype = "INT2U", overwrite = TRUE,
                gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
    path
  }

  dir.create(dir_change_bands, showWarnings = FALSE, recursive = TRUE)
  prefix <- file.path(dir_change_bands, sprintf("band_%04d", band$band))
  count_names <- c("farmland", str_c("class_", class_codes))
  paths_counts <- map_chr(seq_along(sources), \(y) {
    write_band(map(counts_rows, \(rw) rw[[y]]), count_names, str_c(prefix, "_counts_", y, ".tif"))
  })
  path_repeat <- write_band(
    repeat_rows, repeat_layer_names(change_crops), str_c(prefix, "_repeat.tif")
  )
  path_transitions <- str_c(prefix, "_transitions.rds")
  saveRDS(transitions, path_transitions)

  message(str_glue("{format(Sys.time(), '%H:%M')} band {band$band}/{nrow(setup$bands)}"))
  c(paths_counts, path_repeat, path_transitions)
}

# merge ---------------------------------------------------------------------------

# the bands combined into the outputs, checked against the pixel counts;
# returns the paths of the outputs
merge_change_bands <- function(band_files, setup, pixel_count_files, definitions, legend_file) {
  use_context(definitions, legend_file)
  span <- str_glue("{min(years)}-{max(years)}")
  path_repeat <- str_glue("results/croptypes_dlr_{span}_500m_repeat.tif")
  path_transitions <- str_glue("results/croptypes_dlr_transitions_{span}.csv")
  gdal_options <- c("COMPRESS=DEFLATE", "TILED=YES")

  # band rasters per output, in band order; mosaic through a virtual raster
  merge_rasters <- function(pattern, path_out) {
    files <- sort(band_files[str_detect(band_files, pattern)])
    merged <- vrt(files)
    names(merged) <- names(rast(files[1]))
    writeRaster(merged, path_out, datatype = "INT2U", overwrite = TRUE, gdal = gdal_options)
    path_out
  }
  paths_counts <- map_chr(seq_along(years), \(y) {
    merge_rasters(str_c("_counts_", y, "\\.tif$"), path_class_counts(years[y]))
  })
  merge_rasters("_repeat\\.tif$", path_repeat)

  transitions <- band_files[str_detect(band_files, "_transitions\\.rds$")] |>
    map(readRDS) |>
    reduce(`+`)
  n_pairs <- length(years) - 1
  tibble(
    year_from = rep(head(years, -1), each = 256^2),
    code = rep(seq_len(256^2) - 1, times = n_pairs),
    count = as.vector(transitions)
  ) |>
    filter(count > 0) |>
    transmute(year_from, from = code %/% 256, to = code %% 256, count) |>
    write_csv(path_transitions)

  # check: the 500 m class counts must add up to the full-resolution pixel
  # counts
  counts <- map(years, count_classes) |> list_rbind()
  check_counts <- years |>
    map(\(year) {
      totals <- global(rast(path_class_counts(year)), "sum")
      tibble(year = year, layer = rownames(totals), count_500m = totals$sum)
    }) |>
    list_rbind() |>
    filter(layer != "farmland") |>
    mutate(value = as.integer(str_remove(layer, "class_"))) |>
    left_join(counts |> select(year, value, count), by = c("year", "value")) |>
    mutate(count = coalesce(count, 0))

  mismatch <- check_counts |> filter(count_500m != count)
  if (nrow(mismatch) > 0) {
    print(mismatch)
    stop("500 m class counts differ from the full-resolution pixel counts.")
  }
  message("Checks passed: 500 m class counts match the pixel counts.")

  as.character(c(paths_counts, path_repeat, path_transitions))
}
