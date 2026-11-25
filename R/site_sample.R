# Random sample of arable pixels of the DLR CropTypes maps, the basis of the
# site profiles of the crops (target site_sample):
#
# - results/site_sample.parquet: one row per sampled 10 m pixel with its
#   coordinates (pixel centre, reference CRS) and its DLR class in every year
#   (columns crop_<year>)
#
# Pixels, not cells: the site properties are later read at each point at
# their own resolution, so soils or slopes within a 500 m cell are not
# averaged. A pixel is arable land if it grew an arable crop
# (arable_values) in at least one year; the sample is uniform over these
# pixels, so it is proportional to the area. site_sample_n and
# site_sample_seed in definitions.yml.

path_site_sample <- "results/site_sample.parquet"

# croptypes_files: the reprojected maps of all years (target croptypes), in
# the order of years; all years share one grid (R/croptypes.R)
sample_site_pixels <- function(croptypes_files, definitions, legend_file) {
  use_context(definitions, legend_file)
  n_target <- definitions$site_sample_n
  maps <- rast(croptypes_files)
  names(maps) <- str_c("crop_", years)

  set.seed(definitions$site_sample_seed)
  sampled <- list()
  n_found <- 0
  # random cells in batches, until enough of them are arable; cells are
  # sorted, so the tiles of the maps are read in order
  while (n_found < n_target) {
    cells <- sort(unique(sample.int(ncell(maps), 2 * n_target, replace = TRUE)))
    values <- terra::extract(maps, cells)
    arable <- rowSums(sapply(values, \(v) v %in% arable_values)) > 0
    batch <- tibble(cell = cells[arable]) |>
      bind_cols(as_tibble(values[arable, , drop = FALSE]))
    sampled[[length(sampled) + 1]] <- batch
    n_found <- n_found + nrow(batch)
    message(str_glue("{format(Sys.time(), '%H:%M')} {n_found} arable pixels"))
  }

  sample <- list_rbind(sampled) |>
    distinct(cell, .keep_all = TRUE) |>
    slice_sample(n = n_target)
  xy <- xyFromCell(maps, sample$cell)

  sample <- sample |>
    mutate(point = row_number(), x = xy[, 1], y = xy[, 2], .before = 1) |>
    select(-cell) |>
    mutate(across(starts_with("crop_"), as.integer))

  dir.create("results", showWarnings = FALSE)
  arrow::write_parquet(sample, path_site_sample)
  path_site_sample
}

# check of the sample: the share of each crop in the sample against its
# share in the pixel counts of the full maps, per year (target
# site_sample_check; tar_read(site_sample_check)). With 10^6 points the
# shares of the main crops agree to about a tenth of a percentage point
check_site_sample <- function(site_sample, pixel_count_files, definitions, legend_file) {
  use_context(definitions, legend_file)
  sample <- arrow::read_parquet(site_sample)

  sample_shares <- sample |>
    pivot_longer(starts_with("crop_"), names_to = "year", names_prefix = "crop_",
                 values_to = "value") |>
    mutate(year = as.integer(year)) |>
    filter(value %in% arable_values) |>
    count(year, value) |>
    group_by(year) |>
    mutate(share_sample = n / sum(n)) |>
    ungroup()

  map(years, count_classes) |>
    list_rbind() |>
    filter(value %in% arable_values) |>
    group_by(year) |>
    mutate(share_maps = count / sum(count)) |>
    ungroup() |>
    select(year, value, class, share_maps) |>
    left_join(sample_shares |> select(year, value, share_sample), by = c("year", "value")) |>
    mutate(
      share_sample = coalesce(share_sample, 0),
      difference_pp = 100 * (share_sample - share_maps)
    ) |>
    arrange(year, desc(share_maps))
}
