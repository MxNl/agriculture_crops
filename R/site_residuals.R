# Where are crops grown more or less than their site suggests? (target
# site_residuals; plot in target plots_site_residuals)
#
# 1. Site types: k-means (site_types_k, about 100) of the arable sample points
#    on the same site scores as the site regions (R/site_overview.R), so each
#    type is a narrow combination of soil, terrain, climate and hydrology.
# 2. Expected crop years of a point: its arable years times the crop's share
#    in its site type over all of Germany ("if crops were distributed by
#    site type only").
# 3. Per hexagon (site_residual_hex_km2): observed / expected crop share.
#    > 1: more of the crop than the site suggests, pointing to other drivers
#    (processing plants, biogas, farm structure, tradition); < 1: less.
#
# The share of the regional variation of a crop's share that the site types
# explain (weighted R^2 over the hexagons) is given per crop.
#
# - results/site_residuals.parquet: hexagon x crop, arable points, observed
#   and expected crop share

# hexagons of a given area over the states (st_make_grid() takes the
# distance between opposite edges, area = sqrt(3) / 2 * d^2)
site_hexagons <- function(states, km2) {
  d <- sqrt(2 * km2 * 1e6 / sqrt(3))
  hexagons <- st_make_grid(states, cellsize = d, square = FALSE)
  st_sf(hex = seq_along(hexagons), geometry = hexagons) |>
    st_filter(st_union(states))
}

# the hexagon of each point of a table (columns x, y in the CRS of states)
point_hexagons <- function(table, states, km2) {
  hexagons <- site_hexagons(states, km2)
  points <- st_as_sf(table[, c("x", "y")], coords = c("x", "y"), crs = st_crs(states))
  st_join(points, hexagons, join = st_intersects)$hex
}

compute_site_residuals <- function(site_table, site_importance, definitions, legend_file,
                                   states) {
  use_context(definitions, legend_file, states)
  table <- arrow::read_parquet(site_table)
  groups <- arrow::read_parquet(site_importance[2])
  weights <- site_weights(table)
  scores <- site_scores(table, groups)
  arable <- weights$base > 0

  type <- kmeans_large(as.matrix(scores[arable, ]), definitions$site_types_k,
                       definitions$site_sample_seed)
  base <- weights$base[arable]
  base_type <- tapply(base, type, sum)

  # the crops of the maps: the largest by area
  crop_area <- map_dbl(weights$crops, sum)
  crops <- names(sort(crop_area, decreasing = TRUE))[seq_len(min(
    definitions$site_map_crops, length(crop_area)
  ))]

  hex <- point_hexagons(table[arable, ], states, definitions$site_residual_hex_km2)

  residuals <- map(crops, \(v) {
    w <- weights$crops[[v]][arable]
    share_type <- tapply(w, type, sum) / base_type
    expected <- as.numeric(share_type[as.character(type)]) * base
    tibble(hex = hex, base = base, observed = w, expected = expected) |>
      filter(!is.na(hex)) |>
      summarise(
        points = n(),
        observed = sum(observed) / sum(base),
        expected = sum(expected) / sum(base),
        base = sum(base),
        .by = hex
      ) |>
      mutate(value = as.integer(v))
  }) |>
    list_rbind()

  dir.create("results", showWarnings = FALSE)
  path <- "results/site_residuals.parquet"
  arrow::write_parquet(residuals, path)
  path
}

plot_site_residuals <- function(site_residuals, definitions, legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  residuals <- arrow::read_parquet(site_residuals)
  hexagons <- site_hexagons(states, definitions$site_residual_hex_km2)
  min_points <- 20

  # per crop: the share of the regional variation the site types explain
  # (weighted R^2 over the hexagons), and the national share
  fit <- residuals |>
    filter(points >= min_points) |>
    summarise(
      national = weighted.mean(observed, base),
      r2 = 1 - sum(base * (observed - expected)^2) / sum(base * (observed - national)^2),
      area = sum(observed * base),
      .by = value
    ) |>
    left_join(legend |> select(value, class), by = "value") |>
    arrange(desc(area)) |>
    mutate(label = fct_inorder(str_c(
      class, "\nsite types explain ", scales::label_percent(accuracy = 1)(pmax(r2, 0))
    )))

  d <- residuals |>
    filter(points >= min_points) |>
    # (a hexagon without the crop: ratio 0, shown as the lowest class)
    filter(expected > 0) |>
    mutate(ratio = pmin(pmax(observed / expected, 1 / 4), 4)) |>
    left_join(fit |> select(value, label), by = "value") |>
    left_join(hexagons, by = "hex") |>
    st_as_sf()

  plot <- d |>
    ggplot() +
    geom_sf(aes(fill = ratio), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey40", linewidth = 0.15) +
    scale_fill_ratio(definitions, name = "Observed / expected crop share\n(1 = as the sites suggest)") +
    facet_wrap(~label, ncol = 4) +
    coord_sf(datum = NA) +
    labs(
      title = "Where are crops grown more or less than their sites suggest?",
      subtitle = str_glue(
        "Expected share: each arable point gets its crop's share in its site type ",
        "({definitions$site_types_k} types of similar soil, terrain, climate and hydrology, ",
        "k-means) over all of Germany. Colour: observed / expected per hexagon of ",
        "{definitions$site_residual_hex_km2} km\u00B2 (with \u2265 {min_points} sample points); ",
        "green: more than the sites suggest, pointing to other drivers (processing ",
        "plants, biogas, farm structure). R\u00B2: share of the variation between the ",
        "hexagons that the site types explain."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
      )
    ) +
    theme_maps() +
    theme(
      strip.text = element_text(face = "bold", size = rel(0.9)),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.title.position = "top"
    )
  n_row <- ceiling(nlevels(fit$label) / 4)
  save_plot("plots/07_site_maps/site_residuals.png", plot, width = 16, height = 2.5 + 5.2 * n_row,
            dpi = 300, bg = "white")
  logged_plots()
}
