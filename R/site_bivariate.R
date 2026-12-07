# Bivariate maps: crop share against the crop's most distinctive site
# property, per hexagon (target site_bivariate; plot in plots_site_bivariate)
#
# For each of the site_map_crops largest crops: its top-ranked numeric site
# property of the rank grid (R/site_overview.R), oriented so that "high" is
# the direction the crop prefers (properties where the crop grows at lower
# values are reversed). Both the crop share and the property (weighted mean
# of the points) per hexagon are split into thirds of the arable land and
# combined in a 3 x 3 colour scheme:
#
# - both high (dark): the crop grows where its preferred site is
# - crop high, site low: grown without the preferred site (other drivers)
# - site high, crop low: preferred site without the crop (potential, or
#   other limits)
#
# - results/site_bivariate.parquet: hexagon x crop, crop share, property,
#   their thirds

# colours of the 3 x 3 classes (site third, crop third), after Stevens:
# site from grey to blue, crop from grey to green
bivariate_colours <- c(
  "1-1" = "#e8e8e8", "2-1" = "#b5c0da", "3-1" = "#6c83b5",
  "1-2" = "#b8d6be", "2-2" = "#90b2b3", "3-2" = "#567994",
  "1-3" = "#73ae80", "2-3" = "#5a9178", "3-3" = "#2a5a5b"
)

# thirds of x weighted by w (each third holds a third of the weight)
weighted_thirds <- function(x, w) {
  breaks <- weighted_quantile(x, w, c(1 / 3, 2 / 3))
  findInterval(x, breaks, left.open = TRUE) + 1L
}

compute_site_bivariate <- function(site_table, site_importance, definitions, legend_file,
                                   states) {
  use_context(definitions, legend_file, states)
  table <- arrow::read_parquet(site_table)
  importance <- arrow::read_parquet(site_importance[1])
  groups <- arrow::read_parquet(site_importance[2])
  weights <- site_weights(table)
  arable <- weights$base > 0
  base <- weights$base[arable]
  hex <- point_hexagons(table[arable, ], states, definitions$site_residual_hex_km2)

  crop_area <- map_dbl(weights$crops, sum)
  crops <- names(sort(crop_area, decreasing = TRUE))[seq_len(min(
    definitions$site_map_crops, length(crop_area)
  ))]
  # top-ranked numeric property per crop
  # (environmental properties only: whether a plant is where a crop is, or
  # the crop where the plant is, is not clear)
  numeric <- groups |> filter(str_starts(group, "g"), !driver) |> pull(variable)
  top <- rank_site_properties(importance |> filter(variable %in% numeric), groups, 1)

  bivariate <- map(crops, \(v) {
    property <- top |> filter(value == as.integer(v))
    x <- table[[property$variable]][arable]
    w <- weights$crops[[v]][arable]
    tibble(hex = hex, base = base, w = w, x = x) |>
      filter(!is.na(hex)) |>
      summarise(
        points = n(),
        share = sum(w) / sum(base),
        site = weighted.mean(x, base, na.rm = TRUE),
        base = sum(base),
        .by = hex
      ) |>
      filter(points >= 20, !is.na(site)) |>
      mutate(
        value = as.integer(v),
        variable = property$variable,
        direction = property$direction,
        # "high" = the direction the crop prefers
        site_third = weighted_thirds(site * property$direction, base),
        crop_third = weighted_thirds(share, base)
      )
  }) |>
    list_rbind()

  dir.create("results", showWarnings = FALSE)
  path <- "results/site_bivariate.parquet"
  arrow::write_parquet(bivariate, path)
  path
}

plot_site_bivariate <- function(site_bivariate, variables, definitions, legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  bivariate <- arrow::read_parquet(site_bivariate)
  hexagons <- site_hexagons(states, definitions$site_residual_hex_km2)

  facets <- bivariate |>
    summarise(area = sum(share * base), .by = c(value, variable, direction)) |>
    left_join(legend |> select(value, class), by = "value") |>
    left_join(variables |> select(variable = name, short), by = "variable") |>
    arrange(desc(area)) |>
    mutate(label = fct_inorder(str_c(
      class, "\n", short, if_else(direction > 0, " high", " low")
    )))

  d <- bivariate |>
    mutate(class = str_c(site_third, "-", crop_third)) |>
    left_join(facets |> select(value, label), by = "value") |>
    left_join(hexagons, by = "hex") |>
    st_as_sf()

  maps <- d |>
    ggplot() +
    geom_sf(aes(fill = class), colour = NA, show.legend = FALSE) +
    geom_sf(data = states, fill = NA, colour = "grey40", linewidth = 0.15) +
    scale_fill_manual(values = bivariate_colours) +
    facet_wrap(~label, ncol = 4) +
    coord_sf(datum = NA) +
    theme_maps() +
    theme(strip.text = element_text(face = "bold", size = rel(0.9)))

  key <- expand_grid(site_third = 1:3, crop_third = 1:3) |>
    mutate(class = str_c(site_third, "-", crop_third)) |>
    ggplot(aes(site_third, crop_third, fill = class)) +
    geom_tile(show.legend = FALSE) +
    scale_fill_manual(values = bivariate_colours) +
    scale_x_continuous(breaks = c(1, 3), labels = c("less", "more")) +
    scale_y_continuous(breaks = c(1, 3), labels = c("low", "high")) +
    labs(x = "Preferred values \u2192", y = "Crop share \u2192") +
    coord_equal() +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.title = element_text(size = rel(0.8)),
          axis.text = element_text(size = rel(0.7)))

  plot <- (maps | (plot_spacer() / key / plot_spacer() +
                     plot_layout(heights = c(1, 0.6, 1)))) +
    plot_layout(widths = c(1, 0.16)) +
    plot_annotation(
      title = "Are the crops grown where their preferred conditions are?",
      subtitle = str_glue(
        "Crop share against the crop's most distinctive numeric property (rank 1 of the ",
        "rank grid, environmental properties only), per hexagon of ",
        "{definitions$site_residual_hex_km2} km\u00B2; both in thirds of the arable land. ",
        "The property axis points to the values the crop prefers (\"low\": the crop grows ",
        "at lower values). Dark: crop and preferred values coincide; green: crop without ",
        "them (other drivers); blue: preferred values without much of the crop."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT, MaStR, OpenStreetMap. Borders: Natural Earth."
      ),
      theme = theme_maps()
    )
  n_row <- ceiling(nlevels(facets$label) / 4)
  save_plot("plots/07_site_maps/site_bivariate.png", plot, width = 18, height = 2.5 + 5.2 * n_row,
            dpi = 300, bg = "white")
  logged_plots()
}
