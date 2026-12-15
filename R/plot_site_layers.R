# Check of the site layers: one small map per variable with the state
# borders, to see that every layer is in place (projection, scale, nodata)
# (targets site_layer_preview, plots_site_layers):
#
# - plots/05_site_data/site_layers_check.png
#
# The layers are read downsampled (every n-th cell, overviews where a file
# has them), so even the 30 m layers load only ~10^5 cells.

# downsampled values of one layer in the reference CRS, as x, y, value;
# polygon layers as simplified polygons (shown in one colour)
preview_site_layer <- function(layer, variable, crs_reference, cells = 1e5) {
  target_crs <- str_c("EPSG:", crs_reference)
  if (variable$type %in% c("categorical", "key")) {
    polygons <- st_read(layer, quiet = TRUE) |>
      select(class = all_of(variable$field)) |>
      st_transform(target_crs) |>
      st_simplify(dTolerance = 1000)
    return(list(variable = variable, polygons = polygons))
  }

  r <- read_site_raster(layer, variable)
  small <- spatSample(r, size = cells, method = "regular", as.raster = TRUE)
  small <- project(small, target_crs, method = "near")
  # whole metres, so the snapped centres are exact multiples (even
  # intervals for geom_raster)
  cell <- round(res(small))
  values <- as.data.frame(small, xy = TRUE, na.rm = TRUE) |>
    as_tibble() |>
    set_names(c("x", "y", "value")) |>
    mutate(
      value = as_numbers(value) * variable$scale + variable$offset,
      # centres snapped to the cell grid (rounding after projecting)
      x = round(x / cell[1]) * cell[1],
      y = round(y / cell[2]) * cell[2]
    ) |>
    distinct(x, y, .keep_all = TRUE) |>
    # a complete grid for geom_raster (empty cells transparent)
    complete_raster_axes()
  list(variable = variable, values = values)
}

plot_site_layers <- function(previews, definitions, states, plants, biogas, livestock, vg250) {
  use_context(definitions, states = states)
  start_plot_log()
  box <- st_bbox(states)

  # the frame of every panel: state borders, extent, title
  frame <- function(base, title) {
    base +
      geom_sf(data = states, fill = NA, colour = "grey15", linewidth = 0.25) +
      coord_sf(xlim = box[c("xmin", "xmax")], ylim = box[c("ymin", "ymax")],
               crs = st_crs(states), datum = NA, expand = FALSE) +
      labs(title = str_wrap(title, 34)) +
      theme_maps() +
      theme(
        plot.title = element_text(size = rel(0.65), face = "plain", hjust = 0),
        legend.position = "bottom",
        legend.key.width = unit(1.2, "cm"),
        legend.key.height = unit(0.25, "cm"),
        legend.text = element_text(size = rel(0.55)),
        legend.title = element_text(size = rel(0.55)),
        plot.margin = margin(4, 4, 4, 4)
      )
  }

  panels <- map(previews, \(p) {
    v <- p$variable
    base <- ggplot()
    if (!is.null(p$polygons)) {
      base <- base +
        # one colour: the map shows coverage and position, not the classes
        geom_sf(data = p$polygons, fill = scico::scico(1, begin = 0.4, palette = "batlow"),
                colour = NA)
    } else {
      base <- base +
        geom_raster(aes(x, y, fill = value), data = p$values, na.rm = TRUE) +
        scico::scale_fill_scico(
          palette = "batlow", name = NULL,
          # 1st to 99th percentile, so outliers do not hide the pattern
          limits = quantile(p$values$value, c(0.01, 0.99), na.rm = TRUE),
          oob = scales::squish,
          na.value = NA
        )
    }
    frame(base, str_c(v$label, " \u00B7 ", v$source))
  })

  # non-site drivers (R/site_drivers.R)
  factories <- st_read(plants, quiet = TRUE)
  units <- st_read(biogas, quiet = TRUE)
  districts <- st_read(vg250, "districts", quiet = TRUE) |>
    left_join(read_csv(livestock, col_types = "cd"), by = "ags")
  panels <- c(panels, list(
    frame(
      ggplot() +
        geom_sf(aes(colour = type), data = factories, size = 1.2) +
        scale_colour_manual(values = c(starch = "#2E9C94", sugar = "#9A6FB0"), name = NULL),
      str_glue("Processing plants (OpenStreetMap): {sum(factories$type == 'sugar')} sugar, ",
               "{sum(factories$type == 'starch')} starch \u00B7 download")
    ),
    frame(
      ggplot() +
        geom_sf(aes(size = kw / 1000), data = units, alpha = 0.25, colour = "#9A6FB0",
                stroke = 0) +
        scale_size_area(max_size = 2.5, guide = "none"),
      str_glue("Biogas plants (MaStR): {nrow(units)} units, ",
               "{round(sum(units$kw) / 1e6, 1)} GW (size: capacity) \u00B7 download")
    ),
    frame(
      ggplot() +
        geom_sf(aes(fill = livestock_density), data = districts, colour = "white",
                linewidth = 0.05) +
        scico::scale_fill_scico(palette = "batlow", name = NULL, na.value = "grey85"),
      "Livestock units per ha farmland (district, 2020) \u00B7 share"
    )
  ))

  n_col <- 6
  plot <- wrap_plots(panels, ncol = n_col) +
    plot_annotation(
      title = "Site layers: check of position and values",
      subtitle = str_c(
        "Each layer downsampled to about 100,000 cells and projected to the ",
        "reference CRS, with the state borders; colours from the 1st to the ",
        "99th percentile. Source: share = fileshare, download = downloaded. Last ",
        "three panels: the non-site drivers."
      ),
      theme = theme_maps()
    )
  n_row <- ceiling(length(panels) / n_col)
  save_plot("plots/05_site_data/site_layers_check.png", plot, width = 3.2 * n_col,
            height = 3.9 * n_row + 1.2, dpi = 150, bg = "white")
  logged_plots()
}
