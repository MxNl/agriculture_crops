# Overview plots of the site profiles (target plots_site_overview; data from
# R/site_overview.R and R/site_profiles.R; returns the paths of the plots):
#
# - plots/06_site_profiles/site_rank_grid.png: per crop the most distinctive site properties,
#   ranked, with their importance; site_rank_grid_environment.png the same
#   without the non-site drivers
# - plots/06_site_profiles/site_niches.png: shift of the medians (as site_profiles_shift.png)
#   with crops and properties ordered by similarity (dendrograms)
# - plots/06_site_profiles/site_profile_shapes.png: per crop (one row of panels) the shift of
#   each property as a filled area around 0, a compact profile shape
# - plots/07_site_maps/site_regions_k<k>.png: site regions of the arable land (map), their
#   site properties and crop mix, per k of site_regions_k;
#   site_regions_k_choice.png the silhouette and explained variance per k

# colours of the property groups
site_group_colours <- c(
  soil = "#A8754B", terrain = "#7D8A4E", climate = "#3F7FB5", hydrology = "#2E9C94",
  agriculture = "#9A6FB0"
)

# segments of a dendrogram (hclust): x = leaf positions 1..n in the order
# of the tree, y = merge height
dendro_segments <- function(hc) {
  n <- length(hc$order)
  leaf_x <- numeric(n)
  leaf_x[hc$order] <- seq_len(n)
  node_x <- numeric(n - 1)
  position <- \(i) if (i < 0) c(leaf_x[-i], 0) else c(node_x[i], hc$height[i])
  map(seq_len(n - 1), \(i) {
    a <- position(hc$merge[i, 1])
    b <- position(hc$merge[i, 2])
    node_x[i] <<- (a[1] + b[1]) / 2
    h <- hc$height[i]
    tibble(x = c(a[1], b[1], a[1]), xend = c(a[1], b[1], b[1]),
           y = c(a[2], b[2], h), yend = c(h, h, h))
  }) |>
    list_rbind()
}

plot_site_overview <- function(site_importance, site_profiles, site_regions, variables,
                               category_labels, definitions, legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()

  importance <- arrow::read_parquet(site_importance[1])
  groups <- arrow::read_parquet(site_importance[2])
  profiles <- arrow::read_parquet(site_profiles[1])

  crops <- crop_labels(importance)
  element_crops <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  caption_site <- str_c(
    "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR (B\u00DCK200/250, ",
    "H\u00DCK250, SQR1000), SoilGrids 2.0 (ISRIC), DWD, Hengl & Parente (2021), KIT."
  )
  sample_text <- str_glue(
    "{scales::label_comma()(definitions$site_sample_n)} sample points (random arable 10 m pixels), ",
    "weighted by their years with a crop ({min(years)}\u2013{max(years)})"
  )
  info <- variables |> select(variable = name, short, group, type)
  # class labels of categorical properties without their code (soil types)
  class_label <- function(variable, class) {
    label <- category_labels$label[match(str_c(variable, class),
                                         str_c(category_labels$variable, category_labels$class))]
    label <- if_else(variable == "soil_type", str_remove(label, "^\\S+\\s*"), label)
    str_trunc(coalesce(na_if(label, ""), class), 18)
  }

  # 1. rank grid: all properties, and the environmental ones only (whether a
  # processing or biogas plant is where a crop is grown, or the crop where
  # the plant is, is not clear) -------------------------------------------------------
  n_rank <- definitions$site_rank_n
  drivers <- groups$variable[groups$driver]
  for (variant in c("all", "environment")) {
    imp_variant <- if (variant == "all") importance else filter(importance, !variable %in% drivers)
    ranked <- rank_site_properties(imp_variant, groups, n_rank) |>
      left_join(info, by = "variable") |>
      left_join(crops |> select(value, crop_label), by = "value") |>
      mutate(
        crop_label = factor(crop_label, levels = rev(levels(crops$crop_label))),
        label = if_else(
          type == "numeric",
          str_c(short, if_else(direction > 0, " \u2191", " \u2193")),
          str_c(short, ": ", class_label(variable, top_class))
        ),
        label = str_c(label, "\n", scales::label_percent(accuracy = 1)(importance))
      )

    plot_rank <- ranked |>
      ggplot(aes(rank, crop_label)) +
      geom_tile(aes(fill = group, alpha = importance), colour = "white", linewidth = 0.8) +
      geom_text(aes(label = label), size = 3.3, lineheight = 0.9, colour = "grey10") +
      scale_fill_manual(values = site_group_colours, name = NULL,
                        breaks = names(site_group_colours), labels = str_to_sentence) +
      scale_alpha_continuous(range = c(0.12, 0.85), guide = "none") +
      scale_x_continuous(breaks = seq_len(n_rank), position = "top", expand = expansion(0)) +
      labs(
        title = if (variant == "all") {
          "Which site properties set the crops apart?"
        } else {
          "Which environmental site properties set the crops apart?"
        },
        subtitle = str_glue(
          "Per crop the {n_rank} {if (variant == 'all') 'site properties and drivers' else ",
          "'soil, terrain, climate and hydrology properties (without processing and biogas ",
          "plants and livestock)'} whose distribution differs most from all ",
          "arable land, ranked. Number: share of the crop's area that would have to move ",
          "to other classes of the property to be distributed like all arable land ",
          "(darker = larger). \u2191/\u2193: grown at higher/lower values; ",
          "categories: the most over-represented class. Of properties correlated by ",
          "|r| \u2265 {definitions$site_redundancy_r}, only the most distinctive is ranked. ",
          "{sample_text}."
        ),
        caption = caption_site,
        x = "Rank",
        y = NULL
      ) +
      theme_charts() +
      theme(
        panel.grid = element_blank(),
        axis.text.y.left = element_crops,
        legend.position = "bottom"
      )
    save_plot(
      if (variant == "all") "plots/06_site_profiles/site_rank_grid.png" else "plots/06_site_profiles/site_rank_grid_environment.png",
      plot_rank, width = 4 + 2 * n_rank, height = 4 + 0.5 * nlevels(crops$crop_label),
      dpi = 300, bg = "white"
    )
  }

  # 2. site niches: clustered shift heat map ----------------------------------------------
  shift <- profiles |>
    left_join(info, by = "variable") |>
    left_join(crops |> select(value, crop_label), by = "value") |>
    mutate(
      crop_label = as.character(crop_label),
      variable_label = str_c("{", site_group_colours[group], " \u25A0} ", short)
    )
  m <- shift |>
    select(crop_label, variable_label, shift) |>
    pivot_wider(names_from = variable_label, values_from = shift) |>
    column_to_rownames("crop_label") |>
    as.matrix()
  m[is.na(m)] <- 0
  hc_crops <- hclust(dist(m), method = "ward.D2")
  hc_vars <- hclust(dist(t(m)), method = "ward.D2")

  crop_order <- rownames(m)[hc_crops$order]
  var_order <- colnames(m)[hc_vars$order]
  heat <- shift |>
    mutate(
      crop_label = factor(crop_label, levels = crop_order),
      variable_label = factor(variable_label, levels = var_order)
    ) |>
    ggplot(aes(variable_label, crop_label, fill = shift)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    scale_fill_shift(definitions) +
    scale_x_discrete(expand = expansion(0)) +
    scale_y_discrete(expand = expansion(0)) +
    labs(x = NULL, y = NULL) +
    theme_charts() +
    theme(
      panel.grid = element_blank(),
      axis.text.y.left = element_crops,
      axis.text.x.bottom = marquee::element_marquee(
        angle = 90, hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
      ),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.title.position = "top"
    )
  # dendrograms: properties above, crops to the right
  dendro_theme <- theme_void() + theme(plot.margin = margin(0, 0, 0, 0))
  tree_vars <- dendro_segments(hc_vars) |>
    ggplot() +
    geom_segment(aes(x, y, xend = xend, yend = yend), colour = "grey40", linewidth = 0.3) +
    scale_x_continuous(limits = c(0.5, ncol(m) + 0.5), expand = expansion(0)) +
    dendro_theme
  tree_crops <- dendro_segments(hc_crops) |>
    ggplot() +
    geom_segment(aes(y, x, xend = yend, yend = xend), colour = "grey40", linewidth = 0.3) +
    scale_y_continuous(limits = c(0.5, nrow(m) + 0.5), expand = expansion(0)) +
    dendro_theme

  plot_niches <- tree_vars + plot_spacer() + heat + tree_crops +
    plot_layout(ncol = 2, widths = c(1, 0.08), heights = c(0.1, 1)) +
    plot_annotation(
      title = "Site niches of the crops",
      subtitle = str_glue(
        "Shift of each crop's median site property: its percentile on all arable land ",
        "minus 50 (as in the profiles); crops and properties ordered by similarity (dendrograms): crops ",
        "with similar site preferences, and properties that separate the crops alike, ",
        "stand together. {sample_text}."
      ),
      caption = caption_site,
      theme = theme_charts()
    )
  save_plot("plots/06_site_profiles/site_niches.png", plot_niches, width = 6 + 0.38 * ncol(m),
            height = 8 + 0.42 * nrow(m), dpi = 300, bg = "white")

  # 2b. profile shapes: one panel per crop, the shift of each property as a
  # filled area around 0 (one property per group of correlated ones)
  theme_levels <- names(site_group_colours)
  shape_vars <- groups |>
    filter(variable == representative, str_starts(group, "g")) |>
    select(variable) |>
    left_join(info, by = "variable") |>
    filter(variable %in% profiles$variable) |>
    mutate(group = factor(group, levels = theme_levels)) |>
    arrange(group, match(variable, variables$name)) |>
    mutate(position = rev(seq_along(variable)))
  shapes <- profiles |>
    inner_join(shape_vars |> select(variable, position), by = "variable") |>
    left_join(crops |> select(value, crop_label), by = "value") |>
    mutate(crop_label = factor(crop_label, levels = levels(crops$crop_label))) |>
    arrange(crop_label, position) |>
    left_join(shape_vars |> select(variable, group), by = "variable")
  # the area filled per theme; each piece extended to the midpoint to the
  # next theme, so the pieces join
  joints <- shapes |>
    mutate(next_shift = lead(shift), next_group = lead(group), .by = crop_label) |>
    filter(!is.na(next_group), next_group != group) |>
    transmute(crop_label, position = position + 0.5, shift = (shift + next_shift) / 2,
              group_a = group, group_b = next_group) |>
    pivot_longer(c(group_a, group_b), values_to = "group") |>
    select(-name)
  areas <- bind_rows(shapes, joints) |>
    arrange(crop_label, position)

  plot_shapes <- shapes |>
    ggplot(aes(y = position)) +
    geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.3) +
    geom_ribbon(aes(xmin = 0, xmax = shift, fill = group), data = areas,
                orientation = "y", alpha = 0.85) +
    scale_fill_manual(values = site_group_colours, breaks = theme_levels,
                      labels = str_to_sentence, name = NULL) +
    geom_path(aes(x = shift), colour = "grey10", linewidth = 0.3) +
    scale_x_continuous(limits = c(-0.4, 0.4), oob = scales::squish, breaks = c(-0.3, 0, 0.3),
                       labels = c("\u221230", "0", "+30")) +
    scale_y_continuous(breaks = shape_vars$position, labels = shape_vars$short,
                       expand = expansion(0)) +
    facet_wrap(~crop_label, nrow = 1) +
    labs(
      title = "Site profiles of the crops",
      subtitle = str_glue(
        "Shift of the crop's median site property: its percentile on all arable land minus ",
        "50 (left: lower values than on average, right: higher). One property of each group of ",
        "correlated ones. {sample_text}."
      ),
      caption = caption_site,
      x = NULL,
      y = NULL
    ) +
    theme_charts() +
    theme(
      panel.grid = element_blank(),
      panel.spacing.x = unit(3, "pt"),
      strip.text = marquee::element_marquee(
        angle = 90, hjust = 0, style = marquee::classic_style(margin = marquee::trbl(0))
      ),
      axis.text.x = element_text(size = rel(0.6)),
      axis.text.y = element_text(size = rel(0.75)),
      legend.position = "bottom"
    )
  save_plot("plots/06_site_profiles/site_profile_shapes.png", plot_shapes,
            width = 3 + 0.85 * nlevels(crops$crop_label), height = 4 + 0.22 * nrow(shape_vars),
            dpi = 300, bg = "white")

  # 2c. the same as butterfly bars: one bar per property, bars without gaps,
  # so they form a contiguous area
  plot_bars <- plot_shapes
  plot_bars$layers <- list(
    geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.3),
    geom_col(aes(x = shift, fill = group), orientation = "y", width = 1, alpha = 0.85)
  )
  save_plot("plots/06_site_profiles/site_profile_bars.png", plot_bars,
            width = 3 + 0.85 * nlevels(crops$crop_label), height = 4 + 0.22 * nrow(shape_vars),
            dpi = 300, bg = "white")

  # 3. site regions, one plot per k ---------------------------------------------------------
  diagnostics <- arrow::read_parquet(site_regions[str_detect(site_regions, "diagnostics")])
  for (k in diagnostics$k[diagnostics$chosen]) {
    file_k <- \(stem) site_regions[str_detect(site_regions, str_c("/", stem, "_k", k, "\\.parquet$"))]
    points <- arrow::read_parquet(file_k("site_regions")) |> filter(!is.na(region))
    region_profiles <- arrow::read_parquet(file_k("site_region_profiles")) |>
      left_join(info, by = "variable")
    region_crops <- arrow::read_parquet(file_k("site_region_crops"))
    k_text <- str_glue(
      "{k} regions (silhouette and explained variance of k = ",
      "{min(diagnostics$k)}\u2013{max(diagnostics$k)} in site_regions_k_choice.png)"
    )
    region_colours <- strata_colours(k)

    # region names: the three properties farthest from the average, with
    # direction
    region_names <- region_profiles |>
      slice_max(abs(score), n = 3, by = region, with_ties = FALSE) |>
      arrange(region, desc(abs(score))) |>
      summarise(
        name = str_flatten(str_c(short, if_else(score > 0, " \u2191", " \u2193")), " \u00B7 "),
        .by = region
      ) |>
      left_join(
        region_crops |> distinct(region, base_share),
        by = "region"
      ) |>
      mutate(
        legend = str_c(region, ": ", name, " (", scales::label_percent(accuracy = 1)(base_share), ")"),
        axis = str_c("{", region_colours[region], " \u25A0} ", region)
      )

    # map: the most frequent region of the sample points per 2 km cell
    cell <- 2000
    map_cells <- points |>
      mutate(x = (floor(x / cell) + 0.5) * cell, y = (floor(y / cell) + 0.5) * cell) |>
      count(x, y, region) |>
      slice_max(n, n = 1, by = c(x, y), with_ties = FALSE) |>
      # a complete grid for geom_raster (empty cells transparent)
      complete_raster_axes()
    plot_map <- map_cells |>
      ggplot(aes(x, y, fill = factor(region))) +
      geom_raster(na.rm = TRUE) +
      geom_borders() +
      scale_fill_manual(values = region_colours, na.value = NA, guide = "none") +
      coord_equal() +
      theme_maps()
    # the legend with room for 12 regions: the map keeps its size and
    # position whatever k
    plot_map <- plot_map / fixed_legend(region_colours, region_names$legend[order(region_names$region)]) +
      plot_layout(heights = c(3.6, 1))

    axis_regions <- marquee::element_marquee(
      hjust = 0.5, style = marquee::classic_style(align = "center", margin = marquee::trbl(0))
    )
    # the properties that separate the regions: at least 10 % of their
    # variance between the regions (eta^2)
    eta2_min <- 0.1
    profile_vars <- region_profiles |>
      distinct(variable, eta2) |>
      filter(eta2 >= eta2_min) |>
      pull(variable)
    plot_profile <- region_profiles |>
      filter(variable %in% profile_vars) |>
      mutate(
        short = factor(short, levels = rev(unique(short[order(group, short)]))),
        region = factor(region_names$axis[match(region, region_names$region)],
                        levels = region_names$axis)
      ) |>
      ggplot(aes(region, short, fill = score)) +
      geom_tile(colour = "white", linewidth = 0.4) +
      scale_fill_gradientn(
        colours = scico::scico(256, palette = "vik"), limits = c(-1.2, 1.2),
        oob = scales::squish, name = "Mean score\n(0 = arable land\naverage)"
      ) +
      scale_x_discrete(position = "top") +
      labs(x = NULL, y = NULL,
           title = str_glue("Site properties separating the regions (\u2265 {eta2_min * 100}% ",
                            "of their variance between regions)")) +
      theme_charts() +
      theme(panel.grid = element_blank(), axis.text.x.top = axis_regions,
            plot.title = element_text(size = rel(0.9)))

    plot_mix <- region_crops |>
      left_join(crops |> select(value, crop_label), by = "value") |>
      mutate(
        crop_label = factor(crop_label, levels = rev(levels(crops$crop_label))),
        region = factor(region_names$axis[match(region, region_names$region)],
                        levels = region_names$axis)
      ) |>
      ggplot(aes(region, crop_label, fill = ratio)) +
      geom_tile(colour = "white", linewidth = 0.4) +
      scale_fill_ratio(definitions, name = "Selection ratio\n(1 = as on all\narable land)") +
      scale_x_discrete(position = "top") +
      labs(x = NULL, y = NULL, title = "Crops") +
      theme_charts() +
      theme(panel.grid = element_blank(), axis.text.x.top = axis_regions,
            axis.text.y.left = element_crops, plot.title = element_text(size = rel(0.9)))

    # both columns as fixed cells: the labels on the right do not move the map
    plot_regions <- (wrap_elements(full = plot_map) |
                       wrap_elements(full = plot_profile / plot_mix +
                                       plot_layout(heights = c(1, 1.8)))) +
      plot_layout(widths = c(1.2, 1)) +
      plot_annotation(
        title = str_glue("Site regions of the arable land ({k} regions)"),
        subtitle = str_glue(
          "Arable land grouped into regions of similar site properties (k-means of ",
          "{nrow(region_profiles |> distinct(variable))} environmental properties, one of each ",
          "group of correlated ones, as rank scores); {k_text}. Map: the most frequent region ",
          "per 2 km cell. ",
          "Right: the regions' mean scores and how often each crop is grown in a region ",
          "compared with all arable land. Legend: properties farthest from the average ",
          "and share of the arable land."
        ),
        caption = caption_site,
        theme = theme_charts()
      )
    save_plot(str_glue("plots/07_site_maps/site_regions_k{k}.png"), plot_regions, width = 22, height = 16,
              dpi = 300, bg = "white")
  }

  # the choice of the number of regions
  plot_k <- diagnostics |>
    pivot_longer(c(silhouette, explained), names_to = "measure") |>
    mutate(measure = factor(measure, levels = c("silhouette", "explained"), labels = c(
      "Mean silhouette width (separation of the regions)",
      "Share of the variance between the regions"
    ))) |>
    ggplot(aes(k, value)) +
    geom_line(colour = "grey40") +
    geom_point(aes(colour = chosen), size = 2.5, show.legend = FALSE) +
    scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = definitions$specialty_colour)) +
    scale_x_continuous(breaks = diagnostics$k) +
    facet_wrap(~measure, ncol = 1, scales = "free_y") +
    labs(
      title = "How many site regions?",
      subtitle = str_glue(
        "k-means with k regions on a subsample of 50,000 sample points. Silhouette: how much ",
        "closer a sample point is to its own region than to the nearest other one (\u22121 to 1), ",
        "the mean of 5,000 sample points; the chosen k ({str_flatten(diagnostics$k[diagnostics$chosen], ' and ')}) ",
        "marked. The share of the variance ",
        "between the regions always grows with k."
      ),
      x = "Number of regions k", y = NULL
    ) +
    theme_charts()
  save_plot("plots/07_site_maps/site_regions_k_choice.png", plot_k, width = 10, height = 8, dpi = 300,
            bg = "white")

  logged_plots()
}
