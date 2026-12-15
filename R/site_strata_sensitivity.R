# Sensitivity of the strata to the choices of the method (target
# strata_sensitivity; plot in plots_strata_sensitivity)
#
# The strata of one scenario (site_strata_sensitivity$base) recomputed with
# one choice changed at a time (site_strata_sensitivity$variants):
# - crop_weight: weight of the crop mix (scenario: site_strata_crop_weight)
# - equal_predictors: every site property weighted equally instead of by its
#   importance in the models
# - hex_km2: size of the hexagons (the minimum of points scaled with it)
# - sample_share: a random share of the sample points only
# - method: "kmeans" instead of Ward clustering
# - years: the crop mix of a period only (first and last year)
#
# Compared with the base on the arable sample points (each point gets the
# stratum of its hexagon, so hexagon sizes can be compared): adjusted Rand
# index, and per base stratum the Jaccard index of its best match. The
# bootstrap stability of the base strata (R/site_strata.R) is the reference
# for how much the strata change from resampling alone.
#
# - results/strata/sensitivity/sensitivity_summary.parquet: variant, label,
#   adjusted Rand index, number of hexagons
# - results/strata/sensitivity/sensitivity_jaccard.parquet: variant x base
#   stratum: Jaccard index and share of the base stratum in its best match
# - results/strata/sensitivity/sensitivity_hexagons.parquet: variant x
#   hexagon: hexagon size, stratum, colour matched to the base strata

# readable label of a variant
sensitivity_label <- function(v, definitions) {
  if (!is.null(v$label)) return(v$label)
  if (!is.null(v$crop_weight)) return(str_c("Crop weight ", scales::label_percent()(v$crop_weight)))
  if (isTRUE(v$equal_predictors)) return("Site properties weighted equally")
  if (!is.null(v$hex_km2)) return(str_c("Hexagons of ", v$hex_km2, " km\u00B2"))
  if (!is.null(v$sample_share)) {
    return(str_c(scales::label_percent()(v$sample_share), " of the sample points"))
  }
  if (identical(v$method, "kmeans")) return("k-means instead of Ward")
  if (!is.null(v$years)) return(str_c("Crop mix ", str_flatten(unlist(v$years), "\u2013")))
  v$name
}

compute_strata_sensitivity <- function(site_table, model_data, model_files, site_strata,
                                       scenarios, definitions, sensitivity, legend_file,
                                       states) {
  use_context(definitions, legend_file, states)
  settings <- sensitivity$site_strata_sensitivity
  base_name <- settings$base %||% scenarios$name[1]
  # with the k chosen for the base scenario
  scenario <- scenarios_k(scenarios, site_strata) |> filter(name == base_name)
  stopifnot("site_strata_sensitivity$base is not a scenario" = nrow(scenario) == 1)
  palette <- scenario_colours(site_strata, scenarios)
  base_colours <- strata_palette(palette, base_name)
  k <- scenario$k
  colours <- c(base_colours, strata_colours(12)[-seq_len(min(k, 12))])

  table <- arrow::read_parquet(site_table)
  hex_km2 <- definitions$site_strata_hex_km2

  # strata of one variant, per arable point of the table
  run <- \(v) {
    sc <- scenario
    if (!is.null(v$crop_weight)) sc$crop_weight <- as.numeric(v$crop_weight)
    km2 <- v$hex_km2 %||% hex_km2
    share <- v$sample_share %||% 1
    # the crop mix of the years of the variant (years: first and last), else
    # of the scenario
    years <- as.integer(unlist(v$years %||% scenario$years[[1]]))
    tab <- table |>
      select(!(starts_with("crop_") & !any_of(str_c("crop_", seq(years[1], years[2])))))
    if (share < 1) {
      set.seed(definitions$site_sample_seed)
      tab <- tab[sort(sample(nrow(tab), round(share * nrow(tab)))), ]
    }
    min_points <- max(5, round(definitions$site_strata_min_points * km2 / hex_km2 * share))
    f <- strata_features(tab, model_data, model_files, sc, definitions, states, hex_km2 = km2,
                         min_points = min_points,
                         equal_predictors = isTRUE(v$equal_predictors))
    stratum <- strata_cluster(f$x, k, f$hexagons$base, v$method %||% "ward",
                              definitions$site_sample_seed)
    list(
      points = tibble(point = tab$point[f$arable], hex = f$point_hex, w = f$base,
                      stratum = stratum[match(f$point_hex, f$hexagons$hex)]) |>
        filter(!is.na(stratum)),
      hexagons = tibble(hex_km2 = km2, hex = f$hexagons$hex, stratum = stratum)
    )
  }

  base <- run(list(name = "base"))
  results <- map(settings$variants, \(v) {
    message(str_glue("{format(Sys.time(), '%H:%M')} strata sensitivity: {v$name}"))
    r <- run(v)
    d <- inner_join(base$points |> select(point, base_stratum = stratum, w),
                    r$points |> select(point, stratum), by = "point")
    jaccard <- best_jaccard(d$base_stratum, d$stratum, d$w) |>
      transmute(variant = v$name, base_stratum = as.integer(class), jaccard, share)
    matched <- matched_colours(d$stratum, d$base_stratum, d$w, colours, k)
    list(
      summary = tibble(variant = v$name, label = sensitivity_label(v, definitions),
                       ari = adjusted_rand(d$base_stratum, d$stratum),
                       hexagons = nrow(r$hexagons)),
      jaccard = jaccard,
      hexagons = r$hexagons |>
        left_join(matched |> select(stratum, colour), by = "stratum") |>
        mutate(variant = v$name)
    )
  })

  summary <- bind_rows(
    tibble(variant = "base", label = str_c("Base: ", base_name), ari = 1,
           hexagons = nrow(base$hexagons)),
    map(results, "summary") |> list_rbind()
  )
  hexagons <- bind_rows(
    base$hexagons |> mutate(colour = base_colours[stratum], variant = "base"),
    map(results, "hexagons") |> list_rbind()
  )
  dir.create("results/strata/sensitivity", showWarnings = FALSE, recursive = TRUE)
  paths <- file.path("results/strata/sensitivity", str_c("sensitivity_",
                                                         c("summary", "jaccard", "hexagons"),
                                                         ".parquet"))
  arrow::write_parquet(summary |> mutate(base = base_name), paths[1])
  arrow::write_parquet(map(results, "jaccard") |> list_rbind(), paths[2])
  arrow::write_parquet(hexagons, paths[3])
  paths
}

plot_strata_sensitivity <- function(strata_sensitivity, site_strata, scenarios, variables,
                                    definitions, legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  summary <- arrow::read_parquet(strata_sensitivity[1])
  jaccard <- arrow::read_parquet(strata_sensitivity[2])
  hexagons <- arrow::read_parquet(strata_sensitivity[3])
  base_name <- summary$base[1]
  paths <- site_strata[str_detect(site_strata, str_c("/", base_name, "/"))]
  palette <- scenario_colours(site_strata, scenarios)
  colours <- strata_palette(palette, base_name)
  strata <- strata_names(paths, variables)
  stability <- arrow::read_parquet(paths[str_detect(paths, "strata_stability\\.parquet$")])
  k <- length(colours)

  # 1. maps: base and variants, colours matched to the base strata
  summary <- summary |>
    mutate(title = fct_inorder(if_else(
      variant == "base", label,
      str_c(label, "\nadjusted Rand index ", scales::label_number(accuracy = 0.01)(ari))
    )))
  hex_sf <- map(unique(hexagons$hex_km2), \(km2) {
    site_hexagons(states, km2) |>
      inner_join(hexagons |> filter(hex_km2 == km2), by = "hex", relationship = "one-to-many")
  }) |>
    do.call(what = rbind) |>
    left_join(summary |> select(variant, title), by = "variant")
  plot_maps <- hex_sf |>
    ggplot() +
    geom_sf(aes(fill = colour), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.1) +
    scale_fill_identity() +
    facet_wrap(~title, ncol = 4) +
    coord_sf(datum = NA) +
    theme_maps() +
    theme(strip.text = element_text(face = "bold", size = rel(0.8)))

  # 2. Jaccard index of each base stratum with its best match, and the
  # bootstrap stability as reference
  strata_axis <- str_c("{", colours, " \u25A0} ", strata$stratum, ": ", strata$name)
  levels_variant <- c("Bootstrap (stability)",
                      summary$label[summary$variant != "base"])
  heat <- bind_rows(
    stability |> transmute(label = "Bootstrap (stability)", base_stratum = stratum, jaccard),
    jaccard |> left_join(summary |> select(variant, label), by = "variant") |>
      select(label, base_stratum, jaccard)
  ) |>
    mutate(
      label = factor(label, levels = levels_variant),
      axis = factor(strata_axis[base_stratum], levels = rev(strata_axis))
    )
  axis_marquee <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  plot_heat <- heat |>
    ggplot(aes(label, axis, fill = jaccard)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = scales::label_number(accuracy = 0.01)(jaccard),
                  colour = jaccard > 0.6), size = 2.8, show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
    scale_fill_gradientn(colours = scico::scico(256, palette = "lapaz", direction = -1),
                         limits = c(0, 1), name = "Jaccard index\nwith the best\nmatch") +
    scale_x_discrete(position = "top", labels = scales::label_wrap(16)) +
    labs(x = NULL, y = NULL,
         title = "Does each stratum survive the change? (1 = same hexagons)") +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.y.left = axis_marquee,
          axis.text.x.top = element_text(size = rel(0.8)),
          plot.title = element_text(size = rel(0.9)))

  # (the maps not aligned with the long labels of the heat map)
  plot <- wrap_elements(full = plot_maps) / plot_heat +
    plot_layout(heights = c(1.5, 1)) +
    plot_annotation(
      title = str_glue("How sensitive are the strata to the choices of the method? ({base_name})"),
      subtitle = str_glue(
        "The strata recomputed with one choice changed at a time, each with the k of the base; colours matched to the base ",
        "strata (lighter and darker shades: a base stratum split, new colour: no counterpart). ",
        "Compared on the arable sample points (each with the stratum of its hexagon): adjusted ",
        "Rand index (0 = as by chance, 1 = identical) and per base stratum the Jaccard index ",
        "of its best match. Bootstrap: the change from resampling the hexagons alone ",
        "({definitions$site_strata_bootstrap} times)."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
      ),
      theme = theme_charts()
    )
  n_row <- ceiling(nrow(summary) / 4)
  save_plot(str_glue("plots/09_strata/sensitivity_{base_name}.png"), plot, width = 20,
            height = 5.5 * n_row + 7, dpi = 300, bg = "white")
  logged_plots()
}
