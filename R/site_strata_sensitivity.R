# Sensitivity of the strata to the choices of the method (target
# strata_sensitivity; plot in plots_strata_sensitivity)
#
# The strata of the chosen scenario (site_selection_scenario) recomputed
# with one choice changed at a time (site_strata_sensitivity$variants):
# - crop_weight: weight of the crop mix (scenario: site_strata_crop_weight)
# - equal_predictors: every site property weighted equally instead of by its
#   importance in the models
# - importance: "permutation": the weights from the permutation importance of
#   the forests instead of the |SHAP| of the GAMs
# - hex_km2: size of the hexagons (the minimum of points scaled with it)
# - sample_share: a random share of the sample points only
# - method: "kmeans" instead of Ward clustering
# - years: the crop mix of a period only (first and last year)
# - design: true marks a variant that changes what is clustered (crop weight,
#   period: choices fixed once for the scenario) rather than how; it is shown
#   but does not count for the consensus core
#
# Compared with the base on the arable sample points (each point gets the
# stratum of its hexagon, so hexagon sizes can be compared): adjusted Rand
# index, and per base stratum the Jaccard index of its best match. The
# bootstrap stability of the base strata (R/site_strata.R) is the reference
# for how much the strata change from resampling alone.
#
# - results/strata/sensitivity/sensitivity_summary.parquet: variant, label,
#   adjusted Rand index, number of hexagons, design (TRUE: not counted for
#   the consensus core)
# - results/strata/sensitivity/sensitivity_jaccard.parquet: variant x base
#   stratum: Jaccard index and share of the base stratum in its best match
# - results/strata/sensitivity/sensitivity_hexagons.parquet: variant x
#   hexagon: hexagon size, arable weight, stratum, colour matched to the base
#   strata
# - results/strata/sensitivity/sensitivity_consensus.parquet: base hexagon:
#   arable weight, stratum, bootstrap stability, share of the method
#   variants (without design) in which it keeps its stratum (agreement),
#   their number (variants), consensus core (stability >= 0.75 and agreement
#   >= consensus_share; ADR 30)
# - results/strata/sensitivity/sensitivity_overlap.parquet: method variant x
#   base hexagon x stratum of the variant: arable weight of the hexagon's
#   points in it (to recompute the agreement for merged strata,
#   R/site_selection.R)

# readable label of a variant
sensitivity_label <- function(v, definitions) {
  if (!is.null(v$label)) return(v$label)
  if (!is.null(v$crop_weight)) return(str_c("Crop weight ", scales::label_percent()(v$crop_weight)))
  if (isTRUE(v$equal_predictors)) return("Site properties weighted equally")
  if (identical(v$importance, "permutation")) return("Weights from the forest (permutation)")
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
  base_name <- sensitivity$site_selection_scenario
  stopifnot("site_selection_scenario is not set" = length(base_name) == 1)
  # with the k chosen for the base scenario
  scenario <- scenarios_k(scenarios, site_strata) |> filter(name == base_name)
  stopifnot("site_selection_scenario is not a scenario" = nrow(scenario) == 1)
  if ((scenario$pesticide_weight %||% 0) > 0) {
    stop("The sensitivity does not recompute the pesticide load; choose a base scenario ",
         "without it (site_selection_scenario)")
  }
  stopifnot("site_strata_sensitivity needs a variant without design: true" =
              !all(map_lgl(settings$variants, \(v) isTRUE(v$design))))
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
                         equal_predictors = isTRUE(v$equal_predictors),
                         importance_from = v$importance %||% "shap")
    stratum <- if (is.na(scenario$k_sandy)) {
      strata_cluster(f$x, k, f$hexagons$base, v$method %||% "ward", definitions$site_sample_seed)
    } else {
      # sandy and loamy apart, as in compute_site_strata()
      sand <- tibble(hex = f$point_hex, sand = tab$sand[f$arable], w = f$base) |>
        filter(!is.na(hex), !is.na(sand)) |>
        summarise(sand = weighted.mean(sand, w), .by = hex)
      sandy <- coalesce(sand$sand[match(f$hexagons$hex, sand$hex)] >=
                          definitions$site_strata_texture_sand, FALSE)
      strata_cluster_apart(f$x, sandy, scenario$k_sandy, scenario$k_loamy, f$hexagons$base,
                           v$method %||% "ward", definitions$site_sample_seed)
    }
    list(
      points = tibble(point = tab$point[f$arable], hex = f$point_hex, w = f$base,
                      stratum = stratum[match(f$point_hex, f$hexagons$hex)]) |>
        filter(!is.na(stratum)),
      hexagons = tibble(hex_km2 = km2, hex = f$hexagons$hex, base = f$hexagons$base,
                        stratum = stratum)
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
    # does a base hexagon keep its stratum? each stratum of the variant
    # matched to the base stratum it overlaps most; a hexagon agrees where
    # most of its arable points lie in a stratum matched to its base stratum
    overlap <- tapply(d$w, list(d$stratum, d$base_stratum), sum)
    overlap[is.na(overlap)] <- 0
    to_base <- set_names(as.integer(colnames(overlap))[apply(overlap, 1, which.max)],
                         rownames(overlap))
    agree <- d |>
      mutate(agree = to_base[as.character(stratum)] == base_stratum) |>
      inner_join(base$points |> select(point, hex), by = "point") |>
      summarise(agree = weighted.mean(agree, w) >= 0.5, .by = hex) |>
      mutate(variant = v$name)
    # a design variant changes what is clustered: shown, not counted
    design <- isTRUE(v$design)
    # the arable weight of each base hexagon in the strata of the variant
    overlap <- d |>
      inner_join(base$points |> select(point, hex), by = "point") |>
      summarise(w = sum(w), .by = c(hex, stratum)) |>
      mutate(variant = v$name, .before = 1)
    list(
      summary = tibble(variant = v$name, label = sensitivity_label(v, definitions),
                       ari = adjusted_rand(d$base_stratum, d$stratum),
                       hexagons = nrow(r$hexagons), design = design),
      jaccard = jaccard,
      hexagons = r$hexagons |>
        left_join(matched |> select(stratum, colour), by = "stratum") |>
        mutate(variant = v$name),
      agree = if (!design) agree,
      overlap = if (!design) overlap
    )
  })

  summary <- bind_rows(
    tibble(variant = "base", label = str_c("Base: ", base_name), ari = 1,
           hexagons = nrow(base$hexagons), design = FALSE),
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

  # consensus core (ADR 30): the base hexagons that are stable in the
  # bootstrap (stability >= 0.75) and keep their stratum in at least
  # consensus_share of the method variants (the design variants not
  # counted); field sites in it hold whatever choice of the method
  scenario_hexagons <- arrow::read_parquet(
    site_strata[str_detect(site_strata, str_c("/", base_name, "/strata_hexagons\\.parquet$"))]
  )
  consensus <- base$hexagons |>
    select(hex, base, stratum) |>
    left_join(scenario_hexagons |> select(hex, scenario_stratum = stratum, stability),
              by = "hex") |>
    left_join(map(results, "agree") |> list_rbind() |>
                summarise(agreement = mean(agree), variants = n(), .by = hex),
              by = "hex") |>
    mutate(core = !is.na(stability) & stability >= 0.75 &
             !is.na(agreement) & agreement >= (settings$consensus_share %||% 0.75))
  if (any(consensus$stratum != consensus$scenario_stratum, na.rm = TRUE)) {
    warning("The base strata of the sensitivity differ from those of scenario ", base_name)
  }
  paths[4] <- "results/strata/sensitivity/sensitivity_consensus.parquet"
  arrow::write_parquet(consensus |> select(-scenario_stratum), paths[4])
  paths[5] <- "results/strata/sensitivity/sensitivity_overlap.parquet"
  arrow::write_parquet(map(results, "overlap") |> list_rbind(), paths[5])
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
      str_c(str_wrap(label, 28), if_else(design, " (design)", ""), "\nadjusted Rand index ", scales::label_number(accuracy = 0.01)(ari))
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
  # the column label of a variant, design variants marked
  summary <- summary |> mutate(column = str_c(label, if_else(design, " (design)", "")))
  levels_variant <- c("Bootstrap (stability)",
                      summary$column[summary$variant != "base"])
  heat <- bind_rows(
    stability |> transmute(label = "Bootstrap (stability)", base_stratum = stratum, jaccard),
    jaccard |> left_join(summary |> select(variant, label = column), by = "variant") |>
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
        "({definitions$site_strata_bootstrap} times).",
        if (any(summary$design)) {
          str_c(" (design): the variant changes what is clustered rather than how (crop weight, ",
                "period), a choice fixed once for the scenario; shown, but not counted for the ",
                "consensus core.")
        } else ""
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

  # 3. consensus core (ADR 30): map and the share of each stratum's arable
  # land in it
  consensus <- arrow::read_parquet(strata_sensitivity[4])
  medoids <- arrow::read_parquet(paths[str_detect(paths, "strata_medoids\\.parquet$")])
  min_share <- definitions$site_selection$core_min %||% 0.5
  consensus_share <- definitions$site_strata_sensitivity$consensus_share %||% 0.75
  # the method variants count for the core, the design variants not
  n_variants <- sum(!summary$design & summary$variant != "base")
  design_labels <- summary$label[summary$design]
  core_share <- consensus |>
    summarise(share = sum(base * core) / sum(base), .by = stratum) |>
    mutate(axis = factor(strata_axis[stratum], levels = rev(strata_axis)))
  plot_consensus_map <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    inner_join(consensus, by = "hex") |>
    mutate(fill = if_else(core, colours[stratum], "#E3E3E3")) |>
    ggplot() +
    geom_sf(aes(fill = fill), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.15) +
    # the typical hexagon of each stratum
    geom_sf(data = site_hexagons(states, definitions$site_strata_hex_km2) |>
              filter(hex %in% medoids$hex), fill = NA, colour = "black", linewidth = 0.6) +
    scale_fill_identity() +
    coord_sf(datum = NA) +
    theme_maps()
  plot_consensus_bars <- core_share |>
    ggplot(aes(share, axis)) +
    geom_col(aes(fill = colours[stratum]), width = 0.7) +
    geom_vline(xintercept = min_share, linetype = "dashed", colour = "grey30") +
    geom_text(aes(label = scales::label_percent(accuracy = 1)(share)), hjust = -0.15,
              size = 3.2, colour = "grey20") +
    scale_fill_identity() +
    scale_x_continuous(labels = scales::label_percent(), limits = c(0, 1.1),
                       breaks = seq(0, 1, 0.25), expand = expansion(0)) +
    labs(x = "Share of the stratum's arable land in the consensus core", y = NULL,
         title = "Consensus core of each stratum") +
    theme_charts() +
    theme(axis.text.y.left = axis_marquee, plot.title = element_text(size = rel(0.9)))
  plot_consensus <- (plot_consensus_map | plot_consensus_bars) +
    plot_layout(widths = c(1.2, 1)) +
    plot_annotation(
      title = str_glue("Where do the strata hold whatever the choices of the method? ({base_name})"),
      subtitle = str_glue(
        "Consensus core (coloured): hexagons stable in the bootstrap (\u2265 0.75 of ",
        "{definitions$site_strata_bootstrap} resamplings) that keep their stratum in at least ",
        "{scales::label_percent()(consensus_share)} of the {n_variants} method variants of the ",
        "sensitivity analysis (most of their arable points in a stratum matched to theirs)",
        if (length(design_labels) > 0) {
          str_c("; not counted, as they change what is clustered rather than how: ",
                str_to_lower(str_flatten_comma(design_labels)))
        } else "",
        ". ",
        "Grey: at the transitions between strata or dependent on a choice of the method. ",
        "Outlined: the typical hexagon of each stratum. ",
        "Field sites placed in the core do not hinge on these choices; a stratum with less than ",
        "{scales::label_percent()(min_share)} in its core (dashed) is merged with its neighbour ",
        "in the site selection (plots/10_site_selection) rather than given a site of its own."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
      ),
      theme = theme_charts()
    )
  save_plot(str_glue("plots/09_strata/strata-consensus_{base_name}.png"), plot_consensus,
            width = 18, height = 11, dpi = 300, bg = "white")
  logged_plots()
}
