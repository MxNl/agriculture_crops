# Strata of the arable land for the selection of field sites: hexagons with
# a similar site and a similar crop mix (targets site_strata, one branch per
# scenario of site_strata_scenarios; plots in plots_site_strata).
#
# Scenarios: the crops (the site_map_crops largest plus extra_crops, e.g.
# potatoes and vegetables for their high pesticide pressure) and their
# weighting: by area (equal_weights: false; the large crops dominate) or
# every crop equally (true).
#
# - units: hexagons of site_strata_hex_km2 with >= site_strata_min_points
#   arable sample points
# - site: per hexagon the mean of each model predictor (R/site_models.R: one
#   environmental property per group of correlated ones) as normal scores of
#   its ranks; each predictor weighted by its importance in the models of
#   the crops (mean share of the GAM's |SHAP|, weighted by crop area or
#   every crop equally)
# - crop mix: the shares of the crops (years with the crop / arable years),
#   square-root transformed (Hellinger); with equal weights also
#   standardised, so every crop counts equally
# - both blocks scaled to the same total variance, then weighted by
#   1 - site_strata_crop_weight and site_strata_crop_weight
# - Ward clustering (nested: neighbouring strata in the tree can be merged);
#   site_strata_k strata, with the silhouette and the explained variance of
#   site_strata_k_range as a diagnostic
#
# - results/strata/<scenario>/strata_hexagons.parquet: hexagon, stratum,
#   arable weight
# - results/strata/<scenario>/strata_profiles.parquet: stratum x predictor,
#   mean score
# - results/strata/<scenario>/strata_crops.parquet: stratum x crop, share,
#   ratio, share of the crop's area
# - results/strata/<scenario>/strata_diagnostics.parquet: k, silhouette,
#   explained variance

# the scenarios of definitions.yml as a table (name, extra_crops,
# equal_weights), one row per branch
site_strata_scenarios <- function(definitions) {
  map(definitions$site_strata_scenarios, \(sc) tibble(
    name = sc$name,
    extra_crops = list(as.integer(unlist(sc$extra_crops))),
    equal_weights = isTRUE(sc$equal_weights),
    # the number of strata of the scenario, else site_strata_k
    k = as.integer(sc$k %||% definitions$site_strata_k)
  )) |>
    list_rbind()
}

# mean silhouette width of a clustering from a distance matrix
mean_silhouette <- function(d, cl) {
  k <- max(cl)
  member <- outer(cl, seq_len(k), `==`)
  counts <- colSums(member)
  mean_d <- (d %*% member) / matrix(counts, length(cl), k, byrow = TRUE)
  own <- mean_d[cbind(seq_along(cl), cl)] * counts[cl] / pmax(counts[cl] - 1, 1)
  mean_d[cbind(seq_along(cl), cl)] <- Inf
  other <- apply(mean_d, 1, min)
  s <- (other - own) / pmax(own, other)
  s[counts[cl] == 1] <- 0
  mean(s)
}

compute_site_strata <- function(site_table, model_data, model_files, scenario, definitions,
                                legend_file, states) {
  use_context(definitions, legend_file, states)
  table <- arrow::read_parquet(site_table)
  weights <- site_weights(table)
  arable <- weights$base > 0
  base <- weights$base[arable]

  # the crops of the scenario: the largest plus its extra crops
  crop_area <- map_dbl(weights$crops, sum)
  largest <- as.integer(names(sort(crop_area, decreasing = TRUE)))[seq_len(min(
    definitions$site_map_crops, length(crop_area)
  ))]
  crops <- union(largest, scenario$extra_crops[[1]])
  equal <- scenario$equal_weights

  # predictors and their weights: the mean share of |SHAP| of each predictor
  # in the models of the crops, weighted by crop area, or every crop equally
  predictors <- unique(arrow::read_parquet(model_data[2])$representative)
  models <- map(model_files, readRDS)
  models <- models[map_int(models, \(m) m$performance$value) %in% crops]
  crops <- map_int(models, \(m) m$performance$value)
  area <- crop_area[as.character(crops)]
  importance <- map(models, "importance") |>
    list_rbind() |>
    mutate(share = shap / sum(shap, na.rm = TRUE), .by = value) |>
    filter(variable %in% predictors) |>
    left_join(tibble(value = crops, area = if (equal) 1 else area), by = "value") |>
    summarise(weight = weighted.mean(share, area, na.rm = TRUE), .by = variable)

  # site scores of the arable points
  scores <- map(importance$variable, \(n) {
    x <- table[[n]][arable]
    replace_na(qnorm((rank(x, na.last = "keep") - 0.5) / sum(!is.na(x))), 0)
  }) |>
    set_names(importance$variable) |>
    as_tibble()

  # hexagon means of the scores and crop shares
  hex <- point_hexagons(table[arable, ], states, definitions$site_strata_hex_km2)
  crop_cols <- set_names(map(as.character(crops), \(v) weights$crops[[v]][arable]),
                         str_c("crop_", crops))
  hexagons <- bind_cols(tibble(hex = hex, base = base), scores, as_tibble(crop_cols)) |>
    filter(!is.na(hex)) |>
    summarise(
      points = n(),
      across(all_of(importance$variable), \(x) weighted.mean(x, base)),
      across(starts_with("crop_"), \(x) sum(x) / sum(base)),
      base = sum(base),
      .by = hex
    ) |>
    filter(points >= definitions$site_strata_min_points)

  # feature matrix: both blocks scaled to the same total variance
  site <- scale(as.matrix(hexagons[importance$variable])) %*%
    diag(sqrt(importance$weight / sum(importance$weight)), nrow(importance))
  # square-root shares: centred (the large crops vary most and dominate), or
  # standardised (every crop counts equally, so e.g. potatoes and vegetables
  # shape the strata as much as maize)
  mix <- scale(sqrt(as.matrix(hexagons[str_c("crop_", crops)])), scale = equal)
  block <- \(m) m / sqrt(sum(apply(m, 2, var)))
  alpha <- definitions$site_strata_crop_weight
  x <- cbind(sqrt(1 - alpha) * block(site), sqrt(alpha) * block(mix))

  tree <- hclust(dist(x), method = "ward.D2")
  d <- as.matrix(dist(x))
  total <- sum(scale(x, scale = FALSE)^2)
  ks <- seq(definitions$site_strata_k_range[1], definitions$site_strata_k_range[2])
  diagnostics <- map(ks, \(k) {
    cl <- cutree(tree, k)
    within <- sum(map_dbl(split(seq_len(nrow(x)), cl), \(i) sum(scale(x[i, , drop = FALSE], scale = FALSE)^2)))
    tibble(k = k, silhouette = mean_silhouette(d, cl), explained = 1 - within / total)
  }) |>
    list_rbind() |>
    mutate(chosen = k == scenario$k)

  # strata numbered by arable area (1 = largest)
  cl <- cutree(tree, scenario$k)
  sizes <- tapply(hexagons$base, cl, sum)
  hexagons$stratum <- as.integer(rank(-sizes, ties.method = "first")[cl])

  profiles <- hexagons |>
    pivot_longer(all_of(importance$variable), names_to = "variable", values_to = "score") |>
    summarise(score = weighted.mean(score, base), .by = c(stratum, variable)) |>
    left_join(importance, by = "variable")
  strata_crops <- hexagons |>
    pivot_longer(starts_with("crop_"), names_to = "value", names_prefix = "crop_",
                 values_to = "share") |>
    mutate(value = as.integer(value), area = share * base) |>
    summarise(share = sum(area) / sum(base), area = sum(area), base = sum(base),
              .by = c(stratum, value)) |>
    mutate(
      ratio = share / (sum(area) / sum(base)),
      crop_area_share = area / sum(area),
      .by = value
    )

  dir_out <- file.path("results/strata", scenario$name)
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  paths <- file.path(dir_out, str_c("strata_", c("hexagons", "profiles", "crops", "diagnostics"),
                                    ".parquet"))
  arrow::write_parquet(hexagons |> select(hex, stratum, points, base), paths[1])
  arrow::write_parquet(profiles, paths[2])
  arrow::write_parquet(strata_crops, paths[3])
  arrow::write_parquet(diagnostics, paths[4])
  paths
}

# all scenarios, with the colours of scenario_colours() (target
# plots_site_strata)
plot_all_site_strata <- function(site_strata, scenarios, variables, definitions, legend_file,
                                 states) {
  palette <- scenario_colours(site_strata, scenarios)
  map(seq_len(nrow(scenarios)), \(i) {
    paths <- site_strata[str_detect(site_strata, str_c("/", scenarios$name[i], "/"))]
    plot_site_strata(paths, scenarios[i, ], palette, variables, definitions, legend_file, states)
  }) |>
    unlist()
}

plot_site_strata <- function(site_strata, scenario, palette, variables, definitions, legend_file,
                             states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  extra <- legend$class[match(scenario$extra_crops[[1]], legend$value)]
  crop_text <- str_c(
    "the ", definitions$site_map_crops, " largest crops",
    if (length(extra) > 0) str_c(" plus ", str_flatten_comma(str_to_lower(extra), " and ")),
    if (scenario$equal_weights) ", every crop equally" else ", weighted by area"
  )
  hexagons <- arrow::read_parquet(site_strata[1])
  profiles <- arrow::read_parquet(site_strata[2]) |>
    left_join(variables |> select(variable = name, short, group), by = "variable")
  strata_crops <- arrow::read_parquet(site_strata[3])
  diagnostics <- arrow::read_parquet(site_strata[4])
  k <- max(hexagons$stratum)
  colours <- palette |> filter(scenario == !!scenario$name) |> arrange(stratum) |> pull(colour)
  crops <- strata_crops |>
    summarise(area = sum(area), .by = value) |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    arrange(desc(area))
  caption_strata <- str_c(
    "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
    "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
  )

  # names: the two site properties farthest from the average (weighted by
  # their importance) and the crop most over-represented
  names_site <- profiles |>
    slice_max(abs(score) * weight, n = 2, by = stratum, with_ties = FALSE) |>
    arrange(stratum, desc(abs(score) * weight)) |>
    summarise(site = str_flatten(str_c(short, if_else(score > 0, " \u2191", " \u2193")), " \u00B7 "),
              .by = stratum)
  names_crop <- strata_crops |>
    slice_max(ratio, n = 1, by = stratum, with_ties = FALSE) |>
    left_join(legend |> select(value, class), by = "value") |>
    select(stratum, crop = class)
  strata <- hexagons |>
    summarise(base = sum(base), .by = stratum) |>
    mutate(share = base / sum(base)) |>
    left_join(names_site, by = "stratum") |>
    left_join(names_crop, by = "stratum") |>
    arrange(stratum) |>
    mutate(
      label = str_c(stratum, ": ", site, " \u00B7 ", crop, " (",
                    scales::label_percent(accuracy = 1)(share), ")"),
      axis = str_c("{", colours[stratum], " \u25A0} ", stratum)
    )

  # 1. map and profiles
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    inner_join(hexagons, by = "hex")
  plot_map <- hex_sf |>
    ggplot() +
    geom_sf(aes(fill = factor(stratum)), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.15) +
    scale_fill_manual(values = colours, labels = strata$label, name = NULL) +
    coord_sf(datum = NA) +
    guides(fill = guide_legend(ncol = 1)) +
    theme_maps() +
    theme(legend.position = "bottom", legend.text = element_text(size = rel(0.75)))

  axis_strata <- marquee::element_marquee(
    hjust = 0.5, style = marquee::classic_style(align = "center", margin = marquee::trbl(0))
  )
  plot_site <- profiles |>
    mutate(
      short = fct_reorder(short, weight),
      stratum = factor(strata$axis[stratum], levels = strata$axis)
    ) |>
    ggplot(aes(stratum, short, fill = score)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    scale_fill_gradientn(colours = scico::scico(256, palette = "vik"), limits = c(-1.2, 1.2),
                         oob = scales::squish, name = "Mean score\n(0 = arable land\naverage)") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL, title = "Site properties (most important for the crops at the top)") +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.x.top = axis_strata,
          plot.title = element_text(size = rel(0.9)))
  element_crops <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  plot_crops <- strata_crops |>
    left_join(crops |> select(value, class, colour), by = "value") |>
    mutate(
      crop_label = factor(str_c("{", colour, " \u25A0} ", class),
                          levels = rev(str_c("{", crops$colour, " \u25A0} ", crops$class))),
      stratum = factor(strata$axis[stratum], levels = strata$axis)
    ) |>
    ggplot(aes(stratum, crop_label, fill = ratio)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    scale_fill_ratio(definitions, name = "Selection ratio\n(1 = as on all\narable land)") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL, title = "Crops") +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.x.top = axis_strata,
          axis.text.y.left = element_crops, plot.title = element_text(size = rel(0.9)))

  plot_strata <- (plot_map | (plot_site / plot_crops + plot_layout(heights = c(1.4, 1)))) +
    plot_layout(widths = c(1.1, 1)) +
    plot_annotation(
      title = str_glue("Strata of the arable land: similar site and crop mix ({scenario$name})"),
      subtitle = str_glue(
        "Hexagons of {definitions$site_strata_hex_km2} km\u00B2 grouped into {k} strata (Ward ",
        "clustering) by their site properties (one per group of correlated ones, weighted by ",
        "their importance for the crops in the models) and their crop mix ({crop_text}; ",
        "{scales::label_percent()(definitions$site_strata_crop_weight)} of the weight). ",
        "Strata need not be connected. Legend: the two most distinctive site properties, the ",
        "most over-represented crop, the share of the arable land."
      ),
      caption = caption_strata,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/site_strata_{scenario$name}.png"), plot_strata, width = 22, height = 15, dpi = 300,
            bg = "white")

  # 2. how many strata: diagnostics and coverage of the top crops
  coverage <- strata_crops |>
    summarise(area = sum(area), .by = stratum) |>
    arrange(desc(area)) |>
    mutate(n = row_number(), covered = cumsum(area) / sum(area))
  plot_k <- diagnostics |>
    pivot_longer(c(silhouette, explained), names_to = "measure") |>
    mutate(measure = factor(measure, levels = c("silhouette", "explained"), labels = c(
      "Mean silhouette width", "Share of the variance between the strata"
    ))) |>
    ggplot(aes(k, value)) +
    geom_line(colour = "grey40") +
    geom_point(aes(colour = chosen), size = 2.5, show.legend = FALSE) +
    scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = definitions$specialty_colour)) +
    scale_x_continuous(breaks = diagnostics$k) +
    facet_wrap(~measure, ncol = 1, scales = "free_y") +
    labs(x = "Number of strata k", y = NULL, title = "Separation of the strata") +
    theme_charts()
  plot_coverage <- coverage |>
    ggplot(aes(n, covered)) +
    geom_hline(yintercept = 0.8, linetype = "dashed", colour = "grey50") +
    geom_step(colour = "grey30") +
    geom_point(colour = definitions$specialty_colour) +
    scale_x_continuous(breaks = coverage$n) +
    scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
    labs(x = "Number of strata (largest first)", y = NULL,
         title = "Share of the top crops' area covered") +
    theme_charts()
  plot_choice <- (plot_k | plot_coverage) +
    plot_annotation(
      title = str_glue("How many strata? ({scenario$name})"),
      subtitle = str_glue(
        "Left: Ward clustering with k strata; the chosen k ({k}) is marked. Right: the ",
        "share of the area of the top crops in the largest strata; dashed: 80%."
      ),
      theme = theme_charts()
    )
  save_plot(str_glue("plots/site_strata_k_{scenario$name}.png"), plot_choice, width = 16, height = 8, dpi = 300,
            bg = "white")

  logged_plots()
}
