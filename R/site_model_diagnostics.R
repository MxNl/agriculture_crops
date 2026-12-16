# Diagnostics of the models of the crop locations (R/site_models.R; target
# plots_model_diagnostics)
#
# One plot per diagnostic (readable in the report):
# - plots/08_site_models/site_models_r2.png: R^2 of the spatial
#   cross-validation per crop, overall and per fold (the spread shows how
#   much it depends on the region held out), and of the predictions
#   aggregated to hexagons of site_strata_hex_km2 (the scale of the strata),
#   GAM and random forest (a much higher forest R^2 points to interactions
#   the additive GAM misses), the deviance explained and the dispersion of
#   the GAM
# - plots/08_site_models/site_models_calibration.png: the out-of-block
#   predictions in ten bins of equal arable weight against the observed
#   share; on the diagonal = neither over- nor underestimated
# - plots/08_site_models/site_models_concurvity.png: concurvity of the GAM
#   terms (mgcv "estimate", mean over the crops): how far a property's curve
#   can be reproduced by the other properties; > 0.8: its curve is not well
#   identified and must be read with care
# - plots/08_site_models/site_models_confounding.png: spatial confounding:
#   per crop and property the mean |SHAP| of the GAM with a smooth of the
#   coordinates against without; well below 1: the property partly stands
#   for the region, well above 1: it splits its effect with the location
#   arbitrarily (e.g. radiation, a north-south gradient)
# - plots/08_site_models/site_models_r2_scales.png: R^2 of the sample points
#   and of hexagons of site_model_r2_hex_km2, overall and per fold: how far
#   the noise of single fields (the rotation of the farm) hides the fit at
#   the scale of the strata; calibration of the hexagons
# - plots/08_site_models/site_models_residuals.png: observed - predicted
#   share (out-of-block GAM predictions) per hexagon, relative to the crop's
#   national share; clusters show regions
#   where the sites do not explain the crop (other drivers or missing site
#   properties); Moran's I of the hexagon residuals with their neighbours
#   (0: no spatial pattern left, 1: strongly clustered)

# Moran's I of x over the neighbours nb (list of indices; st_touches())
morans_i <- function(x, nb) {
  z <- x - mean(x)
  w <- sum(lengths(nb))
  cross <- sum(map_dbl(seq_along(nb), \(i) z[i] * sum(z[nb[[i]]])))
  length(x) / w * cross / sum(z^2)
}

# R^2 of the out-of-block predictions summed to hexagons: cv (point, value,
# fold, observed, w, gam, forest; R/site_models.R), points (point, hex);
# hexagons with >= min_points sample points; per crop, or per crop and fold
hexagon_r2 <- function(cv, points, min_points = 20, by = "value") {
  cv |>
    left_join(points |> select(point, hex), by = "point") |>
    filter(!is.na(hex)) |>
    summarise(points = n(), observed = sum(observed * w), gam = sum(gam * w),
              forest = sum(forest * w), w = sum(w), .by = all_of(c(by, "hex"))) |>
    filter(points >= min_points) |>
    summarise(r2_gam = weighted_r2(observed / w, gam / w, w),
              r2_forest = weighted_r2(observed / w, forest / w, w), .by = all_of(by))
}

plot_model_diagnostics <- function(model_files, model_data, variables, definitions, legend_file,
                                   states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  results <- map(model_files, readRDS)
  performance <- map(results, "performance") |> list_rbind()
  folds <- map(results, "folds") |> list_rbind()
  concurvity <- map(results, "concurvity") |> list_rbind()
  cv <- map2(results, performance$value, \(r, v) r$cv |> mutate(value = v)) |> list_rbind()
  model_colours <- c(GAM = "#4E79A7", `Random forest` = "#F28E2B")
  min_points <- 20

  # crops in the order of the files (largest first)
  crops <- performance |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    mutate(
      class = fct_inorder(class),
      crop_label = str_c("{", colour, " \u25A0} ", class, " (deviance explained ",
                         scales::label_percent(accuracy = 1)(deviance_explained),
                         ", dispersion ", scales::label_number(accuracy = 0.1)(dispersion), ")"),
      crop_label = factor(crop_label, levels = rev(crop_label))
    )
  element_crops <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  caption_models <- str_c(
    "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
    "(ISRIC), DWD, Hengl & Parente (2021), KIT."
  )
  model_long <- \(d) d |>
    pivot_longer(c(r2_gam, r2_forest), names_to = "model", values_to = "r2") |>
    mutate(model = factor(model, levels = c("r2_gam", "r2_forest"), labels = names(model_colours)))

  # out-of-block predictions aggregated to hexagons of site_strata_hex_km2:
  # the R^2 at the scale of the strata (the shares of a region, not of a
  # single field, which also depends on the farmer's rotation), and the
  # residual maps
  data <- arrow::read_parquet(model_data[1], col_select = c("point", "x", "y"))
  points <- data |> mutate(hex = point_hexagons(data, states, definitions$site_strata_hex_km2))
  hex_res <- cv |>
    left_join(points |> select(point, hex), by = "point") |>
    filter(!is.na(hex)) |>
    summarise(points = n(), observed = sum(observed * w), predicted = sum(gam * w),
              w = sum(w), .by = c(value, hex)) |>
    filter(points >= min_points) |>
    mutate(residual = (observed - predicted) / w)
  hex_r2 <- hexagon_r2(cv, points, min_points)
  levels_r2 <- c("Sample points, all folds", "Sample points, each fold",
                 str_glue("Hexagons of {definitions$site_strata_hex_km2} km\u00B2"))

  # 1. R^2 overall and per fold, and of the hexagons
  r2_points <- bind_rows(
    model_long(performance) |> mutate(level = levels_r2[1]),
    model_long(folds) |> mutate(level = levels_r2[2]),
    model_long(hex_r2) |> mutate(level = levels_r2[3])
  ) |>
    mutate(level = factor(level, levels = levels_r2)) |>
    left_join(crops |> select(value, crop_label), by = "value")
  plot_r2 <- ggplot(r2_points, aes(r2, crop_label, colour = model, shape = level, size = level,
                                   alpha = level)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_point(position = position_dodge(width = 0.6), stroke = 1) +
    scale_shape_manual(values = c(18, 16, 1), name = NULL) +
    scale_size_manual(values = c(3.2, 1.2, 2.6), name = NULL) +
    scale_alpha_manual(values = c(1, 0.45, 1), name = NULL) +
    scale_colour_manual(values = model_colours, name = NULL) +
    scale_x_continuous(limits = c(min(0, min(r2_points$r2)), 1)) +
    guides(colour = guide_legend(order = 1), shape = guide_legend(order = 2),
           size = guide_legend(order = 2), alpha = guide_legend(order = 2)) +
    labs(
      x = "R\u00B2 on the held-out blocks", y = NULL,
      title = "How well do the models predict the crops?",
      subtitle = str_glue(
        "{scales::label_comma()(definitions$site_model_n)} random arable sample points; spatial ",
        "cross-validation with {definitions$site_model_folds} folds of ",
        "{definitions$site_model_block_km} km blocks (each block predicted by models fitted ",
        "without it). R\u00B2 of the sample points (a single field's share of years, which also ",
        "follows the farm's rotation) and of the hexagons of ",
        "{definitions$site_strata_hex_km2} km\u00B2 (the crop share of a region, the scale of ",
        "the strata). A forest R\u00B2 well above the GAM's points to interactions the additive ",
        "GAM misses; a wide spread of the folds to regions the models transfer poorly to. ",
        "Dispersion: the variance against a binomial one (years at a sample point are not ",
        "independent; quasibinomial GAM)."
      ),
      caption = caption_models
    ) +
    theme_charts() +
    theme(axis.text.y.left = element_crops, legend.position = "top", legend.box = "vertical")
  save_plot("plots/08_site_models/site_models_r2.png", plot_r2, width = 13,
            height = 5 + 0.6 * nrow(crops), dpi = 300, bg = "white")

  # 2. calibration: ten bins of the predictions with equal arable weight
  calibration <- cv |>
    pivot_longer(c(gam, forest), names_to = "model", values_to = "predicted") |>
    mutate(model = factor(model, levels = c("gam", "forest"), labels = names(model_colours))) |>
    mutate(bin = findInterval(
      predicted, weighted_quantile(predicted, w, seq(0.1, 0.9, 0.1)), left.open = TRUE
    ), .by = c(value, model)) |>
    summarise(predicted = weighted.mean(predicted, w), observed = weighted.mean(observed, w),
              .by = c(value, model, bin)) |>
    left_join(crops |> select(value, class), by = "value")
  plot_calibration <- calibration |>
    ggplot(aes(predicted, observed, colour = model)) +
    geom_abline(colour = "grey60", linetype = "dashed") +
    geom_line() +
    geom_point(size = 1.2) +
    scale_colour_manual(values = model_colours, name = NULL) +
    scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    facet_wrap(~class, scales = "free", ncol = 4) +
    labs(
      x = "Predicted share of the arable years (out-of-block)", y = "Observed share",
      title = "Do the models over- or underestimate the crops?",
      subtitle = str_c(
        "The out-of-block predictions of the spatial cross-validation in ten bins of equal ",
        "arable weight against the observed share of the bin; on the dashed diagonal neither ",
        "over- nor underestimated."
      ),
      caption = caption_models
    ) +
    theme_charts() +
    theme(legend.position = "top", axis.text = element_text(size = rel(0.8)))
  save_plot("plots/08_site_models/site_models_calibration.png", plot_calibration, width = 14,
            height = 3 + 3 * ceiling(nrow(crops) / 4), dpi = 300, bg = "white")

  # 3. concurvity of the GAM terms: nearly the same for every crop (it
  # depends on the properties, hardly on the fitted curves), so the mean
  # over the crops with their range
  conc <- concurvity |>
    summarise(mean = mean(concurvity, na.rm = TRUE), low = min(concurvity, na.rm = TRUE),
              high = max(concurvity, na.rm = TRUE), .by = variable) |>
    left_join(variables |> select(variable = name, short, group), by = "variable") |>
    mutate(short = fct_reorder(coalesce(short, variable), mean),
           group = factor(group, levels = names(site_group_colours)))
  plot_concurvity <- conc |>
    ggplot(aes(mean, short, fill = group)) +
    annotate("rect", xmin = 0.8, xmax = 1, ymin = -Inf, ymax = Inf, fill = "grey92") +
    geom_col(width = 0.7) +
    geom_errorbar(aes(xmin = low, xmax = high), width = 0.3, colour = "grey30",
                  orientation = "y") +
    scale_fill_manual(values = site_group_colours, name = NULL, drop = TRUE) +
    scale_x_continuous(limits = c(0, 1), expand = expansion(0)) +
    labs(
      x = "Concurvity (mean over the crops, bar: range; grey: > 0.8)", y = NULL,
      title = "Can the curve of each property be told apart from the others?",
      subtitle = str_c(
        "Concurvity of the GAM terms (mgcv, \"estimate\"; the nonlinear analogue of ",
        "collinearity): how far the other properties reproduce a property's curve, mean over ",
        "the crops. Above 0.8 the curve is not well separated from the others and must be read ",
        "with care."
      ),
      caption = caption_models
    ) +
    theme_charts() +
    theme(legend.position = "top")
  save_plot("plots/08_site_models/site_models_concurvity.png", plot_concurvity, width = 11,
            height = 4 + 0.32 * nrow(conc), dpi = 300, bg = "white")

  # 4. spatial confounding: the ratio of the mean |SHAP| with a smooth of the
  # coordinates to that without, per crop and property (log scale)
  location <- map(results, "importance") |>
    list_rbind() |>
    filter(!is.na(location_ratio)) |>
    left_join(variables |> select(variable = name, short), by = "variable") |>
    left_join(crops |> select(value, class, location_share), by = "value") |>
    mutate(
      short = factor(coalesce(short, variable), levels = levels(conc$short)),
      crop = str_c(str_wrap(str_replace_all(class, "/", "/ "), 10), "\n", scales::label_percent(accuracy = 1)(location_share)),
      crop = factor(crop, levels = unique(crop[order(match(value, crops$value))])),
      ratio = pmin(pmax(location_ratio, 1 / 4), 4),
      # light text on the dark ends of the scale
      text_colour = if_else(abs(log2(ratio)) > 1.2, "white", "grey15")
    )
  plot_location <- location |>
    ggplot(aes(crop, short, fill = ratio)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = if_else(location_ratio >= 10, "> 10",
                                  scales::label_number(accuracy = 0.1)(location_ratio)),
                  colour = text_colour), size = 2.4) +
    scale_colour_identity() +
    scale_fill_gradientn(
      colours = scico::scico(256, palette = definitions$field_palette_ratio),
      trans = "log2", limits = c(1 / 4, 4), breaks = c(1 / 4, 1 / 2, 1, 2, 4),
      labels = c("\u2264 \u00BC", "\u00BD", "1", "2", "\u2265 4"),
      name = "|SHAP| with / without location"
    ) +
    scale_x_discrete(position = "top") +
    labs(
      x = NULL, y = NULL,
      title = "Does a property stand for the region? Spatial confounding",
      subtitle = str_c(
        "The GAM refitted with a smooth of the coordinates; per crop and property the ratio of ",
        "its mean |SHAP| with the smooth to that without. Near 1: the property acts within the ",
        "regions; well below 1: it partly stands for the region (farm structure, processing ",
        "plants); well above 1: it shares a gradient with the location and the two split their ",
        "effect arbitrarily. Below the crop: the location's share of the effects."
      ),
      caption = caption_models
    ) +
    theme_charts() +
    theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm"),
          legend.title.position = "top", panel.grid = element_blank(),
          axis.text.x.top = element_text(size = rel(0.85), lineheight = 0.9))
  save_plot("plots/08_site_models/site_models_confounding.png", plot_location, width = 15,
            height = 5 + 0.36 * n_distinct(location$short), dpi = 300, bg = "white")


  # 5. R^2 against the scale: the sample points and hexagons of
  # site_model_r2_hex_km2, overall and per fold
  scales_km2 <- sort(as.numeric(definitions$site_model_r2_hex_km2))
  hex_points <- map(scales_km2, \(a) data |> mutate(hex = point_hexagons(data, states, a)))
  # the minimum number of points in proportion to the area (else only the
  # densest arable regions keep their small hexagons)
  scale_min <- pmax(5, round(min_points * scales_km2 / definitions$site_strata_hex_km2))
  scale_levels <- c("Sample points", str_glue("Hexagons ({scales_km2} km\u00B2)"))
  r2_scales <- bind_rows(
    performance |> select(value, r2_gam, r2_forest) |> mutate(scale = scale_levels[1]),
    pmap(list(hex_points, scale_levels[-1], scale_min), \(p, l, m) hexagon_r2(cv, p, m) |>
           mutate(scale = l)) |> list_rbind()
  ) |>
    mutate(fold = NA_integer_)
  r2_scales_folds <- bind_rows(
    folds |> select(value, fold, r2_gam, r2_forest) |> mutate(scale = scale_levels[1]),
    pmap(list(hex_points, scale_levels[-1], scale_min), \(p, l, m) hexagon_r2(
      cv, p, m, by = c("value", "fold")
    ) |>
      mutate(scale = l)) |> list_rbind()
  )
  scale_long <- \(d) model_long(d) |>
    mutate(scale = factor(scale, levels = scale_levels)) |>
    left_join(crops |> select(value, class, colour), by = "value") |>
    mutate(class = factor(class, levels = levels(crops$class)))
  crop_colours <- set_names(crops$colour, crops$class)
  plot_scales <- ggplot(scale_long(r2_scales), aes(scale, r2, colour = class, group = class)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_point(data = scale_long(r2_scales_folds), size = 0.9, alpha = 0.35,
               position = position_dodge(width = 0.5)) +
    geom_line(position = position_dodge(width = 0.5), linewidth = 0.7) +
    geom_point(position = position_dodge(width = 0.5), size = 2.2) +
    scale_colour_manual(values = crop_colours, name = NULL) +
    # single folds can fall far below 0 (a region the model transfers poorly to)
    scale_y_continuous(limits = c(-0.5, 1), oob = scales::squish) +
    facet_wrap(~model) +
    labs(x = NULL, y = "R\u00B2 on the held-out blocks",
         title = str_c("R\u00B2 against the scale (large dots: all folds, small: each fold; ",
                       "below \u22120.5 at the lower edge)")) +
    theme_charts() +
    theme(legend.position = "right", plot.title = element_text(size = rel(0.9)))

  # calibration of the hexagons of site_strata_hex_km2: the hexagon shares
  # in ten bins of equal arable weight
  hex_calibration <- cv |>
    left_join(points |> select(point, hex), by = "point") |>
    filter(!is.na(hex)) |>
    summarise(points = n(), observed = sum(observed * w) / sum(w), gam = sum(gam * w) / sum(w),
              forest = sum(forest * w) / sum(w), w = sum(w), .by = c(value, hex)) |>
    filter(points >= min_points) |>
    pivot_longer(c(gam, forest), names_to = "model", values_to = "predicted") |>
    mutate(model = factor(model, levels = c("gam", "forest"), labels = names(model_colours))) |>
    mutate(bin = findInterval(
      predicted, weighted_quantile(predicted, w, seq(0.1, 0.9, 0.1)), left.open = TRUE
    ), .by = c(value, model)) |>
    summarise(predicted = weighted.mean(predicted, w), observed = weighted.mean(observed, w),
              .by = c(value, model, bin)) |>
    left_join(crops |> select(value, class), by = "value")
  plot_hex_calibration <- hex_calibration |>
    ggplot(aes(predicted, observed, colour = model)) +
    geom_abline(colour = "grey60", linetype = "dashed") +
    geom_line() +
    geom_point(size = 1.2) +
    scale_colour_manual(values = model_colours, name = NULL) +
    scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    facet_wrap(~class, scales = "free", ncol = 5) +
    labs(x = str_glue("Predicted share of the hexagon ({definitions$site_strata_hex_km2} km\u00B2, out-of-block)"), y = "Observed share",
         title = str_glue("Calibration of the hexagons of {definitions$site_strata_hex_km2} ",
                          "km\u00B2 (ten bins of equal arable weight)")) +
    theme_charts() +
    theme(legend.position = "top", plot.title = element_text(size = rel(0.9)),
          axis.text = element_text(size = rel(0.7)))

  plot_r2_scales <- (plot_scales / plot_hex_calibration) +
    plot_layout(heights = c(1, 1.1)) +
    plot_annotation(
      title = "How well the models predict the crops at the scale of the strata",
      subtitle = str_glue(
        "Out-of-block predictions of the spatial cross-validation, summed per hexagon (\u2265 ",
        "{str_flatten_comma(str_c(scale_min, ' (', scales_km2, ' km\u00B2)'))} sample points; ",
        "small hexagons hold few sample points, so their observed share is noisy too). A sample point is one field, whose crop also follows the ",
        "farm's rotation and decisions no site property can predict; summed to hexagons, this ",
        "noise averages out and the R\u00B2 shows how well the models reproduce the crop share ",
        "of a region, the scale of the strata (hexagons of {definitions$site_strata_hex_km2} ",
        "km\u00B2); the result checks warn below {definitions$checks$model_hex_r2_min} at this size. The DLR map's own errors (map F1 per crop, in the importance chart) also limit the achievable R\u00B2."
      ),
      caption = caption_models,
      theme = theme_charts()
    )
  save_plot("plots/08_site_models/site_models_r2_scales.png", plot_r2_scales, width = 20,
            height = 16, dpi = 300, bg = "white")

  # 4. residual maps
  # the difference relative to the crop's national share: comparable between
  # common and rare crops (a ratio of observed to predicted explodes where a
  # rare crop is predicted near 0)
  national <- cv |> summarise(national = weighted.mean(observed, w), .by = value)
  hex_res <- hex_res |>
    left_join(national, by = "value") |>
    mutate(relative = residual / national)
  hexagons <- site_hexagons(states, definitions$site_strata_hex_km2)
  moran <- hex_res |>
    nest(.by = value) |>
    mutate(moran = map_dbl(data, \(d) {
      h <- hexagons |> filter(hex %in% d$hex)
      h <- h[match(d$hex, h$hex), ]
      morans_i(d$residual, st_touches(h))
    })) |>
    select(value, moran)
  labels <- crops |>
    left_join(moran, by = "value") |>
    left_join(hex_r2 |> select(value, hex_gam = r2_gam), by = "value") |>
    transmute(value, label = fct_inorder(str_c(
      class, "\nR\u00B2 sample points ", scales::label_number(accuracy = 0.01)(r2_gam),
      "\nR\u00B2 hexagons (", definitions$site_strata_hex_km2, " km\u00B2) ",
      scales::label_number(accuracy = 0.01)(hex_gam), "\nMoran's I ",
      scales::label_number(accuracy = 0.01)(moran)
    )))
  d <- hex_res |>
    left_join(labels, by = "value") |>
    left_join(hexagons, by = "hex") |>
    st_as_sf()
  plot_residuals <- d |>
    ggplot() +
    geom_sf(aes(fill = relative), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey40", linewidth = 0.15) +
    scale_fill_gradientn(
      colours = scico::scico(256, palette = definitions$field_palette_ratio),
      limits = c(-1, 1), breaks = seq(-1, 1, 0.5), oob = scales::squish,
      labels = scales::label_percent(style_positive = "plus"),
      name = "Observed \u2212 predicted share, in % of the crop's national share"
    ) +
    facet_wrap(~label, ncol = 5) +
    coord_sf(datum = NA) +
    labs(
      title = "Where do the models miss? Observed against predicted crop share",
      subtitle = str_glue(
        "Out-of-block GAM predictions of the spatial cross-validation, per hexagon of ",
        "{definitions$site_strata_hex_km2} km\u00B2 (\u2265 {min_points} sample points); the ",
        "difference relative to the crop's national share (+100%: one national share more than ",
        "predicted). Green: more of the crop than the site properties predict, pink: less. Clusters point ",
        "to drivers outside the models (processing plants, farm structure, tradition) or to ",
        "missing site properties. Moran's I: spatial clustering of the residuals with the ",
        "neighbouring hexagons (0: none left, 1: strong)."
      ),
      caption = caption_models
    ) +
    theme_maps() +
    theme(
      strip.text = element_text(face = "bold", size = rel(0.9)),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.title.position = "top"
    )
  n_row <- ceiling(nrow(labels) / 5)
  save_plot("plots/08_site_models/site_models_residuals.png", plot_residuals, width = 20,
            height = 2.5 + 5 * n_row, dpi = 300, bg = "white")
  logged_plots()
}
