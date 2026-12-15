# Models of the crop locations from the site properties (targets model_data,
# model_crop; plots in plots_site_models; fitted with tidymodels, ADR 29).
#
# Per crop (the site_map_crops largest, plus site_crops_extra): the share of years with the crop at
# a sample point (crop years / arable years), from one property per group
# of correlated ones (|r| >= site_model_redundancy_r) and the categorical
# properties, on a random subsample of site_model_n points; without the
# non-site drivers (processing and biogas plants, livestock: cause or
# consequence of the crops) and the properties of site_model_exclude.
#
# - GAM (mgcv::bam, quasibinomial, one smooth per numeric property):
#   response curves with 95 % bands, and the SHAP value of each property: in an additive model it is
#   exactly the property's centred term (link scale), so the mean |SHAP|
#   ranks the properties
# - random forest (ranger, regression of the share, weighted by the arable
#   years, leaves recomputed as weighted means): permutation importance, as
#   a check without the additive form
# - spatial confounding: the GAM refitted with a smooth of the coordinates;
#   per property the ratio of its effect with and without
# - spatial block cross-validation: blocks of site_model_block_km assigned
#   to site_model_folds folds; R^2 of the shares on the held-out blocks
#
# - results/models/model_data.parquet; results/models/crop_<value>.rds per crop
#   (performance, importance, response curves with bands, R^2 per fold,
#   concurvity, dispersion, spatial confounding,
#   the out-of-block predictions of the cross-validation)
#
# Diagnostics (R/site_model_diagnostics.R): R^2 per fold and per hexagon
# scale, calibration, concurvity, spatial confounding, maps of the residuals

# model data --------------------------------------------------------------------------

prepare_model_data <- function(site_table, site_importance, variables, definitions,
                               legend_file) {
  use_context(definitions, legend_file)
  table <- arrow::read_parquet(site_table)
  groups <- arrow::read_parquet(site_importance[2])
  weights <- site_weights(table)
  arable <- which(weights$base > 0)
  set.seed(definitions$site_sample_seed)
  rows <- if (length(arable) > definitions$site_model_n) {
    sort(sample(arable, definitions$site_model_n))
  } else {
    arable
  }

  # predictors: the numeric group representatives with values at >= 50 % of
  # the points (the rest: median), the categorical properties (classes with
  # < 1 % of the points: "other", missing: "missing")
  # numeric properties: regrouped more strictly than in the descriptive
  # overview (|r| >= site_model_redundancy_r), as correlated predictors split
  # their joint effect arbitrarily, into opposite curves; per group the
  # property most distinctive on average (site_importance). The non-site
  # drivers (processing and biogas plants, livestock) are left
  # out: whether the crops follow them or they the crops is not clear;
  # so are the properties of site_model_exclude (proxies such as elevation)
  importance <- arrow::read_parquet(site_importance[1]) |>
    summarise(mean_importance = weighted.mean(importance, weight), .by = variable)
  candidates <- variables |>
    filter(type == "numeric", name %in% groups$variable, source != "driver",
           !name %in% as.character(definitions$site_model_exclude)) |>
    filter(map_lgl(name, \(n) mean(!is.na(table[[n]])) >= 0.5))
  model_groups <- variable_groups(table, candidates, definitions$site_model_redundancy_r,
                                  definitions$site_sample_seed) |>
    filter(str_starts(group, "g")) |>
    left_join(importance, by = "variable") |>
    mutate(representative = variable[which.max(mean_importance)], .by = group)
  numeric <- unique(model_groups$representative)
  message("Model predictors (numeric): ", str_flatten_comma(numeric))

  # categorical properties: of two nearly identical ones (Cramer's V >= 0.8)
  # the one with more classes
  categorical <- variables |>
    filter(type == "categorical", name %in% names(table)) |>
    pull(name)
  categorical <- drop_redundant_categories(table[arable, categorical], 0.8)

  data <- tibble(point = table$point[rows], x = table$x[rows], y = table$y[rows],
                 arable_years = weights$base[rows])
  for (n in numeric) {
    v <- table[[n]][rows]
    data[[n]] <- replace_na(v, median(v, na.rm = TRUE))
  }
  for (n in categorical) {
    data[[n]] <- table[[n]][rows] |>
      replace_na("missing") |>
      fct_lump_prop(0.01, other_level = "other") |>
      as.character()
  }
  crop_area <- map_dbl(weights$crops, sum)
  crops <- names(sort(crop_area, decreasing = TRUE))[seq_len(min(
    definitions$site_map_crops, length(crop_area)
  ))]
  # plus crops chosen for their high pesticide pressure (site_crops_extra,
  # e.g. potatoes and vegetables)
  crops <- union(crops, intersect(as.character(definitions$site_crops_extra), names(crop_area)))
  for (v in crops) data[[str_c("crop_", v)]] <- weights$crops[[v]][rows]

  # spatial blocks for the cross-validation (spatialsample): squares of
  # site_model_block_km, assigned at random to site_model_folds folds; the
  # fold of each point is saved, so every crop has the same folds
  set.seed(definitions$site_sample_seed)
  blocks <- spatialsample::spatial_block_cv(
    st_as_sf(data[c("x", "y")], coords = c("x", "y"), crs = definitions$crs_reference),
    method = "random", v = definitions$site_model_folds,
    cellsize = definitions$site_model_block_km * 1000, square = TRUE
  )
  data$fold <- NA_integer_
  for (k in seq_along(blocks$splits)) data$fold[rsample::complement(blocks$splits[[k]])] <- k

  dir.create("results/models", showWarnings = FALSE, recursive = TRUE)
  paths <- c("results/models/model_data.parquet", "results/models/model_groups.parquet")
  arrow::write_parquet(data, paths[1])
  # the properties each predictor stands for (for the labels of the plots)
  arrow::write_parquet(model_groups |> select(variable, representative), paths[2])
  paths
}

# the crops of the model data (target model_crops)
model_crops <- function(model_data) {
  names <- names(arrow::open_dataset(model_data[1]))
  as.integer(str_remove(names[str_starts(names, "crop_")], "crop_"))
}

# models of one crop ---------------------------------------------------------------------

# predictor columns of the model data
model_predictors <- function(data) {
  setdiff(names(data), c("point", "x", "y", "x_km", "y_km", "arable_years", "fold", "share", "w",
                         names(data)[str_starts(names(data), "crop_")]))
}

# Cramer's V of two categorical vectors
cramers_v <- function(a, b) {
  tab <- table(a, b)
  # (a property with one class only is redundant with nothing)
  if (min(dim(tab)) < 2) return(0)
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  as.numeric(sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1))))
}

# names of the columns of a table of categorical properties, without those
# nearly identical (Cramer's V >= v_max) to one with more classes
drop_redundant_categories <- function(categories, v_max) {
  set.seed(1)
  rows <- sample(nrow(categories), min(nrow(categories), 2e5))
  d <- map(categories, \(x) replace_na(as.character(x), "missing")[rows])
  keep <- names(d)[order(-map_int(d, n_distinct))]
  for (n in rev(keep)) {
    others <- setdiff(keep, n)
    if (any(map_dbl(others, \(o) cramers_v(d[[n]], d[[o]])) >= v_max)) {
      message("Model predictors: ", n, " left out, nearly identical to another category")
      keep <- others
    }
  }
  intersect(names(d), keep)
}

# the GAM (mgcv::bam) on the shares, weighted by the arable years: with a
# proportion as response and the number of years as weights, the
# quasibinomial likelihood is that of cbind(crop years, other years).
# Categorical properties as random effects in the formula (shrunk, so a
# class cannot take an extreme value against a correlated property).
# quasibinomial: the years at a point are not independent (rotation, the
# farm), the variance is 1-5 times the binomial; the scale is estimated,
# so the curves are smoothed more and their bands are wider.
# "fitted probabilities numerically 0 or 1": shares of practically 0 at
# some points (e.g. sugar beet in the uplands); harmless for a penalised
# GAM, so muffled. Up to 500 iterations (mgcv: 200; rare crops on the
# training data of a fold needed more); a fit that still does not converge
# keeps its last estimate and is logged with its label and marked
# (converged_fit = FALSE). Called by the parsnip engine "bam"
fit_bam <- function(formula, data, weights = NULL, threads = 1, label = "") {
  converged <- TRUE
  data$.weights <- as.numeric(weights %||% rep(1, nrow(data)))
  model <- withCallingHandlers(
    mgcv::bam(formula, data = data, weights = .weights, family = quasibinomial(),
              discrete = TRUE, nthreads = threads, control = mgcv::gam.control(maxit = 500)),
    warning = \(w) {
      if (str_detect(conditionMessage(w), "fitted probabilities numerically 0 or 1")) {
        invokeRestart("muffleWarning")
      }
      if (str_detect(conditionMessage(w), "did not converge")) {
        converged <<- FALSE
        message("GAM ", label, ": not converged after 500 iterations (last estimate kept)")
        invokeRestart("muffleWarning")
      }
    }
  )
  model$converged_fit <- converged
  model
}

# random forest of the shares, weighted by the arable years: ranger uses the
# weights only to draw the points of each tree, so its leaves average the
# drawn points unweighted and overestimate rare crops (+10-25 % for forage,
# other winter cereals and vegetables). The leaf values are therefore
# recomputed as the weighted mean share of all training points in the leaf
# (forest_predict()). Called by the parsnip engine "ranger_weighted"
fit_forest <- function(x, y, weights = NULL, threads = 1, importance = "none") {
  x <- as.data.frame(x)
  w <- as.numeric(weights %||% rep(1, nrow(x)))
  model <- ranger::ranger(
    x = x, y = y, case.weights = w, num.trees = 300, min.node.size = 50,
    importance = importance, num.threads = threads, seed = 1
  )
  nodes <- predict(model, x, type = "terminalNodes", num.threads = threads)$predictions
  model$weighted_leaves <- map(seq_len(ncol(nodes)), \(t) {
    sums <- rowsum(cbind(w * y, w), nodes[, t])
    set_names(sums[, 1] / sums[, 2], rownames(sums))
  })
  model$threads <- threads
  model
}

forest_predict <- function(model, new_data) {
  nodes <- predict(model, as.data.frame(new_data), type = "terminalNodes",
                   num.threads = model$threads)$predictions
  rowMeans(vapply(seq_along(model$weighted_leaves),
                  \(t) model$weighted_leaves[[t]][as.character(nodes[, t])],
                  numeric(nrow(new_data))), na.rm = TRUE)
}

# the two models as parsnip engines (tidymodels), so that resampling,
# workflows and metrics are those of tidymodels: "bam" for
# gen_additive_mod() (fit_bam()) and "ranger_weighted" for rand_forest()
# (fit_forest()). Registered once per R session
register_model_engines <- function() {
  if (!"bam" %in% parsnip::show_engines("gen_additive_mod")$engine) {
    parsnip::set_model_engine("gen_additive_mod", mode = "regression", eng = "bam")
    parsnip::set_dependency("gen_additive_mod", eng = "bam", pkg = "mgcv", mode = "regression")
    parsnip::set_fit("gen_additive_mod", eng = "bam", mode = "regression", value = list(
      interface = "formula", protect = c("formula", "data", "weights"),
      func = c(fun = "fit_bam"), defaults = list()
    ))
    parsnip::set_encoding("gen_additive_mod", eng = "bam", mode = "regression", options = list(
      predictor_indicators = "none", compute_intercept = FALSE, remove_intercept = FALSE,
      allow_sparse_x = FALSE
    ))
    parsnip::set_pred("gen_additive_mod", eng = "bam", mode = "regression", type = "numeric",
                      value = list(pre = NULL, post = \(x, object) as.numeric(x),
                                   func = c(fun = "predict"),
                                   args = list(object = rlang::expr(object$fit),
                                               newdata = rlang::expr(new_data),
                                               type = "response")))
  }
  if (!"ranger_weighted" %in% parsnip::show_engines("rand_forest")$engine) {
    parsnip::set_model_engine("rand_forest", mode = "regression", eng = "ranger_weighted")
    parsnip::set_dependency("rand_forest", eng = "ranger_weighted", pkg = "ranger",
                            mode = "regression")
    parsnip::set_fit("rand_forest", eng = "ranger_weighted", mode = "regression", value = list(
      interface = "data.frame", protect = c("x", "y", "weights"),
      func = c(fun = "fit_forest"), defaults = list()
    ))
    parsnip::set_encoding("rand_forest", eng = "ranger_weighted", mode = "regression",
                          options = list(predictor_indicators = "none",
                                         compute_intercept = FALSE, remove_intercept = FALSE,
                                         allow_sparse_x = FALSE))
    parsnip::set_pred("rand_forest", eng = "ranger_weighted", mode = "regression",
                      type = "numeric",
                      value = list(pre = NULL, post = NULL, func = c(fun = "forest_predict"),
                                   args = list(model = rlang::expr(object$fit),
                                               new_data = rlang::expr(new_data))))
  }
  invisible()
}

# workflows of the two models for one crop: the share of years with the crop
# from the predictors, weighted by the arable years (frequency weights,
# which yardstick also uses for the R^2). location: the GAM plus a smooth
# of the coordinates (km), for the check of spatial confounding
crop_workflows <- function(crop_col, numeric, categorical, threads, location = FALSE,
                           importance = "none", label = crop_col) {
  register_model_engines()
  predictors <- c(numeric, categorical, if (location) c("x_km", "y_km"))
  terms <- c(str_glue("s({numeric}, k = 6, bs = 'cr')"), str_glue("s({categorical}, bs = 're')"),
             if (location) "s(x_km, y_km, k = 100)")
  variables <- \(wf) wf |>
    workflows::add_variables(outcomes = share, predictors = all_of(predictors)) |>
    workflows::add_case_weights(w)
  list(
    gam = workflows::workflow() |>
      variables() |>
      workflows::add_model(
        parsnip::gen_additive_mod() |>
          parsnip::set_engine("bam", threads = threads, label = label) |>
          parsnip::set_mode("regression"),
        formula = as.formula(str_c("share ~ ", str_flatten(terms, " + ")))
      ),
    forest = workflows::workflow() |>
      variables() |>
      workflows::add_model(
        parsnip::rand_forest() |>
          parsnip::set_engine("ranger_weighted", threads = threads, importance = importance) |>
          parsnip::set_mode("regression")
      )
  )
}

# weighted R^2 of predicted shares (yardstick's traditional R^2, 1 - SSE /
# SST, with the arable years as case weights)
weighted_r2 <- function(observed, predicted, w) {
  yardstick::rsq_trad_vec(observed, predicted, case_weights = w)
}

fit_crop_models <- function(model_data, crop, definitions) {
  crop_col <- str_c("crop_", crop)
  data <- arrow::read_parquet(model_data[1]) |>
    mutate(across(where(is.character), as.factor),
           share = .data[[crop_col]] / arable_years,
           w = hardhat::frequency_weights(arable_years),
           x_km = x / 1000, y_km = y / 1000)
  predictors <- model_predictors(data)
  numeric <- predictors[map_lgl(predictors, \(n) is.numeric(data[[n]]))]
  categorical <- setdiff(predictors, numeric)
  # categorical properties with one class only cannot enter the GAM
  categorical <- categorical[map_lgl(categorical, \(n) n_distinct(data[[n]]) > 1)]
  threads <- definitions$site_model_threads
  share <- data$share

  # spatial block cross-validation (rsample): the folds of the model data
  # (spatialsample blocks, prepare_model_data()); out-of-block predictions
  # of both models (tune::fit_resamples), whether each GAM converged
  folds <- sort(unique(data$fold))
  resamples <- rsample::manual_rset(
    map(folds, \(k) rsample::make_splits(
      list(analysis = which(data$fold != k), assessment = which(data$fold == k)), data
    )),
    ids = str_c("Fold", folds)
  )
  control <- tune::control_resamples(
    save_pred = TRUE,
    extract = \(x) isTRUE(workflows::extract_fit_engine(x)$converged_fit)
  )
  workflows_cv <- crop_workflows(crop_col, numeric, categorical, threads,
                                 label = str_glue("{crop_col}, cross-validation"))
  resampled <- map(workflows_cv, \(wf) tune::fit_resamples(
    wf, resamples, metrics = yardstick::metric_set(yardstick::rsq_trad), control = control
  ))
  predictions <- map(resampled, \(r) tune::collect_predictions(r) |> arrange(.row))
  cv <- tibble(
    fold = data$fold[predictions$gam$.row],
    point = data$point[predictions$gam$.row],
    gam = predictions$gam$.pred,
    forest = predictions$forest$.pred[match(predictions$gam$.row, predictions$forest$.row)],
    observed = share[predictions$gam$.row],
    w = data$arable_years[predictions$gam$.row]
  )
  converged_cv <- unlist(map(resampled$gam$.extracts, \(e) unlist(e$.extracts)))
  performance <- tibble(
    value = crop,
    r2_gam = weighted_r2(cv$observed, cv$gam, cv$w),
    r2_forest = weighted_r2(cv$observed, cv$forest, cv$w)
  )
  # R^2 per fold (yardstick, weighted by the arable years)
  folds <- map(names(resampled), \(m) tune::collect_metrics(resampled[[m]], summarize = FALSE) |>
                 transmute(fold = as.integer(str_remove(id, "Fold")), model = m, r2 = .estimate)) |>
    list_rbind() |>
    pivot_wider(names_from = model, values_from = r2, names_prefix = "r2_") |>
    mutate(value = crop)

  # final models on all points
  workflows_final <- crop_workflows(crop_col, numeric, categorical, threads,
                                    importance = "permutation",
                                    label = str_glue("{crop_col}, final"))
  gam <- workflows::extract_fit_engine(generics::fit(workflows_final$gam, data))
  forest <- workflows::extract_fit_engine(generics::fit(workflows_final$forest, data))
  performance$deviance_explained <- 1 - gam$deviance / gam$null.deviance
  # dispersion: the variance relative to the binomial (1: binomial)
  performance$dispersion <- gam$sig2
  # concurvity (the nonlinear analogue of collinearity): per term the share
  # of it that the other terms can reproduce (mgcv's "estimate", from the
  # fitted curves; the "worst" case is near 1 for nearly every term with the
  # categorical random effects); > 0.8: the curve is not well identified
  concurvity <- tryCatch(
    mgcv::concurvity(gam, full = TRUE)["estimate", ],
    error = \(e) set_names(rep(NA_real_, length(gam$smooth)), map_chr(gam$smooth, "label"))
  )
  concurvity <- tibble(value = crop, variable = str_remove_all(names(concurvity), "^s\\(|\\)$"),
                       concurvity = as.numeric(concurvity)) |>
    filter(variable != "para")

  # spatial confounding: the GAM again with a smooth of the coordinates; per
  # property its mean |term| with the location against without. Near 1: the
  # effect holds within regions; well below 1: it partly stands for the
  # region (farm structure, history, processing plants); above 1: the
  # property follows the location so closely (e.g. a north-south gradient)
  # that the two split their effect arbitrarily
  gam_location <- crop_workflows(crop_col, numeric, categorical, threads, location = TRUE,
                                 label = str_glue("{crop_col}, with location"))$gam |>
    generics::fit(data) |>
    workflows::extract_fit_engine()
  # fits that did not converge (folds, final model, model with location)
  performance$not_converged <- sum(!converged_cv) + !gam$converged_fit +
    !gam_location$converged_fit
  terms_location <- predict(gam_location, type = "terms")
  location <- tibble(
    variable = str_remove_all(colnames(terms_location), "^s\\(|\\)$"),
    shap_location = colMeans(abs(sweep(terms_location, 2, colMeans(terms_location))))
  )
  # the share of the location smooth in the summed mean |terms|
  performance$location_share <- location$shap_location[location$variable == "x_km,y_km"] /
    sum(location$shap_location)

  # GAM SHAP values: the centred terms (link scale); a categorical property
  # is one term
  terms <- predict(gam, type = "terms")
  term_names <- str_remove_all(colnames(terms), "^s\\(|\\)$")
  importance <- tibble(
    value = crop,
    variable = term_names,
    shap = colMeans(abs(sweep(terms, 2, colMeans(terms))))
  ) |>
    left_join(location |> filter(variable != "x_km,y_km"), by = "variable") |>
    mutate(location_ratio = shap_location / shap) |>
    full_join(
      tibble(variable = names(forest$variable.importance),
             permutation = pmax(forest$variable.importance, 0)),
      by = "variable"
    ) |>
    mutate(value = crop)

  # response curves of the numeric properties: the share of years with the
  # crop over the 2nd-98th percentile, the other properties at their median
  # or most frequent class, with the 95 % band of the GAM
  typical <- data[1, predictors]
  for (n in numeric) typical[[n]] <- median(data[[n]])
  for (n in categorical) typical[[n]] <- factor(names(which.max(table(data[[n]]))),
                                                levels = levels(data[[n]]))
  curves <- map(numeric, \(n) {
    grid <- seq(quantile(data[[n]], 0.02), quantile(data[[n]], 0.98), length.out = 40)
    new <- typical[rep(1, length(grid)), ]
    new[[n]] <- grid
    p <- predict(gam, new, type = "link", se.fit = TRUE)
    tibble(value = crop, variable = n, x = grid, share = plogis(as.numeric(p$fit)),
           lower = plogis(as.numeric(p$fit - 1.96 * p$se.fit)),
           upper = plogis(as.numeric(p$fit + 1.96 * p$se.fit)))
  }) |>
    list_rbind()

  path <- str_glue("results/models/crop_{crop}.rds")
  saveRDS(list(performance = performance, importance = importance, curves = curves,
               national = weighted.mean(share, data$arable_years), folds = folds,
               concurvity = concurvity,
               # out-of-block predictions of the cross-validation, per point
               cv = cv |> select(point, fold, observed, w, gam, forest)), path)
  message(str_glue("{format(Sys.time(), '%H:%M')} models of crop {crop}: ",
                   "R2 GAM {round(performance$r2_gam, 2)}, forest {round(performance$r2_forest, 2)}"))
  path
}

# plots ------------------------------------------------------------------------------------

plot_site_models <- function(model_files, model_data, variables, definitions, legend_file,
                             accuracy) {
  use_context(definitions, legend_file)
  start_plot_log()
  results <- map(model_files, readRDS)
  performance <- map(results, "performance") |> list_rbind()
  importance <- map(results, "importance") |> list_rbind()
  curves <- map(results, "curves") |> list_rbind()
  national <- tibble(value = performance$value, national = map_dbl(results, "national"))

  # labels: a predictor with the properties of its group, e.g. "Frost days
  # (+ Temperature, Veg. period begin)"
  members <- arrow::read_parquet(model_data[2]) |>
    filter(variable != representative) |>
    left_join(variables |> select(variable = name, member = short), by = "variable") |>
    summarise(members = str_flatten_comma(member), .by = representative)
  info <- variables |>
    select(variable = name, short, group)
  # the curve panels name the group members too
  info_groups <- info |>
    left_join(members, by = c("variable" = "representative")) |>
    mutate(short = if_else(is.na(members), short, str_c(short, " (+ ", members, ")")))
  note_groups <- members |>
    left_join(info |> select(representative = variable, short), by = "representative") |>
    transmute(text = str_c(short, ": also ", members)) |>
    pull(text) |>
    str_flatten("; ")
  theme_levels <- names(site_group_colours)
  crops <- importance |>
    summarise(weight = 1, .by = value) |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    left_join(performance, by = "value") |>
    left_join(read_crop_accuracy(accuracy), by = "value") |>
    mutate(crop_label = str_c(
      "{", colour, " \u25A0} ", class, " (R\u00B2 ",
      scales::label_number(accuracy = 0.01)(r2_gam), " / ",
      scales::label_number(accuracy = 0.01)(r2_forest), "; map F1 ",
      scales::label_number(accuracy = 0.01)(f1), ")"
    ))
  # crops in the order of the files (largest first)
  crops <- crops[match(performance$value, crops$value), ] |>
    mutate(crop_label = factor(crop_label, levels = rev(crop_label)))
  element_crops <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  caption_models <- str_c(
    "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
    "(ISRIC), DWD, Hengl & Parente (2021), KIT."
  )
  sample_text <- str_glue(
    "{scales::label_comma()(definitions$site_model_n)} random arable sample points; ",
    "R\u00B2: GAM / random forest, spatial cross-validation ({definitions$site_model_folds} ",
    "folds of {definitions$site_model_block_km} km blocks); map F1: accuracy of the DLR crop ",
    "map for the crop (mean F1 score of the years, DLR)"
  )

  # 1. importance: share of the crop's total, GAM SHAP and forest permutation
  imp <- importance |>
    pivot_longer(c(shap, permutation), names_to = "method", values_to = "score") |>
    mutate(score = score / sum(score, na.rm = TRUE), .by = c(value, method)) |>
    left_join(info, by = "variable") |>
    left_join(crops |> select(value, crop_label), by = "value") |>
    mutate(
      group = factor(group, levels = theme_levels),
      method = factor(method, levels = c("shap", "permutation"),
                      labels = c("GAM: mean |SHAP|", "Random forest: permutation"))
    ) |>
    # (a property a model could not use, e.g. a class shared by all points)
    filter(!is.na(short), !is.na(score))
  order_vars <- imp |>
    summarise(score = mean(score, na.rm = TRUE), .by = c(short, group)) |>
    arrange(group, desc(score)) |>
    pull(short)

  plot_importance <- imp |>
    mutate(short = factor(short, levels = order_vars)) |>
    ggplot(aes(short, crop_label, fill = score)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = if_else(score >= 0.1, scales::label_percent(accuracy = 1)(score), "")),
              size = 2.6, colour = "white") +
    scale_fill_gradientn(colours = scico::scico(256, palette = "lapaz", direction = -1),
                         limits = c(0, 0.4), oob = scales::squish,
                         labels = scales::label_percent(), name = "Share of the crop's importance") +
    scale_x_discrete(position = "top") +
    facet_wrap(~method, ncol = 1) +
    labs(
      title = "Which properties explain where the crops are grown?",
      subtitle = str_glue(
        "Importance of each site property (soil, terrain, climate, hydrology) in models of the share of years with ",
        "the crop, as a share of the crop's total. GAM: mean absolute SHAP value (the ",
        "centred term of the property); random forest: permutation importance. {sample_text}."
      ),
      caption = str_c(
        str_wrap(str_c("Each property stands for the properties correlated with it ",
                       "(|r| \u2265 ", definitions$site_model_redundancy_r, "): ", note_groups, "."), 220),
        "\n", caption_models
      ),
      x = NULL, y = NULL
    ) +
    theme_charts() +
    theme(
      panel.grid = element_blank(),
      axis.text.y.left = element_crops,
      axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5, size = rel(0.8)),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.title.position = "top"
    )
  save_plot("plots/08_site_models/site_models_importance.png", plot_importance,
            width = 5 + 0.38 * length(order_vars), height = 5 + 0.9 * nrow(crops),
            dpi = 300, bg = "white")

  # 2. response curves of the 4 most important numeric properties per crop
  top <- importance |>
    filter(variable %in% curves$variable) |>
    slice_max(shap, n = 4, by = value, with_ties = FALSE) |>
    mutate(rank = row_number(), .by = value)
  d <- curves |>
    inner_join(top |> select(value, variable, rank), by = c("value", "variable")) |>
    left_join(info_groups, by = "variable") |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    left_join(national, by = "value") |>
    mutate(
      panel = str_wrap(str_c(class, ": ", short), 45),
      panel = factor(panel, levels = unique(panel[order(match(value, performance$value), rank)]))
    )
  plot_curves <- d |>
    ggplot(aes(x, share)) +
    geom_hline(aes(yintercept = national), linetype = "dashed", colour = "grey50",
               linewidth = 0.3) +
    geom_ribbon(aes(ymin = lower, ymax = upper, fill = colour), alpha = 0.2) +
    geom_line(aes(colour = colour), linewidth = 0.9) +
    scale_colour_identity() +
    scale_fill_identity() +
    # (no fixed accuracy: rare crops, e.g. potatoes, need decimals)
    scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
    facet_wrap(~panel, ncol = 4, scales = "free") +
    labs(
      title = "How the crop share changes along its most important properties",
      subtitle = str_glue(
        "GAM response curves: share of years with the crop along each of the crop's four most ",
        "important properties (2nd to 98th percentile), the others at their median, with the ",
        "95% confidence band (quasibinomial); dashed: the crop's share on all arable land. ",
        "{sample_text}."
      ),
      caption = caption_models, x = NULL, y = "Share of years with the crop"
    ) +
    theme_charts() +
    theme(strip.text = element_text(face = "bold", size = rel(0.75)))
  save_plot("plots/08_site_models/site_models_curves.png", plot_curves, width = 16,
            height = 2.5 + 3 * ceiling(nlevels(d$panel) / 4), dpi = 300, bg = "white")

  logged_plots()
}
