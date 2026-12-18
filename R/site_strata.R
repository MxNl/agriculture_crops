# Strata of the arable land for the selection of field sites: hexagons with
# a similar site and a similar crop mix (targets site_strata, one branch per
# scenario of site_strata_scenarios; plots in plots_site_strata).
#
# Sandy and loamy apart (scenario setting sandy_loamy_apart: arable): the
# hexagons first split into sandy (mean sand content >=
# site_strata_texture_sand, SoilGrids 0-30 cm) and loamy, then Ward within
# each class, as the PLAP sites are chosen on sandy and loamy soils; the k
# strata split between the classes in proportion to their arable land (a
# fixed proportion with sandy_loamy_apart: {sandy, loamy}).
#
# Scenarios: the crops (the site_map_crops largest plus extra_crops, e.g.
# potatoes and vegetables for their high pesticide pressure) and their
# weighting: by area (equal_weights: false; the large crops dominate) or
# every crop equally (true).
#
# - units: hexagons of site_strata_hex_km2 with >= site_strata_min_points
#   arable sample points
# - site: per hexagon the mean of each numeric model predictor (R/site_models.R: one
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
#   the number of strata from the data: of the k in site_strata_k_range up
#   to site_strata_k_max, the local peak of the mean silhouette with the
#   highest silhouette (choose_k(); a scenario may fix its k instead); the
#   silhouette and the explained variance of site_strata_k_range as a
#   diagnostic
#
# - results/strata/<scenario>/strata_hexagons.parquet: hexagon, stratum,
#   stability of the hexagon (strata_stability()), arable weight, mean sand content, share of sandy points, class sandy or
#   loamy (texture; scenarios with sandy and loamy apart)
# - results/strata/<scenario>/strata_profiles.parquet: stratum x predictor,
#   mean score
# - results/strata/<scenario>/strata_crops.parquet: stratum x crop, share,
#   ratio, share of the crop's area
# - results/strata/<scenario>/strata_diagnostics.parquet: k, silhouette,
#   explained variance
# - results/strata/<scenario>/strata_stability.parquet: per stratum the
#   mean Jaccard index with its best match in site_strata_bootstrap
#   reclusterings of resampled hexagons (Hennig 2007: > 0.75 stable,
#   < 0.5 dissolved)
# - results/strata/<scenario>/strata_medoids.parquet: per stratum the
#   typical hexagon (closest to the stratum's mean) and the mean distance
#   of the stratum's hexagons to its mean (homogeneity)
# - results/strata/<scenario>/strata_features.parquet: the feature matrix of
#   the clustering per hexagon (site:<property>, crop:<value>,
#   pesticide:<group>)
# - results/strata/<scenario>/strata_pesticides.parquet: per stratum and
#   pesticide group the load (kg/ha of arable land and year, from the PAPA
#   intensity of its crops; R/papa.R) and its ratio to the national load;
#   empty without the PAPA data (papa_strata)

# the scenarios of definitions.yml as a table (name, extra_crops,
# equal_weights, equal_predictors, k, crop_weight, pesticide_weight, years,
# k_sandy, k_loamy), one row per branch. k NA: from the data (choose_k());
# after compute_site_strata() scenarios_k() fills in the chosen k
site_strata_scenarios <- function(definitions) {
  map(definitions$site_strata_scenarios, \(sc) tibble(
    name = sc$name,
    extra_crops = list(as.integer(unlist(sc$extra_crops))),
    equal_weights = isTRUE(sc$equal_weights),
    # every site property weighted equally instead of by its importance for
    # the crops (a site-only reference independent of the crop models)
    equal_predictors = isTRUE(sc$equal_predictors),
    # sandy and loamy apart: the hexagons first split into sandy and loamy,
    # then the strata are split between them in proportion to their arable
    # land (sandy_loamy_apart: arable), or in a fixed proportion
    # (sandy_loamy_apart: {sandy: k_sandy, loamy: k_loamy}); after
    # compute_site_strata() scenarios_k() fills in the k of each class
    apart = !is.null(sc$sandy_loamy_apart),
    k_sandy = as.integer(if (is.list(sc$sandy_loamy_apart)) sc$sandy_loamy_apart$sandy else NA),
    k_loamy = as.integer(if (is.list(sc$sandy_loamy_apart)) sc$sandy_loamy_apart$loamy else NA),
    # the number of strata: fixed by the scenario, else (NA) from the data
    k = as.integer(sc$k %||% NA),
    # the weight of the crop mix, else site_strata_crop_weight (0: site only)
    crop_weight = as.numeric(sc$crop_weight %||% definitions$site_strata_crop_weight),
    # the weight of the pesticide load (PAPA, R/papa.R; 0: none); the site
    # properties get the rest
    pesticide_weight = as.numeric(sc$pesticide_weight %||% 0),
    # the first and last year of the crop mix, else all years
    years = list(as.integer(unlist(sc$years %||% range(definitions$years))))
  )) |>
    list_rbind() |>
    # scenarios with a pesticide load only with the PAPA data (papa_strata)
    filter(pesticide_weight == 0 | isTRUE(definitions$papa_strata))
}

# stability of the strata (after Hennig 2007, clusterboot): the hexagons
# resampled n_boot times (with replacement; each drawn hexagon once),
# reclustered, and per stratum the Jaccard index of its hexagons with the
# most similar new cluster, averaged. Per hexagon: the share of the
# resamples it was drawn in where it stayed in the new cluster most similar
# to its stratum (1: always, 0.5: half of the time). recluster(drawn): the
# strata of the drawn hexagons (default: Ward with k strata). Returns the
# strata (stratum, jaccard, dissolved) and the stability of each hexagon
strata_stability <- function(x, stratum, k, n_boot, seed, recluster = NULL) {
  bootstrap_stability(strata_bootstrap(x, k, n_boot, seed, recluster), stratum, k)
}

# the resamples of strata_stability(): per resample the drawn hexagons and
# their new clusters
strata_bootstrap <- function(x, k, n_boot, seed, recluster = NULL) {
  recluster <- recluster %||% \(drawn) cutree(hclust(dist(x[drawn, ]), method = "ward.D2"), k)
  set.seed(seed)
  map(seq_len(n_boot), \(b) {
    drawn <- sort(unique(sample(nrow(x), nrow(x), replace = TRUE)))
    list(drawn = drawn, new = recluster(drawn))
  })
}

# stability from the resamples of strata_bootstrap(), optionally of merged
# strata (R/site_selection.R): group, the merged stratum of each of the k
# strata (default: none merged). Each stratum is matched to its most similar
# new cluster as above; a merged stratum is matched to the new clusters of
# its members, and a hexagon stays if its new cluster is one of them
bootstrap_stability <- function(boot, stratum, k, group = seq_len(k)) {
  groups <- sort(unique(group))
  n <- length(stratum)
  drawn_count <- kept_count <- numeric(n)
  jaccards <- map(boot, \(b) {
    old <- stratum[b$drawn]
    new <- b$new
    k_new <- max(new)
    # the most similar new cluster of each stratum
    best <- map_int(seq_len(k), \(s) {
      a <- old == s
      if (!any(a)) return(NA_integer_)
      which.max(map_dbl(seq_len(k_new), \(c) sum(a & new == c) / sum(a | new == c)))
    })
    # for each merged stratum: the new clusters matched to its members
    matched <- matrix(FALSE, length(groups), k_new)
    for (s in which(!is.na(best))) matched[match(group[s], groups), best[s]] <- TRUE
    g_old <- match(group[old], groups)
    kept <- matched[cbind(g_old, new)]
    drawn_count[b$drawn] <<- drawn_count[b$drawn] + 1
    kept_count[b$drawn] <<- kept_count[b$drawn] + kept
    map_dbl(seq_along(groups), \(g) {
      a <- g_old == g
      if (!any(a)) return(NA_real_)
      b_new <- matched[g, new]
      sum(a & b_new) / sum(a | b_new)
    })
  }) |>
    do.call(what = rbind)
  list(
    strata = tibble(stratum = groups, jaccard = colMeans(jaccards, na.rm = TRUE),
                    dissolved = colMeans(jaccards < 0.5, na.rm = TRUE)),
    hexagons = if_else(drawn_count > 0, kept_count / drawn_count, NA_real_)
  )
}

# silhouette width of each unit of a clustering from a distance matrix
silhouette_widths <- function(d, cl) {
  k <- max(cl)
  member <- outer(cl, seq_len(k), `==`)
  counts <- colSums(member)
  mean_d <- (d %*% member) / matrix(counts, length(cl), k, byrow = TRUE)
  own <- mean_d[cbind(seq_along(cl), cl)] * counts[cl] / pmax(counts[cl] - 1, 1)
  mean_d[cbind(seq_along(cl), cl)] <- Inf
  other <- apply(mean_d, 1, min)
  s <- (other - own) / pmax(own, other)
  s[counts[cl] == 1] <- 0
  s
}

mean_silhouette <- function(d, cl) mean(silhouette_widths(d, cl))

# is the chosen k supported by the data? the k in site_strata_k_range whose
# mean silhouette is a local peak (at least that of both neighbours, so not
# the ends of the range): there the strata separate better than with one
# more or one fewer; choose_k() takes the peak with the highest silhouette up to
# site_strata_k_max (ADR 28), a k off a peak means no peak up to it or a k
# fixed by the scenario
silhouette_peaks <- function(diagnostics) {
  d <- arrange(diagnostics, k)
  s <- d$silhouette
  n <- length(s)
  peak <- c(FALSE, s[-c(1, n)] >= s[-c(n - 1, n)] & s[-c(1, n)] >= s[-c(1, 2)], FALSE)
  d$k[peak]
}

# the number of strata from the data: of the k up to k_max, the silhouette
# peak with the highest mean silhouette (no peak: the highest silhouette).
# The silhouette curve is flat (the site conditions change gradually), so
# its peaks are where the strata separate best, not natural groups
choose_k <- function(diagnostics, k_max) {
  d <- filter(diagnostics, k <= k_max)
  peaks <- intersect(silhouette_peaks(diagnostics), d$k)
  candidates <- if (length(peaks) > 0) filter(d, k %in% peaks) else d
  candidates$k[which.max(candidates$silhouette)]
}

# the scenarios with the k chosen in compute_site_strata() (from the
# diagnostics: k; sandy and loamy apart: k_sandy and k_loamy from the
# strata of the sandy hexagons)
scenarios_k <- function(scenarios, site_strata) {
  for (i in seq_len(nrow(scenarios))) {
    paths <- site_strata[str_detect(site_strata, str_c("/", scenarios$name[i], "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    diagnostics <- arrow::read_parquet(path("diagnostics"))
    scenarios$k[i] <- diagnostics$k[diagnostics$chosen]
    if (scenarios$apart[i]) {
      hexagons <- arrow::read_parquet(path("hexagons"), col_select = c("stratum", "texture"))
      scenarios$k_sandy[i] <- n_distinct(hexagons$stratum[hexagons$texture == "sandy"])
      scenarios$k_loamy[i] <- scenarios$k[i] - scenarios$k_sandy[i]
    }
  }
  scenarios
}

# the feature matrix of the hexagons of a scenario: per hexagon the site
# scores (weighted by importance, or equally with equal_predictors), the
# crop shares and, with a pesticide weight, the pesticide load per group;
# the blocks scaled to the same total variance and weighted by the crop and
# pesticide weights. table: the site table, restricted to the scenario's
# years; intensity: the pesticide intensity per crop (R/papa.R, NULL: none).
# Returns the hexagons (hex, points, base, site means, crop shares,
# pesticide loads in kg/ha), the matrix x (columns "site:<property>",
# "crop:<value>", "pesticide:<group>"), the predictor weights, and the
# hexagon of each arable point (point_hex, NA: none)
strata_features <- function(table, model_data, model_files, scenario, definitions, states,
                            hex_km2 = definitions$site_strata_hex_km2,
                            min_points = definitions$site_strata_min_points,
                            equal_predictors = FALSE, intensity = NULL,
                            importance_from = "shap") {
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
  # in the GAMs of the crops (importance_from "permutation": of the
  # permutation importance in the forests), weighted by crop area (or every
  # crop equally)
  predictors <- unique(arrow::read_parquet(model_data[2])$representative)
  models <- map(model_files, readRDS)
  models <- models[map_int(models, \(m) m$performance$value) %in% crops]
  crops <- map_int(models, \(m) m$performance$value)
  area <- crop_area[as.character(crops)]
  importance <- map(models, "importance") |>
    list_rbind() |>
    mutate(share = .data[[importance_from]] / sum(.data[[importance_from]], na.rm = TRUE),
           .by = value) |>
    filter(variable %in% predictors) |>
    left_join(tibble(value = crops, area = if (equal) 1 else area), by = "value") |>
    summarise(weight = weighted.mean(share, area, na.rm = TRUE), .by = variable)
  if (equal_predictors) importance$weight <- 1

  # site scores of the arable points
  scores <- map(importance$variable, \(n) {
    x <- table[[n]][arable]
    replace_na(qnorm((rank(x, na.last = "keep") - 0.5) / sum(!is.na(x))), 0)
  }) |>
    set_names(importance$variable) |>
    as_tibble()

  # hexagon means of the scores and crop shares
  hex <- point_hexagons(table[arable, ], states, hex_km2)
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
    filter(points >= min_points)

  # pesticide load of the hexagons (kg/ha of arable land and year), from
  # all crops, not only those of the crop block
  if (!is.null(intensity)) {
    all_crops <- intersect(names(weights$crops), as.character(unique(intensity$value)))
    crop_sums <- tibble(hex = hex, base = base) |>
      bind_cols(as_tibble(map(set_names(all_crops), \(v) weights$crops[[v]][arable]))) |>
      filter(hex %in% hexagons$hex) |>
      summarise(across(everything(), sum), .by = hex)
    crop_sums <- crop_sums[match(hexagons$hex, crop_sums$hex), ]
    hexagons <- bind_cols(hexagons, pesticide_load(
      as.matrix(crop_sums[all_crops]), crop_sums$base, intensity
    ))
  }
  load_cols <- names(hexagons)[str_starts(names(hexagons), "load_")]

  # feature matrix: both blocks scaled to the same total variance
  site <- scale(as.matrix(hexagons[importance$variable])) %*%
    diag(sqrt(importance$weight / sum(importance$weight)), nrow(importance))
  # square-root shares: centred (the large crops vary most and dominate), or
  # standardised (every crop counts equally, so e.g. potatoes and vegetables
  # shape the strata as much as maize)
  mix <- scale(sqrt(as.matrix(hexagons[str_c("crop_", crops)])), scale = equal)
  block <- \(m) m / sqrt(sum(apply(m, 2, var)))
  alpha <- scenario$crop_weight
  beta <- scenario$pesticide_weight %||% 0
  x <- cbind(sqrt(1 - alpha - beta) * block(site), sqrt(alpha) * block(mix))
  colnames(x) <- c(str_c("site:", importance$variable), str_c("crop:", crops))
  # pesticide load: standardised per group (each group counts equally)
  if (beta > 0) {
    if (length(load_cols) == 0) stop("Scenario ", scenario$name, ": no pesticide intensity")
    load <- scale(as.matrix(hexagons[load_cols]))
    colnames(load) <- str_c("pesticide:", str_remove(load_cols, "^load_"))
    x <- cbind(x, sqrt(beta) * block(load))
  }
  # (a crop weight of 0: the crop block is 0 and adds nothing)
  x[!is.finite(x)] <- 0
  list(hexagons = hexagons, x = x, importance = importance,
       point_hex = if_else(hex %in% hexagons$hex, hex, NA_integer_), arable = arable,
       base = base)
}

# strata of the feature matrix x: Ward clustering (or k-means) into k
# strata, numbered by arable weight w (1 = largest)
strata_cluster <- function(x, k, w, method = "ward", seed = 1) {
  cl <- if (method == "kmeans") {
    set.seed(seed)
    kmeans(x, k, nstart = 50, iter.max = 100)$cluster
  } else {
    cutree(hclust(dist(x), method = "ward.D2"), k)
  }
  sizes <- tapply(w, cl, sum)
  as.integer(rank(-sizes, ties.method = "first")[as.character(cl)])
}

# sandy and loamy apart: the strata of the sandy hexagons (1..k_sandy, numbered by
# arable weight) and of the loamy ones (k_sandy + 1..k), each by
# strata_cluster(); a class with fewer hexagons than strata gets one per
# hexagon
strata_cluster_apart <- function(x, sandy, k_sandy, k_loamy, w, method = "ward", seed = 1) {
  stratum <- integer(nrow(x))
  for (class in c(TRUE, FALSE)) {
    i <- which(sandy == class)
    k_class <- min(if (class) k_sandy else k_loamy, length(i))
    offset <- if (class) 0L else k_sandy
    stratum[i] <- offset + if (k_class > 1) {
      strata_cluster(x[i, , drop = FALSE], k_class, w[i], method, seed)
    } else 1L
  }
  stratum
}

compute_site_strata <- function(site_table, model_data, model_files, scenario, definitions,
                                legend_file, states, pesticide_intensity = character(0)) {
  use_context(definitions, legend_file, states)
  table <- arrow::read_parquet(site_table)
  # the crop mix of the scenario's years only
  years_scenario <- seq(scenario$years[[1]][1], scenario$years[[1]][2])
  table <- table |>
    select(!(starts_with("crop_") & !any_of(str_c("crop_", years_scenario))))
  intensity <- if (length(pesticide_intensity) > 0) {
    read_csv(pesticide_intensity, show_col_types = FALSE)
  }
  features <- strata_features(table, model_data, model_files, scenario, definitions, states,
                              equal_predictors = isTRUE(scenario$equal_predictors),
                              intensity = intensity)
  hexagons <- features$hexagons
  importance <- features$importance
  x <- features$x

  # sand of the hexagons: mean sand content and the share of the arable
  # points with at least site_strata_texture_sand % (sandy)
  threshold <- definitions$site_strata_texture_sand
  sand <- tibble(hex = features$point_hex, base = features$base,
                 sand = table$sand[features$arable]) |>
    filter(!is.na(hex), !is.na(sand)) |>
    summarise(sandy_share = sum(base * (sand >= threshold)) / sum(base),
              sand = weighted.mean(sand, base), .by = hex)
  hexagons <- hexagons |> left_join(sand, by = "hex")
  apart <- scenario$apart
  # sandy: mean sand content of the hexagon above the threshold (no sand
  # values: loamy)
  sandy <- coalesce(hexagons$sand >= threshold, FALSE)
  # k strata split between sandy and loamy in proportion to their arable
  # land, or in the fixed proportion of the scenario
  sandy_arable <- if (is.na(scenario$k_sandy)) {
    sum(hexagons$base[sandy]) / sum(hexagons$base)
  } else {
    scenario$k_sandy / (scenario$k_sandy + scenario$k_loamy)
  }
  split_k <- \(k) {
    k_s <- max(1L, round(k * sandy_arable))
    c(k_s, max(1L, k - k_s))
  }
  cluster_k <- if (apart) {
    \(rows, k) strata_cluster_apart(x[rows, , drop = FALSE], sandy[rows], split_k(k)[1],
                                    split_k(k)[2], hexagons$base[rows])
  } else {
    \(rows, k) strata_cluster(x[rows, , drop = FALSE], k, hexagons$base[rows])
  }

  d <- as.matrix(dist(x))
  total <- sum(scale(x, scale = FALSE)^2)
  ks <- seq(definitions$site_strata_k_range[1], definitions$site_strata_k_range[2])
  all_rows <- seq_len(nrow(x))
  diagnostics <- map(ks, \(k) {
    cl <- cluster_k(all_rows, k)
    within <- sum(map_dbl(split(seq_len(nrow(x)), cl), \(i) sum(scale(x[i, , drop = FALSE], scale = FALSE)^2)))
    tibble(k = k, silhouette = mean_silhouette(d, cl), explained = 1 - within / total)
  }) |>
    list_rbind()
  # the number of strata: fixed by the scenario, else from the data
  if (is.na(scenario$k)) scenario$k <- choose_k(diagnostics, definitions$site_strata_k_max)
  if (apart) {
    scenario$k_sandy <- split_k(scenario$k)[1]
    scenario$k_loamy <- split_k(scenario$k)[2]
    message(str_glue("Strata {scenario$name}: {round(100 * sandy_arable)}% of the arable ",
                     "land sandy, {scenario$k_sandy} sandy and {scenario$k_loamy} loamy strata"))
  }
  diagnostics$chosen <- diagnostics$k == scenario$k
  message(str_glue("Strata {scenario$name}: k = {scenario$k} (silhouette peaks: ",
                   "{str_flatten_comma(silhouette_peaks(diagnostics))})"))

  # strata numbered by arable area (1 = largest; sandy and loamy apart: the sandy
  # strata first)
  hexagons$stratum <- if (apart) {
    strata_cluster_apart(x, sandy, scenario$k_sandy, scenario$k_loamy, hexagons$base)
  } else {
    strata_cluster(x, scenario$k, hexagons$base)
  }
  hexagons$texture <- if (apart) if_else(sandy, "sandy", "loamy") else NA_character_

  stability <- strata_stability(
    x, hexagons$stratum, scenario$k, definitions$site_strata_bootstrap,
    definitions$site_sample_seed,
    recluster = if (apart) \(drawn) strata_cluster_apart(
      x[drawn, , drop = FALSE], sandy[drawn], scenario$k_sandy, scenario$k_loamy,
      hexagons$base[drawn]
    )
  )
  hexagons$stability <- stability$hexagons
  stability <- stability$strata
  # typical hexagon: the closest to the stratum's mean in the feature space;
  # homogeneity: the mean distance of the stratum's hexagons to its mean
  medoids <- map(seq_len(scenario$k), \(s) {
    i <- which(hexagons$stratum == s)
    centre <- colMeans(x[i, , drop = FALSE])
    distance <- sqrt(rowSums(sweep(x[i, , drop = FALSE], 2, centre)^2))
    tibble(stratum = s, hex = hexagons$hex[i][which.min(distance)],
           spread = mean(distance))
  }) |>
    list_rbind()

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
  # pesticide load of the strata (kg/ha of arable land and year; empty
  # without the PAPA data) and its ratio to the national load
  strata_pesticides <- if (!any(str_starts(names(hexagons), "load_"))) {
    tibble(stratum = integer(), group = character(), load = double(), ratio = double())
  } else hexagons |>
    select(stratum, base, starts_with("load_")) |>
    pivot_longer(starts_with("load_"), names_to = "group", names_prefix = "load_",
                 values_to = "load") |>
    summarise(load = weighted.mean(load, base), base = sum(base), .by = c(stratum, group)) |>
    mutate(ratio = load / weighted.mean(load, base), .by = group) |>
    select(stratum, group, load, ratio)

  dir_out <- file.path("results/strata", scenario$name)
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  paths <- file.path(dir_out, str_c("strata_", c("hexagons", "profiles", "crops", "diagnostics",
                                                 "stability", "medoids", "features",
                                                 "pesticides"),
                                    ".parquet"))
  arrow::write_parquet(hexagons |> select(hex, stratum, stability, points, base, sand,
                                          sandy_share, texture, starts_with("load_")),
                       paths[1])
  arrow::write_parquet(profiles, paths[2])
  arrow::write_parquet(strata_crops, paths[3])
  arrow::write_parquet(diagnostics, paths[4])
  arrow::write_parquet(stability, paths[5])
  arrow::write_parquet(medoids, paths[6])
  arrow::write_parquet(bind_cols(tibble(hex = hexagons$hex), as_tibble(x)), paths[7])
  arrow::write_parquet(strata_pesticides, paths[8])
  paths
}

# all scenarios, with the colours of scenario_colours() (target
# plots_site_strata)
plot_all_site_strata <- function(site_strata, scenarios, variables, definitions, legend_file,
                                 states, accuracy) {
  use_context(definitions, legend_file, states)
  palette <- scenario_colours(site_strata, scenarios)
  scenarios <- scenarios_k(scenarios, site_strata)
  map(seq_len(nrow(scenarios)), \(i) {
    paths <- site_strata[str_detect(site_strata, str_c("/", scenarios$name[i], "/"))]
    plot_site_strata(paths, scenarios[i, ], palette, variables, definitions, legend_file, states,
                     accuracy)
  }) |>
    unlist()
}

plot_site_strata <- function(site_strata, scenario, palette, variables, definitions, legend_file,
                             states, accuracy) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  extra <- legend$class[match(scenario$extra_crops[[1]], legend$value)]
  crop_text <- str_c(
    "the ", definitions$site_map_crops, " largest crops",
    if (length(extra) > 0) str_c(" plus ", str_flatten_comma(str_to_lower(extra), " and ")),
    if (scenario$equal_weights) ", every crop equally" else ", weighted by area",
    ", ", str_flatten(scenario$years[[1]], "\u2013")
  )
  pesticide_text <- if ((scenario$pesticide_weight %||% 0) > 0) {
    str_glue(" and their pesticide load per group (JKI PAPA intensity of their crops; ",
             "{scales::label_percent()(scenario$pesticide_weight)} of the weight)")
  } else {
    ""
  }
  texture_text <- if (isTRUE(scenario$apart)) {
    str_glue("Sandy and loamy apart: the hexagons first split into sandy (mean sand \u2265 ",
             "{definitions$site_strata_texture_sand}%, SoilGrids 0\u201330 cm) and loamy, then ",
             "{scenario$k_sandy} and {scenario$k_loamy} strata within, in proportion to their ",
             "arable land (purity: share of the ",
             "stratum's sample points in its texture class). ")
  } else {
    ""
  }
  weight_text <- if (isTRUE(scenario$equal_predictors)) {
    "every property weighted equally"
  } else {
    "weighted by their importance for the crops in the models"
  }
  f1 <- read_crop_accuracy(accuracy)
  hexagons <- arrow::read_parquet(site_strata[1])
  profiles <- arrow::read_parquet(site_strata[2]) |>
    left_join(variables |> select(variable = name, short, group), by = "variable")
  strata_crops <- arrow::read_parquet(site_strata[3])
  diagnostics <- arrow::read_parquet(site_strata[4])
  stability <- arrow::read_parquet(site_strata[5])
  medoids <- arrow::read_parquet(site_strata[6])
  k <- max(hexagons$stratum)
  colours <- strata_palette(palette, scenario$name)
  crops <- strata_crops |>
    summarise(area = sum(area), .by = value) |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    left_join(f1, by = "value") |>
    arrange(desc(area)) |>
    # the accuracy of the crop map (F1 score of DLR, mean of the years)
    mutate(class = str_c(class, " (F1 ", scales::label_number(accuracy = 0.01)(f1), ")"))
  caption_strata <- str_c(
    "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
    "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
  )

  strata <- strata_names(site_strata, variables) |>
    mutate(axis = str_c("{", colours[stratum], " \u25A0} ", stratum))

  # 1. map and profiles
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    inner_join(hexagons, by = "hex")
  plot_map <- hex_sf |>
    ggplot() +
    geom_sf(aes(fill = factor(stratum)), colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.15) +
    # the typical hexagon of each stratum
    geom_sf(data = hex_sf |> filter(hex %in% medoids$hex), fill = NA, colour = "black",
            linewidth = 0.6) +
    scale_fill_manual(values = colours, guide = "none") +
    coord_sf(datum = NA) +
    theme_maps()
  # the legend with room for 12 strata: the map keeps its size and position
  # whatever the number of strata (scenarios compared side by side)
  plot_map <- plot_map / fixed_legend(colours, strata$label) +
    plot_layout(heights = c(3.2, 1))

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
  # with a pesticide load: its ratio per group below the crops
  pesticide <- (scenario$pesticide_weight %||% 0) > 0 && length(site_strata) >= 8
  pesticide_rows <- if (pesticide) {
    arrow::read_parquet(site_strata[8]) |>
      transmute(stratum, ratio, crop_label = str_c("Pesticide load: ", str_replace(group, "_", " ")))
  }
  crop_levels <- str_c("{", crops$colour, " \u25A0} ", crops$class)
  plot_crops <- strata_crops |>
    left_join(crops |> select(value, class, colour), by = "value") |>
    mutate(crop_label = str_c("{", colour, " \u25A0} ", class)) |>
    select(stratum, ratio, crop_label) |>
    bind_rows(pesticide_rows) |>
    mutate(
      crop_label = factor(crop_label, levels = rev(c(crop_levels,
                                                     sort(unique(pesticide_rows$crop_label))))),
      stratum = factor(strata$axis[stratum], levels = strata$axis)
    ) |>
    ggplot(aes(stratum, crop_label, fill = ratio)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    scale_fill_ratio(definitions, name = "Selection ratio\n(1 = as on all\narable land)") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL, title = if (pesticide) "Crops and pesticide load" else "Crops") +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.x.top = axis_strata,
          axis.text.y.left = element_crops, plot.title = element_text(size = rel(0.9)))

  # both columns as fixed cells: the width of the labels on the right (e.g.
  # longer crop names) does not move the map
  plot_strata <- (wrap_elements(full = plot_map) |
                    wrap_elements(full = plot_site / plot_crops + plot_layout(heights = c(1.4, 1)))) +
    plot_layout(widths = c(1.1, 1)) +
    plot_annotation(
      title = str_glue("Strata of the arable land: similar site{if (scenario$crop_weight > 0) ' and crop mix' else ''} ({scenario$name})"),
      subtitle = str_glue(
        "Hexagons of {definitions$site_strata_hex_km2} km\u00B2 grouped into {k} strata (Ward ",
        "clustering) by their site properties (one per group of correlated ones, {weight_text})",
        "{if (scenario$crop_weight > 0) str_glue(' and their crop mix ({crop_text}; ', scales::label_percent()(scenario$crop_weight), ' of the weight)') else '; the crop mix not used'}",
        "{pesticide_text}. ",
        "{texture_text}Strata need not be connected. Legend: the two most distinctive site properties, the ",
        "most over-represented crop, ",
        "{if (pesticide) 'the pesticide group farthest from the national load, ' else ''}",
        "the share of the arable land, the stability (mean Jaccard ",
        "index in {definitions$site_strata_bootstrap} bootstrap reclusterings; > 0.75 stable, ",
        "< 0.5 not). Outlined: the typical hexagon of each stratum (closest to its mean)."
      ),
      caption = caption_strata,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/09_strata/strata-map_{scenario$name}.png"), plot_strata, width = 22, height = 15, dpi = 300,
            bg = "white")

  # 2. how many strata: diagnostics and coverage of the top crops
  coverage <- strata_crops |>
    summarise(area = sum(area), .by = stratum) |>
    arrange(desc(area)) |>
    mutate(n = row_number(), covered = cumsum(area) / sum(area))
  peaks <- silhouette_peaks(diagnostics)
  supported <- k %in% peaks
  plot_k <- diagnostics |>
    mutate(peak = k %in% peaks) |>
    pivot_longer(c(silhouette, explained), names_to = "measure") |>
    mutate(measure = factor(measure, levels = c("silhouette", "explained"), labels = c(
      "Mean silhouette width (open: local peak)", "Share of the variance between the strata"
    )), peak = peak & measure == levels(measure)[1]) |>
    ggplot(aes(k, value)) +
    geom_line(colour = "grey40") +
    geom_point(aes(colour = chosen), size = 2.5, show.legend = FALSE) +
    geom_point(data = \(d) filter(d, peak), shape = 1, size = 5, stroke = 0.9,
               colour = definitions$specialty_colour) +
    scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = definitions$specialty_colour)) +
    scale_x_continuous(breaks = diagnostics$k) +
    facet_wrap(~measure, ncol = 1, scales = "free_y") +
    labs(x = "Number of strata k", y = NULL, title = if (supported) {
      str_glue("Separation of the strata (k = {k}: a peak)")
    } else {
      str_glue("Separation of the strata (k = {k}: no peak)")
    }) +
    theme_charts()
  n_80 <- coverage$n[which(coverage$covered >= 0.8)[1]]
  plot_coverage <- coverage |>
    ggplot(aes(n, covered)) +
    geom_hline(yintercept = 0.8, linetype = "dashed", colour = "grey50") +
    annotate("segment", x = n_80, xend = n_80, y = 0, yend = 0.8, linetype = "dashed",
             colour = "grey50") +
    annotate("label", x = n_80, y = 0.4, label = str_glue("{n_80} of the {k} strata\ncover 80%"),
             size = 3.4, family = plot_font, linewidth = 0, fill = "white") +
    geom_step(colour = "grey30") +
    geom_point(colour = definitions$specialty_colour) +
    scale_x_continuous(breaks = coverage$n) +
    scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
    labs(x = str_glue("Strata of the chosen {k}, largest first (not the number k)"), y = NULL,
         title = str_glue("Within the chosen {k} strata: the top crops' area covered")) +
    theme_charts()
  plot_stability <- stability |>
    ggplot(aes(jaccard, factor(stratum, levels = rev(seq_len(k))))) +
    annotate("rect", xmin = 0.75, xmax = 1, ymin = -Inf, ymax = Inf, fill = "grey92") +
    geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey50") +
    geom_col(aes(fill = factor(stratum)), width = 0.7, show.legend = FALSE) +
    scale_fill_manual(values = colours) +
    scale_x_continuous(limits = c(0, 1), expand = expansion(0)) +
    labs(x = "Mean Jaccard index (grey: stable, dashed: dissolved below)", y = "Stratum",
         title = "Stability of each stratum") +
    theme_charts()
  plot_choice <- (plot_k | plot_coverage | plot_stability) +
    plot_annotation(
      title = str_glue("How many strata? ({scenario$name})"),
      subtitle = str_glue(
        "Left: Ward clustering with k strata; the chosen k ({k}) is marked, circled: the k at ",
        "a local peak of the silhouette ({str_flatten_comma(peaks)}), where the strata separate ",
        "better than with one more or fewer; the chosen k is the peak with the highest silhouette up to ",
        "{definitions$site_strata_k_max} (off a peak: none up to it, or k fixed by the scenario). Middle: within the ",
        "chosen {k} strata, the share of the top crops' area in the largest of them (its x axis ",
        "counts strata of this partition, not k); dashed: 80%. Right: how ",
        "often each stratum reappears when the hexagons are resampled ",
        "({definitions$site_strata_bootstrap} times; Hennig 2007)."
      ),
      theme = theme_charts()
    )
  save_plot(str_glue("plots/09_strata/strata-k_{scenario$name}.png"), plot_choice, width = 22, height = 8, dpi = 300,
            bg = "white")

  # 3. stability of the hexagons: one small map per stratum, its hexagons in
  # three classes as shades of its colour (core full, the others paler), the
  # hexagons of the other strata grey; one hue per map keeps the classes
  # apart, also for pale strata
  # (classes and shades: stability_class(), R/strata_export.R)
  levels_core <- unname(stability_levels)
  fade <- unname(stability_fade)
  hex_stability <- hex_sf |>
    filter(!is.na(stability)) |>
    mutate(class = factor(levels_core[as.integer(stability_class(stability))], levels = levels_core),
           fill = mix_colours(colours[stratum], "#FFFFFF", fade[as.integer(class)]))
  # per stratum the share of its arable land in each class, in the panel title
  shares <- hex_stability |>
    st_drop_geometry() |>
    summarise(base = sum(base), .by = c(stratum, class)) |>
    complete(stratum, class, fill = list(base = 0)) |>
    mutate(share = base / sum(base), .by = stratum) |>
    arrange(stratum, class) |>
    summarise(classes = str_flatten(str_c(
      c("core", "0.5\u20130.75", "unstable"), " ",
      scales::label_percent(accuracy = 1)(share)
    ), " \u00B7 "), .by = stratum)
  panel_labels <- strata |>
    inner_join(shares, by = "stratum") |>
    mutate(panel = str_c(str_wrap(label, 45), "\n", classes))
  hex_stability <- hex_stability |>
    mutate(panel = factor(panel_labels$panel[match(stratum, panel_labels$stratum)],
                          levels = panel_labels$panel))
  n_col <- min(4, ceiling(sqrt(nrow(panel_labels))) + 1)
  n_row <- ceiling(nrow(panel_labels) / n_col)
  # legend: the three classes as shades of a neutral grey
  legend_colours <- set_names(mix_colours(rep("#404040", 3), "#FFFFFF", fade), levels_core)
  plot_stability_all <- ggplot() +
    geom_sf(data = hex_sf |> select(geometry), fill = "grey90", colour = NA) +
    geom_sf(aes(fill = fill), data = hex_stability, colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey40", linewidth = 0.1) +
    # the typical hexagon of the stratum (as on the map of the strata)
    geom_sf(data = hex_stability |> filter(hex %in% medoids$hex), fill = NA, colour = "black",
            linewidth = 0.6) +
    # invisible points for the legend of the classes
    geom_point(aes(x, y, colour = class), shape = 15, size = 0,
               data = tibble(x = st_coordinates(st_centroid(st_union(states)))[1],
                             y = st_coordinates(st_centroid(st_union(states)))[2],
                             class = factor(levels_core, levels = levels_core))) +
    facet_wrap(~panel, ncol = n_col) +
    scale_fill_identity() +
    scale_colour_manual(
      values = legend_colours, drop = FALSE,
      name = str_glue("Stability of the hexagon ({definitions$site_strata_hex_km2} km\u00B2; ",
                      "shades of the stratum's colour; grey: other strata)"),
      guide = guide_legend(override.aes = list(size = 6), title.position = "top")
    ) +
    coord_sf(datum = NA) +
    labs(
      title = str_glue("Where is each stratum robust? ({scenario$name})"),
      subtitle = str_glue(
        "The hexagons resampled {definitions$site_strata_bootstrap} times and reclustered ",
        "(Hennig 2007); stability of a hexagon: the share of the resamples it was drawn in where ",
        "it fell into the new cluster most similar to its stratum. One map per stratum: full ",
        "colour the core (\u2265 0.75), paler: often in another stratum, mostly at the ",
        "transition between strata, as the site conditions change gradually. Above each map ",
        "of a stratum: the share of its arable land per class. Outlined: the typical hexagon of ",
        "the stratum (closest to its mean). Sites for the field trials are best chosen in the ",
        "core of a stratum."
      ),
      caption = caption_strata
    ) +
    theme_maps() +
    theme(legend.position = "bottom", strip.text = element_text(size = rel(0.8), hjust = 0))
  save_plot(str_glue("plots/09_strata/strata-stability_{scenario$name}.png"), plot_stability_all,
            width = 4.5 * n_col + 1, height = 5.2 * n_row + 3.5, dpi = 300, bg = "white")

  logged_plots()
}
