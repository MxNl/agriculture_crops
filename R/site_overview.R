# Overview of the site profiles (R/site_profiles.R): which site properties
# distinguish each crop most, and site regions of the arable land
# (targets site_importance, site_regions; plots in R/plot_site_overview.R).
#
# Importance: the total variation distance between the distribution of a
# property where a crop grows and on all arable land (weights as in the
# profiles): half the sum of |crop share - arable share| over the classes,
# i.e. the share of the crop's area that would have to move to other classes
# to be distributed like all arable land (0 = the same distribution). As
# each crop is part of the arable land, the distance stays well below 1; it
# ranks the properties, its size reads as a share. Numeric properties are compared
# in the ten decile classes of all arable land, categorical ones in their
# classes (classes with < 0.5 % of the arable land as one "other" class), so
# both are on one scale. Direction: whether the crop's median is higher
# (numeric), or the class most over-represented (categorical).
#
# Redundancy: numeric properties correlated by |Spearman r| >= site_redundancy_r
# on arable land form a group (complete linkage, so every pair in a group is
# that strongly correlated); per crop only the most distinctive property of
# a group is ranked, so the ranking is not filled with e.g. temperature,
# degree days and hot days.
#
# Site regions: k-means clusters of the sample points on one
# property per group (the most distinctive on average), as normal scores of
# their ranks (robust to skew and units). The number of regions: the largest
# mean silhouette width within site_regions_k_range, unless site_regions_k
# is set to a number.
#
# - results/site_importance.parquet: crop x property, importance, direction
# - results/site_variable_groups.parquet: property, group, representative
# - results/site_regions_k<k>.parquet: point, x, y, region (per k of
#   site_regions_k)
# - results/site_region_profiles_k<k>.parquet: region x property, mean score
# - results/site_region_crops_k<k>.parquet: region x crop, selection ratio
# - results/site_region_diagnostics.parquet: silhouette and explained
#   variance per k of site_regions_k_range

# total variation distance of two distributions given as shares
variation_distance <- function(p, q) sum(abs(p - q), na.rm = TRUE) / 2

# shares of the weights per class (NA classes left out)
class_shares <- function(w, class, levels) {
  keep <- !is.na(class)
  s <- tapply(w[keep], factor(class[keep], levels = levels), sum)
  s[is.na(s)] <- 0
  s / sum(s)
}

# the weights of the profiles: years per point with each crop, and with any
# arable crop (baseline); see compute_site_profiles()
site_weights <- function(table) {
  years_long <- crop_years(table)
  baseline <- years_long |> summarise(years = sum(years), .by = point)
  base_w <- baseline$years[match(table$point, baseline$point)]
  base_w[is.na(base_w)] <- 0
  crops <- sort(unique(years_long$value))
  crop_w <- map(crops, \(v) {
    yl <- years_long |> filter(value == v)
    w <- numeric(nrow(table))
    w[match(yl$point, table$point)] <- yl$years
    w
  }) |>
    set_names(crops)
  list(base = base_w, crops = crop_w)
}

# the properties of the overview: numeric ones with values at >= 50 % of the
# points (as in the profiles), and the categorical ones
overview_variables <- function(table, variables) {
  variables |>
    filter(type %in% c("numeric", "categorical"), name %in% names(table)) |>
    filter(map_lgl(name, \(n) mean(!is.na(table[[n]])) >= 0.5))
}

# Spearman correlation of numeric properties on a subsample of the points
# (also drawn in plots/06_site_profiles/site_property_groups.png)
variable_correlation <- function(table, numeric, seed) {
  set.seed(seed)
  rows <- sample(nrow(table), min(nrow(table), 2e5))
  ranks <- map(numeric, \(n) rank(table[[n]][rows], na.last = "keep")) |>
    set_names(numeric) |>
    as_tibble()
  r <- cor(ranks, use = "pairwise.complete.obs")
  r[is.na(r)] <- 0
  r
}

# tree of the numeric properties: complete linkage on 1 - |r|, so every
# pair in a group cut at 1 - r_min correlates by at least r_min
variable_tree <- function(r) hclust(as.dist(1 - abs(r)), method = "complete")

# groups of strongly correlated numeric properties
variable_groups <- function(table, variables, r_min, seed) {
  numeric <- variables |> filter(type == "numeric") |> pull(name)
  r <- variable_correlation(table, numeric, seed)
  group <- cutree(variable_tree(r), h = 1 - r_min)
  bind_rows(
    tibble(variable = numeric, group = str_c("g", group[numeric])),
    # categorical properties: each its own group
    variables |>
      filter(type == "categorical") |>
      transmute(variable = name, group = str_c("c_", name))
  ) |>
    # non-site drivers (R/site_drivers.R): ranked like site properties, but
    # not part of the site scores (site regions, expected crop shares)
    mutate(driver = variable %in% variables$name[variables$source == "driver"])
}

compute_site_importance <- function(site_table, variables, definitions, legend_file) {
  use_context(definitions, legend_file)
  table <- arrow::read_parquet(site_table)
  weights <- site_weights(table)
  base_w <- weights$base
  vars <- overview_variables(table, variables)

  importance <- map(seq_len(nrow(vars)), \(i) {
    var <- vars$name[i]
    x <- table[[var]]
    if (vars$type[i] == "numeric") {
      wq <- quantile_function(x)
      breaks <- unique(wq(base_w, seq(0, 1, 0.1)))
      class <- findInterval(x, breaks, rightmost.closed = TRUE, all.inside = TRUE)
      levels <- sort(unique(class))
      base_median <- wq(base_w, 0.5)
    } else {
      share <- class_shares(base_w, x, sort(unique(x)))
      major <- names(share)[share >= 0.005]
      class <- if_else(x %in% major | is.na(x), x, "other")
      levels <- sort(unique(na.omit(class)))
    }
    p_base <- class_shares(base_w, class, levels)
    map(names(weights$crops), \(v) {
      w <- weights$crops[[v]]
      p_crop <- class_shares(w, class, levels)
      if (vars$type[i] == "numeric") {
        direction <- sign(wq(w, 0.5) - base_median)
        top_class <- NA_character_
      } else {
        direction <- NA_real_
        over <- p_crop - p_base
        over <- over[names(over) != "other"]
        top_class <- names(over)[which.max(over)]
      }
      tibble(
        value = as.integer(v), variable = var,
        importance = variation_distance(p_crop, p_base), direction = direction,
        top_class = top_class, weight = sum(w)
      )
    }) |>
      list_rbind()
  }) |>
    list_rbind()

  groups <- variable_groups(
    table, vars, definitions$site_redundancy_r, definitions$site_sample_seed
  ) |>
    # representative: the most distinctive property of a group on average
    left_join(
      importance |> summarise(mean_importance = weighted.mean(importance, weight), .by = variable),
      by = "variable"
    ) |>
    mutate(representative = variable[which.max(mean_importance)], .by = group)

  dir.create("results", showWarnings = FALSE)
  paths <- c("results/site_importance.parquet", "results/site_variable_groups.parquet")
  arrow::write_parquet(importance, paths[1])
  arrow::write_parquet(groups, paths[2])
  paths
}

# per crop the most distinctive property of each group, ranked
rank_site_properties <- function(importance, groups, n) {
  importance |>
    left_join(groups |> select(variable, cluster = group), by = "variable") |>
    slice_max(importance, n = 1, by = c(value, cluster), with_ties = FALSE) |>
    select(-cluster) |>
    arrange(value, desc(importance)) |>
    mutate(rank = row_number(), .by = value) |>
    filter(rank <= n)
}

# the site scores of the points: the numeric group representatives with
# values at >= 90 % of the points, as normal scores of their ranks (a point
# without a value gets the median score 0)
site_scores <- function(table, groups) {
  reps <- groups |>
    filter(variable == representative, str_starts(group, "g"), !driver) |>
    pull(variable)
  reps <- reps[map_lgl(reps, \(n) mean(!is.na(table[[n]])) >= 0.9)]
  map(reps, \(n) {
    x <- table[[n]]
    z <- qnorm((rank(x, na.last = "keep") - 0.5) / sum(!is.na(x)))
    replace_na(z, 0)
  }) |>
    set_names(reps) |>
    as_tibble()
}

# k-means for a million points: the centres from a random subsample of up to
# 200,000 points (MacQueen, up to 1000 iterations; Hartigan-Wong stalls on
# these data), then every point to its
# nearest centre; returns the cluster of each row of x
kmeans_large <- function(x, k, seed, nstart = 3) {
  set.seed(seed)
  rows <- if (nrow(x) > 2e5) sample(nrow(x), 2e5) else seq_len(nrow(x))
  centres <- kmeans(x[rows, ], centers = k, nstart = nstart, iter.max = 1000,
                    algorithm = "MacQueen")$centers
  # squared distances |x|^2 - 2 x.c + |c|^2, in chunks of rows
  chunks <- split(seq_len(nrow(x)), ceiling(seq_len(nrow(x)) / 1e5))
  unlist(map(chunks, \(i) {
    d <- -2 * x[i, , drop = FALSE] %*% t(centres) +
      matrix(rowSums(centres^2), length(i), k, byrow = TRUE)
    max.col(-d, ties.method = "first")
  }), use.names = FALSE)
}

# quality of k regions: k-means on a subsample of 50,000 points; the mean
# silhouette width of 5,000 of them (how much closer a point is to the
# points of its own region than to those of the nearest other region, -1 to
# 1) and the share of the variance between the regions
region_diagnostics <- function(x, k, seed) {
  set.seed(seed)
  rows <- sample(nrow(x), min(nrow(x), 5e4))
  fit <- kmeans(x[rows, ], centers = k, nstart = 5, iter.max = 1000, algorithm = "MacQueen")
  eval <- seq_len(min(length(rows), 5000))
  cl <- fit$cluster[eval]
  d <- as.matrix(dist(x[rows[eval], ]))
  # mean distance of each point to the points of each region
  member <- outer(cl, seq_len(k), `==`)
  counts <- colSums(member)
  mean_d <- (d %*% member) / matrix(counts, length(cl), k, byrow = TRUE)
  own <- mean_d[cbind(seq_along(cl), cl)] * counts[cl] / pmax(counts[cl] - 1, 1)
  mean_d[cbind(seq_along(cl), cl)] <- Inf
  other <- apply(mean_d, 1, min)
  tibble(k = k, silhouette = mean((other - own) / pmax(own, other)),
         explained = fit$betweenss / fit$totss)
}

# site regions: k-means of the points on the group representatives
compute_site_regions <- function(site_table, site_importance, variables, definitions,
                                 legend_file) {
  use_context(definitions, legend_file)
  table <- arrow::read_parquet(site_table)
  groups <- arrow::read_parquet(site_importance[2])
  weights <- site_weights(table)

  scores <- site_scores(table, groups)

  # only arable points (weight > 0)
  arable <- weights$base > 0
  x <- as.matrix(scores[arable, ])

  # quality of each k of site_regions_k_range
  diagnostics <- map(seq(definitions$site_regions_k_range[1], definitions$site_regions_k_range[2]),
                     \(k) region_diagnostics(x, k, definitions$site_sample_seed)) |>
    list_rbind()
  # numbers of regions: the k of site_regions_k (one or several), or "auto"
  # = the k of site_regions_k_range with the largest mean silhouette width
  ks <- if (is.numeric(unlist(definitions$site_regions_k))) {
    as.integer(unlist(definitions$site_regions_k))
  } else {
    diagnostics$k[which.max(diagnostics$silhouette)]
  }
  diagnostics$chosen <- diagnostics$k %in% ks

  dir.create("results", showWarnings = FALSE)
  paths <- map(ks, \(k) {
    message("Site regions: k = ", k, " (mean silhouette ",
            round(diagnostics$silhouette[diagnostics$k == k], 3), ")")
    cluster <- kmeans_large(x, k, definitions$site_sample_seed, nstart = 10)
    # regions numbered by size (1 = largest share of arable land)
    sizes <- tapply(weights$base[arable], cluster, sum)
    renumber <- rank(-sizes, ties.method = "first")
    region <- rep(NA_integer_, nrow(table))
    region[arable] <- as.integer(renumber[cluster])

    # mean score per region and property, and the share of each property's
    # variance between the regions (eta^2)
    long <- scores |>
      mutate(region = region, w = weights$base) |>
      filter(!is.na(region)) |>
      pivot_longer(-c(region, w), names_to = "variable", values_to = "score")
    eta2 <- long |>
      mutate(mean_all = weighted.mean(score, w), .by = variable) |>
      mutate(mean_region = weighted.mean(score, w), .by = c(variable, region)) |>
      summarise(eta2 = sum(w * (mean_region - mean_all)^2) / sum(w * (score - mean_all)^2),
                .by = variable)
    profiles <- long |>
      summarise(score = weighted.mean(score, w), .by = c(region, variable)) |>
      left_join(eta2, by = "variable")

    base_share <- class_shares(weights$base, region, seq_len(k))
    crops <- map(names(weights$crops), \(v) {
      share <- class_shares(weights$crops[[v]], region, seq_len(k))
      tibble(value = as.integer(v), region = seq_along(share),
             crop_share = as.numeric(share), base_share = as.numeric(base_share),
             ratio = crop_share / base_share)
    }) |>
      list_rbind()

    paths_k <- str_c("results/", c("site_regions", "site_region_profiles", "site_region_crops"),
                     "_k", k, ".parquet")
    arrow::write_parquet(tibble(point = table$point, x = table$x, y = table$y, region = region),
                         paths_k[1])
    arrow::write_parquet(profiles, paths_k[2])
    arrow::write_parquet(crops, paths_k[3])
    paths_k
  }) |>
    unlist()
  path_diagnostics <- "results/site_region_diagnostics.parquet"
  arrow::write_parquet(diagnostics, path_diagnostics)
  c(paths, path_diagnostics)
}
