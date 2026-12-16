# Descriptive site profiles of the arable crops: where each crop is grown
# compared with all arable land, from the site table of R/site_data.R
# (target site_profiles; plots in target plots_site_profiles).
#
# Each sample point counts for a crop with the number of years it grew the
# crop (all years), and for the baseline, all arable land, with its number of
# years with an arable crop; so crop rotation is averaged out and the
# profiles are proportional to the crop area.
#
# - shift: the percentile of the baseline at which the crop's median lies,
#   minus 50 (in percentage points / 100): +0.35 = the typical field of the
#   crop lies at the 85th percentile of all arable land. Bounded (-0.5 to
#   0.5), independent of units and of the spread (an IQR-based shift is
#   inflated for narrow or discrete variables); ties count half (mid-rank)
# - selection ratio per decile: the baseline is split into ten classes of
#   equal weight per variable; ratio = share of the crop's weight in a class /
#   share of the baseline (0.1); 1 = as often as on average, 2 = twice
# - categorical variables (soil type, groundwater class): selection ratio
#   per class
#
# - results/site_profiles.parquet, results/site_deciles.parquet,
#   results/site_categories.parquet

# weighted quantiles: the smallest value whose cumulative weight reaches p.
# quantile_function(x) sorts x once and returns a function of the weights,
# so many weightings of one variable (the crops) need one sort only
quantile_function <- function(x) {
  o <- order(x, na.last = NA)
  xs <- x[o]
  function(w, probs) {
    ws <- w[o]
    cw <- cumsum(ws) / sum(ws)
    xs[findInterval(probs, cw, left.open = TRUE) + 1]
  }
}
weighted_quantile <- function(x, w, probs) quantile_function(x)(w, probs)

# weighted percentile (0-1) of a value in the distribution of x; values
# equal to it count half (mid-rank)
baseline_percentile <- function(x, w, value) {
  keep <- !is.na(x)
  x <- x[keep]
  w <- w[keep]
  (sum(w[x < value]) + sum(w[x == value]) / 2) / sum(w)
}

# years per point and arable crop (long), and the baseline weight per point
crop_years <- function(table) {
  table |>
    select(point, starts_with("crop_")) |>
    pivot_longer(-point, values_to = "value") |>
    filter(value %in% arable_values) |>
    count(point, value, name = "years")
}

compute_site_profiles <- function(site_table, variables, definitions, legend_file) {
  use_context(definitions, legend_file)
  table <- arrow::read_parquet(site_table)
  years_long <- crop_years(table)
  baseline <- years_long |>
    group_by(point) |>
    summarise(years = sum(years))
  base_w <- baseline$years[match(table$point, baseline$point)]

  numeric <- variables |> filter(type == "numeric")
  crops <- sort(unique(years_long$value))
  # weights per crop and point (0 where the crop never grew), as columns
  crop_w <- map(crops, \(v) {
    yl <- years_long |> filter(value == v)
    w <- numeric(nrow(table))
    w[match(yl$point, table$point)] <- yl$years
    w
  }) |>
    set_names(crops)

  profiles <- list()
  deciles <- list()
  for (var in numeric$name) {
    x <- table[[var]]
    # variables without values at most points (e.g. a wrong CRS or nodata
    # value of a source) are left out; build_site_table() warns about them
    if (sum(!is.na(x)) < 0.5 * length(x)) {
      message("Site profiles: ", var, " left out, values at < 50% of the sample points")
      next
    }
    wq <- quantile_function(x)
    base_q <- wq(base_w, c(0.25, 0.5, 0.75))
    # decile classes of the baseline; their medians as positions
    breaks <- unique(wq(base_w, seq(0, 1, 0.1)))
    class <- findInterval(x, breaks, rightmost.closed = TRUE, all.inside = TRUE)
    base_share <- tapply(base_w, class, sum) / sum(base_w[!is.na(class)])
    class_mid <- tapply(seq_along(x), class, \(i) weighted_quantile(x[i], base_w[i], 0.5))

    for (v in names(crop_w)) {
      w <- crop_w[[v]]
      q <- wq(w, c(0.25, 0.5, 0.75))
      profiles[[length(profiles) + 1]] <- tibble(
        value = as.integer(v), variable = var,
        q25 = q[1], median = q[2], q75 = q[3],
        base_q25 = base_q[1], base_median = base_q[2], base_q75 = base_q[3],
        shift = baseline_percentile(x, base_w, q[2]) - 0.5,
        weight = sum(w[!is.na(x)])
      )
      crop_share <- tapply(w, class, sum) / sum(w[!is.na(class)])
      deciles[[length(deciles) + 1]] <- tibble(
        value = as.integer(v), variable = var,
        class = as.integer(names(base_share)),
        position = as.numeric(class_mid[names(base_share)]),
        ratio = as.numeric(crop_share[names(base_share)] / base_share)
      )
    }
  }

  # categorical variables: selection ratio per class with >= 0.5 % of the
  # arable land
  categorical <- variables |> filter(type == "categorical", name %in% names(table))
  categories <- map(categorical$name, \(var) {
    x <- table[[var]]
    x_base <- tapply(base_w, x, sum) / sum(base_w[!is.na(x)])
    map(names(crop_w), \(v) {
      w <- crop_w[[v]]
      share <- tapply(w, x, sum) / sum(w[!is.na(x)])
      tibble(
        value = as.integer(v), variable = var, class = names(x_base),
        base_share = as.numeric(x_base),
        ratio = as.numeric(share[names(x_base)] / x_base)
      )
    }) |>
      list_rbind()
  }) |>
    list_rbind() |>
    filter(base_share >= 0.005)

  dir.create("results", showWarnings = FALSE)
  paths <- c(
    "results/site_profiles.parquet", "results/site_deciles.parquet",
    "results/site_categories.parquet"
  )
  arrow::write_parquet(list_rbind(profiles), paths[1])
  arrow::write_parquet(list_rbind(deciles), paths[2])
  arrow::write_parquet(categories, paths[3])
  paths
}
