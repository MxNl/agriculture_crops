# Names and colours of the strata, shared by the strata plots
# (R/site_strata.R) and the export for the interactive map of the Quarto
# report (target strata_map_export), so the two cannot diverge.
#
# - results/strata/strata_hexagons.gpkg: every hexagon of any scenario
#   (hex, polygon in EPSG:4326)
# - results/strata/strata_map.csv: scenario x hexagon: stratum, name,
#   colour, medoid, stability (of the stratum), hex_stability (of the
#   hexagon: share of the bootstrap resamples it stayed in its stratum;
#   R/site_strata.R), the three largest crop shares, the
#   pesticide load of the stratum (kg/ha and year; empty without PAPA),
#   consensus_core (base scenario of the sensitivity, ADR 30; else empty)
# - results/strata/strata_scenarios.csv: per scenario a button label and
#   its settings (k, crop_weight, pesticide_weight, first_year, last_year),
#   whether the data support its k (k_supported: a local peak of the
#   silhouette; the peaks in silhouette_peaks) and the mean stability of its
#   strata

# colours mixed with another colour: share 0 = colour, 1 = other
mix_colours <- function(colour, other, share) {
  a <- grDevices::col2rgb(colour) / 255
  b <- grDevices::col2rgb(other)[, rep(1, length(colour)), drop = FALSE] / 255
  share <- rep_len(share, length(colour))
  m <- a * rep(1 - share, each = 3) + b * rep(share, each = 3)
  grDevices::rgb(m[1, ], m[2, ], m[3, ])
}

# colours of the strata of one scenario, in the order of the strata
# (palette: scenario_colours())
strata_palette <- function(palette, name) {
  palette |> filter(scenario == !!name) |> arrange(stratum) |> pull(colour)
}

# legend of a map of strata or regions as a plot of its own, with a fixed
# number of rows (slots), so the map has the same size and position whatever
# the number of strata (maps of different scenarios compared side by side)
fixed_legend <- function(colours, labels, slots = 12, text_size = 10.5) {
  n <- length(labels)
  tibble(row = seq_len(n), colour = colours[seq_len(n)], label = labels) |>
    ggplot(aes(y = row)) +
    geom_tile(aes(x = 0, fill = colour), width = 0.022, height = 0.75) +
    geom_text(aes(x = 0.025, label = label), hjust = 0, size = text_size / .pt,
              family = plot_font) +
    scale_fill_identity() +
    scale_x_continuous(limits = c(-0.02, 1), expand = expansion(0)) +
    scale_y_reverse(limits = c(max(slots, n) + 0.5, 0.5), expand = expansion(0)) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

# names of the strata of one scenario (paths of its site_strata branch):
# the two site properties farthest from the average (weighted by their
# importance), the crop most over-represented and, with a pesticide load,
# the pesticide group farthest from the national load; label = name with the
# share of the arable land and the stability, as in the legend of the plots
# (needs the legend of use_context())
strata_names <- function(paths, variables) {
  path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
  hexagons <- arrow::read_parquet(path("hexagons"))
  profiles <- arrow::read_parquet(path("profiles")) |>
    left_join(variables |> select(variable = name, short), by = "variable")
  strata_crops <- arrow::read_parquet(path("crops"))
  stability <- arrow::read_parquet(path("stability"))

  names_site <- profiles |>
    slice_max(abs(score) * weight, n = 2, by = stratum, with_ties = FALSE) |>
    arrange(stratum, desc(abs(score) * weight)) |>
    summarise(site = str_flatten(str_c(short, if_else(score > 0, " \u2191", " \u2193")), " \u00B7 "),
              .by = stratum)
  names_crop <- strata_crops |>
    slice_max(ratio, n = 1, by = stratum, with_ties = FALSE) |>
    left_join(legend |> select(value, class), by = "value") |>
    select(stratum, crop = class)
  # with a pesticide load in the features: the group farthest from the
  # national load (ratio), e.g. "fungicides \u2191"
  features <- path("features")
  pesticides <- path("pesticides")
  names_pesticide <- if (length(features) == 1 && length(pesticides) == 1 &&
                         any(str_starts(names(arrow::open_dataset(features)), "pesticide:"))) {
    arrow::read_parquet(pesticides) |>
      slice_max(abs(log(ratio)), n = 1, by = stratum, with_ties = FALSE) |>
      transmute(stratum, pesticide = str_c(str_replace(group, "_", " "),
                                           if_else(ratio > 1, " \u2191", " \u2193")))
  } else {
    tibble(stratum = integer(), pesticide = character())
  }
  # sandy and loamy apart: the class of the stratum, and its purity (the share
  # of its arable points in that class)
  if (!"texture" %in% names(hexagons)) hexagons$texture <- NA_character_
  if (!"sandy_share" %in% names(hexagons)) hexagons$sandy_share <- NA_real_
  hexagons |>
    summarise(
      purity = sum(base * if_else(texture == "sandy", sandy_share, 1 - sandy_share),
                   na.rm = TRUE) / sum(base),
      texture = first(texture),
      base = sum(base), .by = stratum
    ) |>
    mutate(share = base / sum(base)) |>
    left_join(names_site, by = "stratum") |>
    left_join(names_crop, by = "stratum") |>
    left_join(names_pesticide, by = "stratum") |>
    left_join(stability, by = "stratum") |>
    arrange(stratum) |>
    mutate(
      name = str_c(if_else(is.na(texture), "", str_c(str_to_sentence(texture), " \u00B7 ")),
                   site, " \u00B7 ", crop,
                   if_else(is.na(pesticide), "", str_c(" \u00B7 ", pesticide))),
      label = str_c(stratum, ": ", name, " (", scales::label_percent(accuracy = 1)(share),
                    "; stability ", scales::label_number(accuracy = 0.01)(jaccard),
                    if_else(is.na(texture), "",
                            str_c("; purity ", scales::label_percent(accuracy = 1)(purity))),
                    ")")
    )
}

# short label of a scenario for a button, e.g. "8 largest crops, 8 strata",
# "plus potatoes and vegetables, 11 strata", "site only, 8 strata",
# "8 largest crops, 8 strata, 2017-2020", "8 largest crops, sandy and loamy
# apart, 3 + 5 strata", "8 largest crops and pesticide load, 8 strata"
scenario_label <- function(scenario, definitions) {
  extra <- str_to_lower(legend$class[match(scenario$extra_crops[[1]], legend$value)])
  crops <- if (scenario$crop_weight == 0 && isTRUE(scenario$equal_predictors)) {
    "site only, properties weighted equally"
  } else if (scenario$crop_weight == 0) {
    "site only"
  } else if ((scenario$pesticide_weight %||% 0) > 0) {
    str_c(definitions$site_map_crops, " largest crops and pesticide load")
  } else if (length(extra) > 0) {
    str_c("plus ", str_flatten_comma(extra, " and "))
  } else {
    str_c(definitions$site_map_crops, " largest crops")
  }
  years <- scenario$years[[1]]
  period <- if (!identical(as.integer(years), as.integer(range(definitions$years)))) {
    str_c(", ", str_flatten(years, "\u2013"))
  }
  strata <- if (!is.na(scenario$k_sandy %||% NA)) {
    str_c("sandy and loamy apart, ", scenario$k_sandy, " + ", scenario$k_loamy, " strata")
  } else {
    str_c(scenario$k, " strata")
  }
  str_c(crops, ", ", strata, period)
}

export_strata_map <- function(site_strata, scenarios, variables, definitions, legend_file,
                              states, strata_sensitivity = character(0)) {
  use_context(definitions, legend_file, states)
  palette <- scenario_colours(site_strata, scenarios)

  map_rows <- map(seq_len(nrow(scenarios)), \(i) {
    name <- scenarios$name[i]
    paths <- site_strata[str_detect(site_strata, str_c("/", name, "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    colours <- strata_palette(palette, name)
    medoids <- arrow::read_parquet(path("medoids"))
    # the three largest crop shares of each stratum
    crops <- arrow::read_parquet(path("crops")) |>
      left_join(legend |> select(value, class), by = "value") |>
      slice_max(share, n = 3, by = stratum, with_ties = FALSE) |>
      arrange(stratum, desc(share)) |>
      summarise(crops = str_flatten_comma(str_c(
        str_to_lower(class), " ", round(100 * share), " %"
      )), .by = stratum)
    # the pesticide load of each stratum (kg/ha and year, all groups; NA
    # without the PAPA data)
    pesticide <- if (length(path("pesticides")) == 1) {
      arrow::read_parquet(path("pesticides")) |>
        summarise(pesticide_kg_ha = round(sum(load), 2), .by = stratum)
    } else {
      tibble(stratum = integer(), pesticide_kg_ha = double())
    }
    strata <- strata_names(paths, variables) |>
      left_join(crops, by = "stratum") |>
      left_join(pesticide, by = "stratum") |>
      transmute(stratum, name, colour = str_to_upper(colours[stratum]),
                stability = round(jaccard, 2), crops, pesticide_kg_ha)
    arrow::read_parquet(path("hexagons")) |>
      transmute(scenario = name, hex, stratum = as.integer(stratum),
                medoid = hex %in% medoids$hex, hex_stability = round(stability, 2)) |>
      left_join(strata, by = "stratum") |>
      select(scenario, hex, stratum, name, colour, medoid, stability, hex_stability, crops,
             pesticide_kg_ha) |>
      arrange(hex)
  }) |>
    list_rbind()
  # the consensus core of the base scenario of the sensitivity (ADR 30; NA
  # for the other scenarios)
  map_rows$consensus_core <- NA
  if (length(strata_sensitivity) >= 4) {
    base_name <- arrow::read_parquet(strata_sensitivity[1])$base[1]
    core <- arrow::read_parquet(strata_sensitivity[4])
    rows <- map_rows$scenario == base_name
    map_rows$consensus_core[rows] <- core$core[match(map_rows$hex[rows], core$hex)] %in% TRUE
  }

  scenarios <- scenarios_k(scenarios, site_strata)
  scenario_rows <- map(seq_len(nrow(scenarios)), \(i) {
    sc <- scenarios[i, ]
    paths <- site_strata[str_detect(site_strata, str_c("/", sc$name, "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    peaks <- silhouette_peaks(arrow::read_parquet(path("diagnostics")))
    stability <- arrow::read_parquet(path("stability"))
    tibble(scenario = sc$name, label = scenario_label(sc, definitions), k = sc$k,
           crop_weight = sc$crop_weight, pesticide_weight = sc$pesticide_weight,
           first_year = sc$years[[1]][1],
           last_year = sc$years[[1]][2], k_supported = sc$k %in% peaks,
           silhouette_peaks = str_flatten_comma(peaks),
           mean_stability = round(mean(stability$jaccard), 2))
  }) |>
    list_rbind()

  hexagons <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    filter(hex %in% map_rows$hex) |>
    st_transform(4326)

  dir.create("results/strata", showWarnings = FALSE, recursive = TRUE)
  paths <- file.path("results/strata",
                     c("strata_hexagons.gpkg", "strata_map.csv", "strata_scenarios.csv"))
  st_write(hexagons, paths[1], layer = "strata_hexagons", delete_dsn = TRUE, quiet = TRUE)
  write_csv(map_rows, paths[2], na = "")
  write_csv(scenario_rows, paths[3], na = "")
  paths
}
