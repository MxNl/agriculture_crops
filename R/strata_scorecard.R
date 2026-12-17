# Scorecard of the strata scenarios (target strata_scorecard_plots): every scenario
# measured with the same yardsticks, so they can be compared although each
# clusters different features (its own silhouette is not comparable):
#
# - site: how much of the differences between the hexagons in the site
#   properties the strata capture (per property the share of its variance
#   between the strata, weighted by arable land; mean over the model
#   predictors, each counting equally)
# - crops: the same for the crop shares (the modelled crops, each counting
#   equally; square root of the share, as in the strata)
# - pesticides (with the PAPA data): the same for the pesticide load of the
#   hexagons (kg/ha, all groups)
# - stability: mean Jaccard index of the strata in the bootstrap (Hennig
#   2007; R/site_strata.R)
# - connectedness: the share of neighbouring hexagons in the same stratum
#   (a field site stands for a contiguous region rather than scattered
#   patches)
#
# More strata capture more of the variance by themselves, so every scenario
# is set against baselines with the same k (ADR 30): a geographic partition
# (k-means on the coordinates of the hexagon centres: compact regions that
# know nothing of the data) and random partitions (mean of
# site_strata_scorecard_random draws: what any k strata capture by chance). The existing
# regionalisations (soil-climate and CEPI regions, where compared) and the
# site regions of this project (k-means of the sample points on their site
# properties, R/site_overview.R; each hexagon in the region of most of its
# arable land) are scored as further rows, with the same baselines at their
# number of regions. A share c captured means a stratified site selection about
# 1 / (1 - c) times as efficient as sites chosen at random.
#
# - results/strata/strata_scorecard.csv: scenario (or regionalisation), k,
#   measure, value, geographic and random (the baselines at the same k)
# - plots/09_strata/strata-scorecard.png: the rows sorted by the gain over
#   the geographic baseline, summed over site properties and crop mix
#   (rule 1 of ADR 30), each captured share with its gain in brackets, the
#   scenario of the site selection marked

# the share of the variance of each column of v between the groups g,
# weighted by w
between_share <- function(v, g, w) {
  map_dbl(v, \(x) {
    m <- weighted.mean(x, w)
    group_mean <- tapply(x * w, g, sum) / tapply(w, g, sum)
    sum(tapply(w, g, sum) * (group_mean - m)^2) / sum(w * (x - m)^2)
  })
}

# share of the pairs of neighbouring hexagons in the same stratum
strata_connectedness <- function(hex, stratum, hex_sf) {
  hex_sf <- hex_sf[hex_sf$hex %in% hex, ]
  neighbours <- st_touches(hex_sf)
  pairs <- tibble(a = rep(hex_sf$hex, lengths(neighbours)), b = hex_sf$hex[unlist(neighbours)]) |>
    filter(a < b)
  s <- set_names(stratum, hex)
  mean(s[as.character(pairs$a)] == s[as.character(pairs$b)])
}

# the yardsticks of the scorecard for the arable points of a site table
# (also R/site_selection.R): the model predictors as normal scores of their
# ranks (as in the strata) and the shares of the modelled crops; per hexagon
# (of hex_km2, only those in keep) the mean scores and the square root of
# the crop shares, as in the strata. Returns the predictors, crops, the
# arable points (arable, base, hex), the points (hex, base, scores, crop
# weights) and the hexagons
strata_yardsticks <- function(table, model_data, states, hex_km2, keep) {
  weights <- site_weights(table)
  arable <- weights$base > 0
  base <- weights$base[arable]
  predictors <- unique(arrow::read_parquet(model_data[2])$representative)
  crops <- str_remove(names(arrow::open_dataset(model_data[1]))[
    str_starts(names(arrow::open_dataset(model_data[1])), "crop_")
  ], "crop_")
  hex <- point_hexagons(table[arable, ], states, hex_km2)
  scores <- map(set_names(predictors), \(n) {
    x <- table[[n]][arable]
    replace_na(qnorm((rank(x, na.last = "keep") - 0.5) / sum(!is.na(x))), 0)
  })
  crop_cols <- map(set_names(crops, str_c("crop_", crops)), \(v) weights$crops[[v]][arable])
  points <- bind_cols(tibble(hex = hex, base = base), as_tibble(scores), as_tibble(crop_cols))
  hexagons <- points |>
    filter(hex %in% keep) |>
    summarise(across(all_of(predictors), \(x) weighted.mean(x, base)),
              across(starts_with("crop_"), \(x) sqrt(sum(x) / sum(base))),
              base = sum(base), .by = hex)
  list(predictors = predictors, crops = crops, arable = arable, base = base, hex = hex,
       points = points, hexagons = hexagons)
}

strata_scorecard <- function(site_table, model_data, site_strata, scenarios, definitions,
                             legend_file, states, region_files = NULL,
                             site_regions = character(0)) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  scenarios <- scenarios_k(scenarios, site_strata)
  hexagons <- strata_hexagons(site_strata, scenarios)

  # the yardsticks per hexagon: site properties (normal scores of the ranks,
  # as in the strata), crop shares (square root), pesticide load
  table <- arrow::read_parquet(site_table)
  ys <- strata_yardsticks(table, model_data, states, definitions$site_strata_hex_km2,
                          hexagons$hex)
  predictors <- ys$predictors
  crops <- ys$crops
  arable <- ys$arable
  base <- ys$base
  hex <- ys$hex
  yardsticks <- ys$hexagons
  load_cols <- names(hexagons)[str_starts(names(hexagons), "load_")]
  if (length(load_cols) > 0) {
    load <- hexagons |>
      filter(!is.na(.data[[load_cols[1]]])) |>
      distinct(hex, .keep_all = TRUE) |>
      transmute(hex, pesticide_load = rowSums(pick(all_of(load_cols))))
    yardsticks <- left_join(yardsticks, load, by = "hex")
  }
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2)

  centres <- st_coordinates(st_centroid(st_geometry(hex_sf)))
  rownames(centres) <- hex_sf$hex

  # the yardsticks of one partition of the hexagons h (columns hex,
  # stratum, base and the yardsticks)
  measure <- \(h, stratum) c(
    site = mean(between_share(h[predictors], stratum, h$base)),
    crops = mean(between_share(h[str_c("crop_", crops)], stratum, h$base)),
    # mean() drops the name, which c() would otherwise prefix to it
    pesticides = if ("pesticide_load" %in% names(h)) {
      mean(between_share(h["pesticide_load"], stratum, h$base))
    } else NA_real_,
    connectedness = strata_connectedness(h$hex, stratum, hex_sf)
  )
  # a partition with its baselines at the same k
  score <- \(name, h, stratum, stability = NA_real_, k = n_distinct(stratum)) {
    set.seed(definitions$site_sample_seed)
    geographic <- kmeans(centres[as.character(h$hex), ], k, nstart = 20, iter.max = 100)$cluster
    random <- map(seq_len(definitions$site_strata_scorecard_random %||% 20),
                  \(i) measure(h, sample(rep_len(seq_len(k), nrow(h))))) |>
      do.call(what = rbind) |>
      colMeans()
    tibble(scenario = name, k = k,
           measure = c(names(measure(h, stratum)), "stability"),
           value = c(measure(h, stratum), stability),
           geographic = c(measure(h, geographic), NA_real_),
           random = c(random, NA_real_))
  }

  scores <- map(seq_len(nrow(scenarios)), \(i) {
    name <- scenarios$name[i]
    paths <- site_strata[str_detect(site_strata, str_c("/", name, "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    h <- hexagons |>
      filter(scenario == name) |>
      inner_join(yardsticks |> select(-base), by = "hex")
    score(name, h, h$stratum, mean(arrow::read_parquet(path("stability"))$jaccard))
  })
  # the existing regionalisations, on the hexagons of the first scenario
  h_all <- hexagons |>
    filter(scenario == scenarios$name[1]) |>
    inner_join(yardsticks |> select(-base), by = "hex")
  regions <- imap(region_files %||% character(0), \(path, kind) {
    hex_region <- read_regions(path, kind, definitions, states)$hex_region
    h <- h_all |> inner_join(hex_region, by = "hex") |> filter(!is.na(region))
    score(reference_regions(kind)$name, h, match(h$region, unique(h$region)))
  })
  # the site regions (one row per k of site_regions_k): each hexagon in the
  # region of most of its arable land
  site_region_rows <- map(site_regions[str_detect(site_regions, "site_regions_k[0-9]+[.]parquet$")],
                          \(path) {
    points <- arrow::read_parquet(path)
    hex_region <- tibble(hex = hex, base = base,
                         region = points$region[match(table$point[arable], points$point)]) |>
      filter(!is.na(hex), !is.na(region)) |>
      summarise(base = sum(base), .by = c(hex, region)) |>
      slice_max(base, n = 1, by = hex, with_ties = FALSE)
    h <- h_all |> inner_join(hex_region |> select(hex, region), by = "hex")
    # k of the file (a small region may win no hexagon of its own)
    k <- as.integer(str_extract(path, "(?<=_k)[0-9]+(?=[.]parquet$)"))
    if (n_distinct(h$region) < k) {
      message("Site regions k = ", k, ": ", n_distinct(h$region), " regions with hexagons")
    }
    score("site regions", h, h$region, k = k)
  })
  scores <- c(scores, regions, site_region_rows) |>
    list_rbind() |>
    filter(!is.na(value))

  dir.create("results/strata", showWarnings = FALSE, recursive = TRUE)
  path_csv <- "results/strata/strata_scorecard.csv"
  write_csv(scores |> mutate(across(c(value, geographic, random), \(x) round(x, 3))), path_csv)

  measure_labels <- c(
    site = "Site properties\ncaptured",
    crops = "Crop mix\ncaptured",
    pesticides = "Pesticide load\ncaptured",
    stability = "Stability\n(bootstrap)",
    connectedness = "Connectedness\n(neighbours alike)"
  )
  region_names <- c(map_chr(names(regions), \(kind) reference_regions(kind)$name),
                    if (length(site_region_rows) > 0) "site regions")
  # rows sorted by the gain over the geographic baseline with the same k,
  # summed over site properties and crop mix (the yardsticks of rule 1 of ADR
  # 30, which every row has; the pesticide load is missing without the PAPA
  # data and the target of one scenario; connectedness is a trade-off for
  # rule 2, not a ranking: compact regions are connected by construction, so every row loses about
  # the same there): the gain, not the value, as more strata capture more by
  # themselves; the best at the top. The scenario of the site selection is
  # marked
  signed <- scales::label_number(accuracy = 0.01, style_positive = "plus",
                                 style_negative = "minus")
  chosen_name <- definitions$site_selection_scenario %||% NA_character_
  ranking <- scores |>
    filter(measure %in% c("site", "crops")) |>
    summarise(gain = sum(value - geographic), .by = c(scenario, k)) |>
    arrange(desc(gain)) |>
    mutate(label = str_c(scenario, " (k = ", k, ", gain ", signed(gain), ")",
                         if_else(scenario %in% chosen_name, " \u25C0 chosen", "")))
  plot_data <- scores |>
    left_join(ranking |> select(scenario, k, label), by = c("scenario", "k")) |>
    mutate(
      label = factor(label, levels = rev(ranking$label)),
      captured = measure %in% c("site", "crops", "pesticides"),
      measure = factor(measure, levels = names(measure_labels), labels = measure_labels),
      # the best scenario per measure (not the regionalisations)
      fill = case_when(scenario %in% region_names ~ "region",
                       value == max(value[!scenario %in% region_names]) ~ "best",
                       .default = "other"),
      .by = measure
    )
  baselines <- plot_data |>
    pivot_longer(c(geographic, random), names_to = "baseline", values_to = "x") |>
    filter(!is.na(x)) |>
    mutate(baseline = factor(baseline, levels = c("geographic", "random"), labels = c(
      "Geographic: k compact regions (k-means on the coordinates)",
      "Random: k strata drawn at random"
    )))
  plot <- plot_data |>
    ggplot(aes(value, label)) +
    geom_col(aes(fill = fill), width = 0.65, show.legend = FALSE) +
    geom_point(aes(x, shape = baseline), data = baselines, size = 3.2, stroke = 0.9,
               colour = "grey10") +
    # the value right of the bar and of the baseline marks, so no mark crosses it
    # and the gain over the geographic mark for the captured shares
    geom_text(aes(x = pmax(value, geographic, random, na.rm = TRUE) + 0.025,
                  label = str_c(scales::label_number(accuracy = 0.01)(value),
                                if_else(captured & !is.na(geographic),
                                        str_c(" (", signed(value - geographic), ")"), ""))),
              hjust = 0, size = 3.2, family = plot_font, colour = "grey20") +
    scale_fill_manual(values = c(other = "grey70", best = definitions$specialty_colour,
                                 region = "grey45")) +
    scale_shape_manual(values = c(124, 1), name = "Baselines with the same k") +
    scale_x_continuous(limits = c(-0.03, 1.35), breaks = c(0, 0.5, 1), expand = expansion(0)) +
    facet_wrap(~measure, nrow = 1) +
    labs(
      x = NULL, y = NULL,
      title = "Which scenario stratifies best? The same yardsticks for every scenario, against baselines",
      subtitle = str_c(
        "Captured: the share of the differences between the hexagons (variance) that lies ",
        "between the strata, for the site properties (the model predictors, each counting ",
        "equally), the crop mix (the modelled crops, each equally)",
        if (length(load_cols) > 0) {
          " and the pesticide load (the scenario pesticides clusters on it, so it leads there by design)"
        } else "",
        "; a share c makes a stratified site selection about 1 / (1 \u2212 c) times as efficient ",
        "as sites chosen at random (0.4: 1.7). Stability: mean Jaccard index of the strata in ",
        definitions$site_strata_bootstrap, " bootstrap reclusterings (> 0.75 stable, < 0.5 ",
        "dissolved). Connectedness: the share of neighbouring hexagons in the same stratum. ",
        "In brackets: the gain over the geographic mark. Sorted by the gain summed over site ",
        "properties and crop mix (rule 1 of ADR 30; the gain, as more strata capture more by ",
        "themselves; connectedness is a trade-off, not a ranking: compact regions are connected by ",
        "construction). Gains a few hundredths apart do not rank the scenarios: among those ",
        "close at the top the scenario of the site selection (\u25C0 chosen) was chosen by ",
        "rule 2, doing well on all yardsticks, with its trade-off stated. Highlighted: the best ",
        "scenario per yardstick",
        if (length(region_names) > 0) {
          str_c("; dark grey: regionalisations (",
                str_flatten_comma(c(
                  if (length(site_region_rows) > 0) {
                    "site regions: k-means of the sample points on their site properties"
                  },
                  map_chr(names(regions), \(kind) reference_regions(kind)$name)
                )), ")")
        } else "",
        ". Marks: the same yardstick for a partition with the same k that knows nothing of the ",
        "data; a scenario well above the geographic mark gains from the data, more strata (k) ",
        "capture more by themselves."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT",
        if (length(load_cols) > 0) ", JKI PAPA" else "",
        if (length(regions) > 0) ", JKI (regionalisations)" else "", "."
      )
    ) +
    theme_charts() +
    theme(panel.grid.major.y = element_blank(), legend.position = "bottom")
  save_plot("plots/09_strata/strata-scorecard.png", plot, width = 16,
            height = 3.8 + 0.6 * n_distinct(plot_data$label), dpi = 300, bg = "white")
  c(path_csv, logged_plots())
}
