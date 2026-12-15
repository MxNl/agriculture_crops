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
# More strata capture more of the variance by themselves, so the k of each
# scenario is given with it.
#
# - results/strata/strata_scorecard.csv: scenario, k, measure, value
# - plots/09_strata/strata-scorecard.png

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

strata_scorecard <- function(site_table, model_data, site_strata, scenarios, definitions,
                             legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  scenarios <- scenarios_k(scenarios, site_strata)
  hexagons <- strata_hexagons(site_strata, scenarios)

  # the yardsticks per hexagon: site properties (normal scores of the ranks,
  # as in the strata), crop shares (square root), pesticide load
  table <- arrow::read_parquet(site_table)
  weights <- site_weights(table)
  arable <- weights$base > 0
  base <- weights$base[arable]
  predictors <- unique(arrow::read_parquet(model_data[2])$representative)
  crops <- str_remove(names(arrow::open_dataset(model_data[1]))[
    str_starts(names(arrow::open_dataset(model_data[1])), "crop_")
  ], "crop_")
  hex <- point_hexagons(table[arable, ], states, definitions$site_strata_hex_km2)
  scores <- map(set_names(predictors), \(n) {
    x <- table[[n]][arable]
    replace_na(qnorm((rank(x, na.last = "keep") - 0.5) / sum(!is.na(x))), 0)
  })
  crop_cols <- map(set_names(crops, str_c("crop_", crops)), \(v) weights$crops[[v]][arable])
  yardsticks <- bind_cols(tibble(hex = hex, base = base), as_tibble(scores),
                          as_tibble(crop_cols)) |>
    filter(hex %in% hexagons$hex) |>
    summarise(across(all_of(predictors), \(x) weighted.mean(x, base)),
              across(starts_with("crop_"), \(x) sqrt(sum(x) / sum(base))),
              base = sum(base), .by = hex)
  load_cols <- names(hexagons)[str_starts(names(hexagons), "load_")]
  if (length(load_cols) > 0) {
    load <- hexagons |>
      filter(!is.na(.data[[load_cols[1]]])) |>
      distinct(hex, .keep_all = TRUE) |>
      transmute(hex, pesticide_load = rowSums(pick(all_of(load_cols))))
    yardsticks <- left_join(yardsticks, load, by = "hex")
  }
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2)

  scores <- map(seq_len(nrow(scenarios)), \(i) {
    name <- scenarios$name[i]
    paths <- site_strata[str_detect(site_strata, str_c("/", name, "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    h <- hexagons |>
      filter(scenario == name) |>
      inner_join(yardsticks |> select(-base), by = "hex")
    measures <- c(
      site = mean(between_share(h[predictors], h$stratum, h$base)),
      crops = mean(between_share(h[str_c("crop_", crops)], h$stratum, h$base)),
      pesticides = if ("pesticide_load" %in% names(h)) {
        # mean() drops the name, which c() would otherwise prefix to it
        mean(between_share(h["pesticide_load"], h$stratum, h$base))
      } else NA_real_,
      stability = mean(arrow::read_parquet(path("stability"))$jaccard),
      connectedness = strata_connectedness(h$hex, h$stratum, hex_sf)
    )
    tibble(scenario = name, k = scenarios$k[i], measure = names(measures),
           value = as.numeric(measures))
  }) |>
    list_rbind() |>
    filter(!is.na(value))

  dir.create("results/strata", showWarnings = FALSE, recursive = TRUE)
  path_csv <- "results/strata/strata_scorecard.csv"
  write_csv(scores |> mutate(value = round(value, 3)), path_csv)

  measure_labels <- c(
    site = "Site properties\ncaptured",
    crops = "Crop mix\ncaptured",
    pesticides = "Pesticide load\ncaptured",
    stability = "Stability\n(bootstrap)",
    connectedness = "Connectedness\n(neighbours alike)"
  )
  plot_data <- scores |>
    mutate(
      label = str_c(scenario, " (k = ", k, ")"),
      label = factor(label, levels = rev(unique(label))),
      measure = factor(measure, levels = names(measure_labels), labels = measure_labels),
      # the best scenario per measure
      best = value == max(value), .by = measure
    )
  plot <- plot_data |>
    ggplot(aes(value, label)) +
    geom_col(aes(fill = best), width = 0.65, show.legend = FALSE) +
    geom_text(aes(label = scales::label_number(accuracy = 0.01)(value)), hjust = -0.15, size = 3.2,
              family = plot_font, colour = "grey20") +
    scale_fill_manual(values = c(`FALSE` = "grey70", `TRUE` = definitions$specialty_colour)) +
    scale_x_continuous(limits = c(0, 1.15), breaks = c(0, 0.5, 1), expand = expansion(0)) +
    facet_wrap(~measure, nrow = 1) +
    labs(
      x = NULL, y = NULL,
      title = "Which scenario stratifies best? The same yardsticks for every scenario",
      subtitle = str_c(
        "Captured: the share of the differences between the hexagons (variance) that lies ",
        "between the strata, for the site properties (the model predictors, each counting ",
        "equally), the crop mix (the modelled crops, each equally)",
        if (length(load_cols) > 0) {
          " and the pesticide load (the scenario pesticides clusters on it, so it leads there by design)"
        } else "",
        ". Stability: mean Jaccard index of the strata in ", definitions$site_strata_bootstrap,
        " bootstrap reclusterings (> 0.75 stable, < 0.5 dissolved). Connectedness: the share ",
        "of neighbouring hexagons in the same stratum. Highlighted: the best scenario per ",
        "yardstick. More strata (k) capture more by themselves; a good scenario does well on ",
        "all yardsticks, otherwise the choice is a trade-off."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT",
        if (length(load_cols) > 0) ", JKI PAPA" else "", "."
      )
    ) +
    theme_charts() +
    theme(panel.grid.major.y = element_blank())
  save_plot("plots/09_strata/strata-scorecard.png", plot, width = 16,
            height = 3 + 0.6 * nrow(scenarios), dpi = 300, bg = "white")
  c(path_csv, logged_plots())
}
