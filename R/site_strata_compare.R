# Comparisons of the strata (R/site_strata.R): between the scenarios, and with
# the soil-climate regions (Boden-Klima-Raeume) of the JKI (Rossberg et al.
# 2007), whose map is on the fileshare (bkr_path, region names in bkr_field).
#
# - agreement of two partitions of the hexagons: adjusted Rand index (ARI;
#   0 = as by chance, 1 = identical) and Cramer's V of their cross-table
# - shape matching: for each stratum the region (or stratum of the other
#   scenario) with the largest overlap, as Jaccard index of their arable
#   area (overlap / union; 1 = same shape)
#
# Plots: plots/site_strata_scenarios.png, plots/site_strata_bkr_<scenario>.png

# Tableau 10 (extended to 12): clearly distinct colours for the strata
strata_colours <- function(k) {
  tableau <- c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC948", "#B07AA1",
               "#FF9DA7", "#9C755F", "#BAB0AC", "#2F4B7C", "#8CD17D")
  if (k <= 12) tableau[seq_len(k)] else scico::scico(k, palette = "batlow", categorical = TRUE)
}

# adjusted Rand index of two partitions
adjusted_rand <- function(a, b) {
  tab <- table(a, b)
  pairs <- \(x) sum(x * (x - 1) / 2)
  n_pairs <- sum(tab) * (sum(tab) - 1) / 2
  rows <- pairs(rowSums(tab))
  cols <- pairs(colSums(tab))
  expected <- rows * cols / n_pairs
  (pairs(tab) - expected) / ((rows + cols) / 2 - expected)
}

# per class of a the class of b with the largest Jaccard index of their
# weights w (e.g. the arable weight of the hexagons)
best_jaccard <- function(a, b, w) {
  overlap <- tapply(w, list(a, b), sum)
  overlap[is.na(overlap)] <- 0
  size_a <- rowSums(overlap)
  size_b <- colSums(overlap)
  jaccard <- overlap / (outer(size_a, size_b, `+`) - overlap)
  best <- apply(jaccard, 1, which.max)
  tibble(class = rownames(jaccard), match = colnames(jaccard)[best],
         jaccard = jaccard[cbind(seq_along(best), best)],
         share = (overlap / size_a)[cbind(seq_along(best), best)])
}

# the hexagons of each scenario (paths of target site_strata)
strata_hexagons <- function(site_strata, scenarios) {
  map(scenarios$name, \(name) {
    path <- site_strata[str_detect(site_strata, str_c("/", name, "/strata_hexagons\\.parquet$"))]
    arrow::read_parquet(path) |> mutate(scenario = name)
  }) |>
    list_rbind()
}

compare_strata_scenarios <- function(site_strata, scenarios, definitions, states) {
  use_context(definitions, states = states)
  start_plot_log()
  hexagons <- strata_hexagons(site_strata, scenarios)
  base_name <- scenarios$name[1]
  base <- hexagons |> filter(scenario == base_name)

  plots <- map(scenarios$name[-1], \(name) {
    other <- hexagons |> filter(scenario == name)
    d <- inner_join(base |> select(hex, base_stratum = stratum, base),
                    other |> select(hex, stratum), by = "hex")
    ari <- adjusted_rand(d$base_stratum, d$stratum)
    # each stratum of the scenario matched to the base stratum it overlaps
    # most; a hexagon changes if its match differs from its base stratum
    match <- best_jaccard(d$stratum, d$base_stratum, d$base)
    d <- d |> mutate(changed = match$match[match(stratum, match$class)] != base_stratum)
    k <- max(base$stratum)

    cross <- d |>
      summarise(area = sum(base), .by = c(base_stratum, stratum)) |>
      mutate(share = area / sum(area), .by = base_stratum)
    plot_cross <- cross |>
      ggplot(aes(factor(stratum), factor(base_stratum, levels = rev(seq_len(k))), fill = share)) +
      geom_tile(colour = "white") +
      geom_text(aes(label = if_else(share >= 0.1, scales::label_percent(accuracy = 1)(share), "")),
                size = 3, colour = "white") +
      scale_fill_gradientn(colours = scico::scico(256, palette = "lapaz", direction = -1),
                           limits = c(0, 1), labels = scales::label_percent(),
                           name = "Share of the\nbase stratum") +
      labs(x = str_glue("Stratum ({name})"), y = str_glue("Stratum ({base_name})"),
           title = "Where the area of each stratum goes") +
      theme_charts() +
      theme(panel.grid = element_blank())

    hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2) |> inner_join(d, by = "hex")
    plot_map <- hex_sf |>
      ggplot() +
      geom_sf(aes(fill = factor(base_stratum), alpha = changed), colour = NA) +
      geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.15) +
      scale_fill_manual(values = strata_colours(k), name = str_glue("Stratum ({base_name})")) +
      scale_alpha_manual(values = c(`FALSE` = 0.15, `TRUE` = 1), guide = "none") +
      coord_sf(datum = NA) +
      labs(title = "Hexagons in another stratum (strong colour)") +
      theme_maps() +
      theme(legend.position = "bottom")

    (plot_map | plot_cross) +
      plot_annotation(
        title = str_glue("How the strata change: {base_name} vs {name}"),
        subtitle = str_glue(
          "Adjusted Rand index {round(ari, 2)} (0 = as by chance, 1 = identical); ",
          "{scales::label_percent(accuracy = 1)(weighted.mean(d$changed, d$base))} of the arable ",
          "land is in a stratum that best matches another base stratum. Strata matched by the ",
          "largest overlap (Jaccard index)."
        ),
        theme = theme_charts()
      )
  })
  walk2(plots, scenarios$name[-1], \(p, name) {
    save_plot(str_glue("plots/site_strata_scenarios_{name}.png"), p, width = 18, height = 10,
              dpi = 300, bg = "white")
  })
  logged_plots()
}

# the soil-climate regions on the fileshare (target bkr_file)
bkr_file <- function(definitions) {
  path <- file.path(definitions$fileshare_root, definitions$bkr_path)
  if (!file.exists(path)) {
    stop("Soil-climate regions (Boden-Klima-Raeume) not on the fileshare: ", path,
         ". Set bkr_path in definitions.yml.")
  }
  path
}

compare_strata_bkr <- function(site_strata, scenarios, bkr, definitions, states) {
  use_context(definitions, states = states)
  start_plot_log()
  regions <- st_read(bkr, quiet = TRUE)
  if (!definitions$bkr_field %in% names(regions)) {
    stop("Field ", definitions$bkr_field, " not in ", bkr, "; fields: ",
         str_flatten_comma(setdiff(names(regions), attr(regions, "sf_column"))))
  }
  regions <- regions |>
    select(region = all_of(definitions$bkr_field)) |>
    mutate(region = as.character(region)) |>
    st_transform(st_crs(states)) |>
    st_make_valid() |>
    group_by(region) |>
    summarise()
  # the region of each hexagon: the one its centre lies in
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2)
  centres <- st_centroid(st_set_agr(hex_sf, "constant"))
  hex_region <- st_join(centres, regions, join = st_intersects) |>
    st_drop_geometry() |>
    distinct(hex, .keep_all = TRUE)
  region_lines <- st_cast(st_boundary(regions), "MULTILINESTRING")
  hexagons <- strata_hexagons(site_strata, scenarios)

  stats <- map(scenarios$name, \(name) {
    d <- hexagons |>
      filter(scenario == name) |>
      inner_join(hex_region, by = "hex") |>
      filter(!is.na(region))
    k <- max(d$stratum)
    ari <- adjusted_rand(d$stratum, d$region)
    v <- cramers_v(d$stratum, d$region)
    match <- best_jaccard(d$stratum, d$region, d$base) |>
      mutate(stratum = as.integer(class))
    n_regions <- n_distinct(d$region)

    plot_map <- hex_sf |>
      inner_join(d, by = "hex") |>
      ggplot() +
      geom_sf(aes(fill = factor(stratum)), colour = NA) +
      geom_sf(data = region_lines, colour = "grey10", linewidth = 0.3) +
      scale_fill_manual(values = strata_colours(k), name = "Stratum") +
      coord_sf(datum = NA) +
      labs(title = "Strata (colours) and soil-climate regions (lines)") +
      theme_maps() +
      theme(legend.position = "bottom")
    plot_match <- match |>
      mutate(label = str_c(stratum, " \u2192 ", str_trunc(match, 30))) |>
      ggplot(aes(jaccard, fct_rev(factor(label, levels = label[order(stratum)])))) +
      geom_col(aes(fill = factor(stratum)), show.legend = FALSE) +
      geom_text(aes(label = scales::label_percent(accuracy = 1)(share)), hjust = -0.1, size = 3) +
      scale_fill_manual(values = strata_colours(k)) +
      scale_x_continuous(limits = c(0, 1), expand = expansion(c(0, 0.05))) +
      labs(x = "Jaccard index with the best-matching region (label: share of the stratum in it)",
           y = NULL, title = "Best-matching soil-climate region per stratum") +
      theme_charts()

    plot <- (plot_map | plot_match) +
      plot_layout(widths = c(1.2, 1)) +
      plot_annotation(
        title = str_glue("Strata ({name}) and the soil-climate regions of the JKI"),
        subtitle = str_glue(
          "{k} strata vs {n_regions} soil-climate regions (Boden-Klima-R\u00E4ume, Ro\u00DFberg et ",
          "al. 2007), per hexagon of {definitions$site_strata_hex_km2} km\u00B2 (region of its ",
          "centre). Adjusted Rand index {round(ari, 2)} (0 = as by chance, 1 = identical), ",
          "Cramer's V {round(v, 2)}. Jaccard index: overlap / union of the arable area of a ",
          "stratum and a region (1 = same shape). As the regions are more numerous, a stratum ",
          "typically combines several regions."
        ),
        caption = "Soil-climate regions: JKI (Ro\u00DFberg, Michel, Graf, Neukampf 2007).",
        theme = theme_charts()
      )
    save_plot(str_glue("plots/site_strata_bkr_{name}.png"), plot, width = 20, height = 12,
              dpi = 300, bg = "white")
    tibble(scenario = name, ari = ari, cramers_v = v)
  }) |>
    list_rbind()
  message("Strata vs soil-climate regions:\n",
          str_flatten(str_c("  ", stats$scenario, ": ARI ", round(stats$ari, 2),
                            ", Cramer's V ", round(stats$cramers_v, 2)), "\n"))
  logged_plots()
}
