# Comparisons of the strata (R/site_strata.R): between the scenarios, and with
# existing regionalisations (reference_regions()): the soil-climate regions
# (Boden-Klima-Raeume) of the JKI (Rossberg et al. 2007; bkr_path, region
# names in bkr_field), and the CEPI regions, soil-climate regions combined
# with the pesticide intensity (cepi_path, cepi_field; on the share, so the
# path is set in definitions.local.yml)
#
# - agreement of two partitions of the hexagons: adjusted Rand index (ARI;
#   0 = as by chance, 1 = identical) and Cramer's V of their cross-table
# - shape matching: for each stratum the region (or stratum of the other
#   scenario) with the largest overlap, as Jaccard index of their arable
#   area (overlap / union; 1 = same shape)
#
# Plots: plots/09_strata/compare-scenarios_<a>_vs_<b>.png (the pairs of
# site_strata_comparisons), plots/09_strata/compare-bkr_<scenario>.png,
# plots/09_strata/compare-cepi_<scenario>.png

# Tableau 10 (extended to 12, its grey replaced by olive, as greyer colours mark
# unstable hexagons): clearly distinct colours for the strata
strata_colours <- function(k) {
  tableau <- c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC948", "#B07AA1",
               "#FF9DA7", "#9C755F", "#B6992D", "#2F4B7C", "#8CD17D")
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

# colours of the strata of all scenarios (scenario, stratum, colour): the
# first scenario has the standard colours; a stratum of another scenario
# gets the colour of the stratum of the first it overlaps most (Jaccard
# index), the further strata matched to the same one (splits) lighter and
# darker shades of it, strata without a counterpart (Jaccard < 0.15) colours
# of their own
scenario_colours <- function(site_strata, scenarios) {
  hexagons <- strata_hexagons(site_strata, scenarios)
  base <- hexagons |> filter(scenario == scenarios$name[1])
  k_base <- max(base$stratum)
  colours <- strata_colours(max(12, k_base))
  others <- map(scenarios$name[-1], \(name) {
    d <- hexagons |>
      filter(scenario == name) |>
      inner_join(base |> select(hex, base_stratum = stratum), by = "hex")
    matched_colours(d$stratum, d$base_stratum, d$base, colours, k_base) |>
      mutate(scenario = name)
  }) |>
    list_rbind()
  first <- tibble(scenario = scenarios$name[1], stratum = seq_len(k_base),
                  colour = colours[seq_len(k_base)])
  # (a single scenario: no others to match)
  if (nrow(others) == 0) return(first)
  bind_rows(first, others |> select(scenario, stratum, colour))
}

# colours of the strata of a partition matched to a base partition (both
# per unit, with weights w): the colour of the base stratum it overlaps most
# (Jaccard index), further strata matched to the same one (splits) lighter
# and darker shades, strata without a counterpart (Jaccard < 0.15) the
# spare colours after the k_base base colours (then batlow colours, so 12
# base strata still leave spares)
matched_colours <- function(stratum, base_stratum, w, colours, k_base) {
  spare <- c(colours[-seq_len(k_base)], scico::scico(12, palette = "batlow", categorical = TRUE))
  shade <- \(colour, i) {
    if (i == 1) return(colour)
    amount <- 25 * ceiling((i - 1) / 2)
    if (i %% 2 == 0) scales::col_lighter(colour, amount) else scales::col_darker(colour, amount)
  }
  best_jaccard(stratum, base_stratum, w) |>
    transmute(stratum = as.integer(class), base_stratum = as.integer(match), jaccard) |>
    arrange(desc(jaccard)) |>
    mutate(rank = row_number(), .by = base_stratum) |>
    mutate(new = jaccard < 0.15, spare_i = cumsum(new)) |>
    mutate(colour = if_else(
      new,
      spare[pmin(pmax(spare_i, 1), length(spare))],
      map2_chr(colours[base_stratum], rank, shade)
    )) |>
    arrange(stratum) |>
    select(stratum, base_stratum, jaccard, colour)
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
  palette <- scenario_colours(site_strata, scenarios)
  # the pairs of site_strata_comparisons (each a pair of scenario names)
  # (pairs with a scenario not run, e.g. without the PAPA data, left out)
  pairs <- map(definitions$site_strata_comparisons, as.character) |>
    keep(\(pair) all(pair %in% scenarios$name))

  plots <- map(pairs, \(pair) {
    base_name <- pair[1]
    name <- pair[2]
    base <- hexagons |> filter(scenario == base_name)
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
      scale_fill_manual(values = palette |> filter(scenario == base_name) |> arrange(stratum) |>
                          pull(colour), name = str_glue("Stratum ({base_name})")) +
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
  walk2(plots, pairs, \(p, pair) {
    save_plot(str_glue("plots/09_strata/compare-scenarios_{pair[1]}_vs_{pair[2]}.png"), p, width = 18,
              height = 10, dpi = 300, bg = "white")
  })
  logged_plots()
}

# the regionalisations the strata are compared with: settings prefix, file
# prefix of the plots, names and source
reference_regions <- function(kind) {
  list(
    bkr = list(
      name = "soil-climate regions",
      long = "soil-climate regions (Boden-Klima-R\u00E4ume, Ro\u00DFberg et al. 2007)",
      caption = "Soil-climate regions: JKI (Ro\u00DFberg, Michel, Graf, Neukampf 2007)."
    ),
    cepi = list(
      name = "CEPI regions",
      long = "CEPI regions (soil-climate regions combined with the pesticide intensity)",
      caption = "CEPI regions: JKI (soil-climate regions and pesticide intensity)."
    )
  )[[kind]]
}

# the map of a regionalisation (targets bkr, cepi): bkr_path relative to
# fileshare_root, cepi_path absolute (on the share of the PAPA data)
regions_file <- function(definitions, kind) {
  path <- definitions[[str_c(kind, "_path")]]
  if (kind == "bkr") path <- file.path(definitions$fileshare_root, path)
  if (is.null(path) || !file.exists(path)) {
    stop("Map of the ", reference_regions(kind)$name, " not found: ", path, ". Set ", kind,
         "_path in definitions.local.yml.")
  }
  path
}

# the regions of a regionalisation (polygons, one per region) and the region
# of each hexagon of site_strata_hex_km2 (the one its centre lies in)
read_regions <- function(regions_path, kind, definitions, states) {
  ref <- reference_regions(kind)
  regions <- st_read(regions_path, quiet = TRUE)
  fields <- setdiff(names(regions), attr(regions, "sf_column"))
  # the field with the region: the setting, or else the first one whose name
  # contains the kind (e.g. "CEPI"), or else the first field
  field <- definitions[[str_c(kind, "_field")]] %||%
    c(fields[str_detect(fields, regex(kind, ignore_case = TRUE))], fields)[1]
  if (!field %in% fields) {
    stop("Field ", field, " not in ", regions_path, "; fields: ", str_flatten_comma(fields))
  }
  message(ref$name, ": field ", field, " (fields: ", str_flatten_comma(fields), ")")
  regions <- regions |>
    select(region = all_of(field)) |>
    filter(!is.na(region)) |>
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
  list(regions = regions, hex_region = hex_region)
}

compare_strata_regions <- function(site_strata, scenarios, regions_path, definitions, states,
                                   kind) {
  use_context(definitions, states = states)
  start_plot_log()
  ref <- reference_regions(kind)
  read <- read_regions(regions_path, kind, definitions, states)
  regions <- read$regions
  hex_region <- read$hex_region
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2)
  region_lines <- st_cast(st_boundary(regions), "MULTILINESTRING")

  # few regions (<= compare_regions_facets_max): one small map per region
  # with the strata of its hexagons, the other hexagons grey; many regions:
  # one map with the region boundaries
  n_all <- nrow(regions)
  facets <- n_all <= (definitions$compare_regions_facets_max %||% 12)
  hexagons <- strata_hexagons(site_strata, scenarios)
  palette <- scenario_colours(site_strata, scenarios)

  stats <- map(scenarios$name, \(name) {
    colours <- palette |> filter(scenario == name) |> arrange(stratum) |> pull(colour)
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

    if (facets) {
      # per region: its share of the arable land and its largest stratum
      region_stats <- d |>
        summarise(base = sum(base), .by = c(region, stratum)) |>
        mutate(region_share = sum(base), .by = region) |>
        mutate(region_share = region_share / sum(base)) |>
        slice_max(base, n = 1, by = region, with_ties = FALSE) |>
        transmute(region, label = str_c(
          str_trunc(region, 25), " (", scales::label_percent(accuracy = 1)(region_share),
          "): largest ", stratum, " (",
          scales::label_percent(accuracy = 1)(base / (region_share * sum(d$base))), ")"
        ))
      labels <- set_names(region_stats$label, region_stats$region)
      map_hex <- hex_sf |> inner_join(d, by = "hex")
      plot_map <- ggplot() +
        geom_sf(data = map_hex |> select(-region), fill = "grey88", colour = NA) +
        geom_sf(aes(fill = factor(stratum)), data = map_hex, colour = NA) +
        geom_sf(data = regions, fill = NA, colour = "grey10", linewidth = 0.25) +
        facet_wrap(~region, labeller = as_labeller(labels),
                   ncol = if (n_regions <= 8) ceiling(n_regions / 2) else 4) +
        scale_fill_manual(values = colours, name = "Stratum") +
        coord_sf(datum = NA) +
        labs(title = str_glue("Strata (colours) in each of the {ref$name} (outlined)")) +
        theme_maps() +
        theme(legend.position = "bottom", strip.text = element_text(size = rel(0.75)))
    } else {
      plot_map <- hex_sf |>
        inner_join(d, by = "hex") |>
        ggplot() +
        geom_sf(aes(fill = factor(stratum)), colour = NA) +
        geom_sf(data = region_lines, colour = "grey10", linewidth = 0.3) +
        scale_fill_manual(values = colours, name = "Stratum") +
        coord_sf(datum = NA) +
        labs(title = str_glue("Strata (colours) and {ref$name} (lines)")) +
        theme_maps() +
        theme(legend.position = "bottom")
    }
    plot_match <- match |>
      mutate(label = str_c(stratum, " \u2192 ", str_trunc(match, 30))) |>
      ggplot(aes(jaccard, fct_rev(factor(label, levels = label[order(stratum)])))) +
      geom_col(aes(fill = factor(stratum)), show.legend = FALSE) +
      geom_text(aes(label = scales::label_percent(accuracy = 1)(share)), hjust = -0.1, size = 3) +
      scale_fill_manual(values = colours) +
      scale_x_continuous(limits = c(0, 1), expand = expansion(c(0, 0.05))) +
      labs(x = "Jaccard index with the best-matching region\n(label: share of the stratum in it)",
           y = NULL, title = "Best-matching region per stratum") +
      theme_charts()

    plot <- (plot_map | plot_match) +
      plot_layout(widths = if (facets) c(2.2, 1) else c(1.2, 1)) +
      plot_annotation(
        title = str_glue("Strata ({name}) and the {ref$name}"),
        subtitle = str_glue(
          "{k} strata vs {n_regions} {ref$long}, per hexagon of ",
          "{definitions$site_strata_hex_km2} km\u00B2 (region of its ",
          "centre). Adjusted Rand index {round(ari, 2)} (0 = as by chance, 1 = identical), ",
          "Cramer's V {round(v, 2)}. Jaccard index: overlap / union of the arable area of a ",
          "stratum and a region (1 = same shape). Where the regions are more numerous, a ",
          "stratum typically combines several regions.",
          if (facets) str_c(
            " Map: one panel per region (its share of the arable land, its largest stratum ",
            "and that stratum's share of the region); grey: the hexagons of the other regions."
          ) else ""
        ),
        caption = ref$caption,
        theme = theme_charts()
      )
    save_plot(str_glue("plots/09_strata/compare-{kind}_{name}.png"), plot, width = 20, height = 12,
              dpi = 300, bg = "white")
    tibble(scenario = name, ari = ari, cramers_v = v)
  }) |>
    list_rbind()
  message("Strata vs ", ref$name, ":\n",
          str_flatten(str_c("  ", stats$scenario, ": ARI ", round(stats$ari, 2),
                            ", Cramer's V ", round(stats$cramers_v, 2)), "\n"))
  logged_plots()
}
