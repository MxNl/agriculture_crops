# Plausibility checks of the results (target result_checks): one row per
# check and crop, scenario or group, with the value, the limit, the status
# (ok, warn) and what a warning means. The limits are in definitions.yml
# (checks). Written to results/checks/result_checks.csv; the warnings are
# also given as messages, so they show in the log of tar_make().
#
# The checks only read results; they stop nothing. A warning is a reason to
# look at the plots and tables named in its note, not necessarily an error.
# PAPA: only the kg/ha per crop and the loads of the strata are checked, as
# in the results.

# one check: rows of scope, value; warn where bad is TRUE
check_rows <- function(check, scope, value, bad, limit, note) {
  tibble(check = check, scope = as.character(scope), value = round(as.numeric(value), 3),
         limit = limit, status = if_else(coalesce(bad, TRUE), "warn", "ok"), note = note)
}

check_results <- function(model_crop, model_data, site_strata, scenarios, pesticide_intensity,
                          sample_check, definitions, legend_file, states,
                          site_selection = character(0)) {
  use_context(definitions, legend_file, states)
  limits <- definitions$checks
  crop_name <- \(v) legend$class[match(v, legend$value)]

  # sample: the crop shares of the sampled points against the maps
  sample <- sample_check |>
    summarise(value = max(abs(difference_pp)), .by = year) |>
    with(check_rows(
      "sample: largest difference of a crop share to the maps (pp)", year, value,
      value > limits$sample_difference_pp, str_c("> ", limits$sample_difference_pp),
      "the sample does not represent the crop shares of that year (site_sample_check)"
    ))

  # models of the crop locations, per crop
  models <- map(model_crop, readRDS)
  performance <- map(models, "performance") |>
    list_rbind()
  # results from before the count of the fits not converged
  if (!"not_converged" %in% names(performance)) performance$not_converged <- 0L
  # the R^2 at the scale of the strata: the out-of-block predictions summed
  # to the hexagons of site_strata_hex_km2, the scale of the strata (the R^2
  # of single points is low by nature, as the crop of a field also depends on
  # the rotation)
  points <- arrow::read_parquet(model_data[1], col_select = c("point", "x", "y"))
  points$hex <- point_hexagons(points, states, definitions$site_strata_hex_km2)
  hex_r2 <- map(models, \(m) m$cv |> mutate(value = m$performance$value)) |>
    list_rbind() |>
    hexagon_r2(points) |>
    select(value, r2_hex = r2_gam)
  performance <- performance |>
    left_join(hex_r2, by = "value") |>
    mutate(crop = crop_name(value))
  models <- with(performance, bind_rows(
    check_rows(str_glue("model: R\u00b2 of the GAM in hexagons of {definitions$site_strata_hex_km2} km\u00b2"),
               crop, r2_hex, r2_hex < limits$model_hex_r2_min, str_c("< ", limits$model_hex_r2_min),
               "the site properties explain little of where the crop grows; its importances still weight the strata by its area, so read its curves and weights with care"),
    check_rows("model: R\u00b2 forest minus GAM", crop, r2_forest - r2_gam,
               r2_forest - r2_gam > limits$model_r2_gap, str_c("> ", limits$model_r2_gap),
               "the forest finds structure the GAM misses (interactions); its curves are incomplete"),
    check_rows("model: dispersion of the GAM", crop, dispersion,
               dispersion > limits$model_dispersion, str_c("> ", limits$model_dispersion),
               "much more variance than binomial; the bands of the curves are wide"),
    check_rows("model: share of the location smooth", crop, location_share,
               location_share > limits$model_location_share,
               str_c("> ", limits$model_location_share),
               "the location explains much beyond the properties (farms, markets, history)"),
    check_rows("model: fits not converged", crop, not_converged, not_converged > 0, "> 0",
               "see the messages of model_crop; the last estimate is kept")
  ))

  # strata, per scenario
  strata <- map(scenarios$name, \(name) {
    paths <- site_strata[str_detect(site_strata, str_c("/", name, "/"))]
    path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
    hexagons <- arrow::read_parquet(path("hexagons"))
    stability <- arrow::read_parquet(path("stability"))
    diagnostics <- arrow::read_parquet(path("diagnostics"))
    crops <- arrow::read_parquet(path("crops"))
    size <- count(hexagons, stratum)
    k <- diagnostics$k[diagnostics$chosen]
    peaks <- silhouette_peaks(diagnostics)
    unstable <- with(hexagons, sum(base[coalesce(stability, 0) < 0.5]) / sum(base))
    crop_sum <- summarise(crops, share = sum(share), .by = stratum)
    bind_rows(
      check_rows("strata: hexagons of the smallest stratum", name, min(size$n),
                 min(size$n) < limits$strata_min_hexagons,
                 str_c("< ", limits$strata_min_hexagons),
                 "a stratum too small to choose a site from; fewer strata (k)?"),
      check_rows("strata: lowest Jaccard index of a stratum", name, min(stability$jaccard),
                 min(stability$jaccard) < limits$strata_jaccard_min,
                 str_c("< ", limits$strata_jaccard_min),
                 "a stratum that dissolves in the bootstrap (Hennig 2007: < 0.5 dissolved)"),
      check_rows("strata: share of the arable land with hexagon stability < 0.5", name,
                 unstable, unstable > limits$strata_unstable_share,
                 str_c("> ", limits$strata_unstable_share),
                 "much of the area at transitions between strata (strata-stability plot)"),
      check_rows("strata: k not at a peak of the silhouette", name, k,
                 !k %in% peaks, "no peak",
                 "no peak up to site_strata_k_max (the highest silhouette taken) or k fixed by the scenario; the strata do not separate better than with one more or fewer"),
      check_rows("strata: largest sum of the crop shares in a stratum", name,
                 max(crop_sum$share), max(crop_sum$share) > 1 + 1e-6, "> 1",
                 "the crop shares of a stratum add up to more than its arable land")
    )
  }) |>
    list_rbind()

  # pesticide intensity (with the PAPA data): kg/ha per crop and group, and
  # the loads of the strata
  pesticides <- if (length(pesticide_intensity) == 1) {
    intensity <- read_csv(pesticide_intensity, show_col_types = FALSE)
    total <- summarise(intensity, kg_ha = sum(kg_ha), .by = crop)
    loads <- map(scenarios$name, \(name) {
      path <- site_strata[str_detect(site_strata, str_c("/", name, "/strata_pesticides"))]
      arrow::read_parquet(path) |> summarise(load = sum(load), .by = stratum) |>
        mutate(scenario = name)
    }) |>
      list_rbind()
    bind_rows(
      with(intensity, check_rows(
        "pesticides: kg/ha of a crop and group", str_c(crop, ", ", group), kg_ha,
        !is.finite(kg_ha) | kg_ha < 0 | kg_ha > limits$pesticide_group_kg_ha,
        str_c("< 0 or > ", limits$pesticide_group_kg_ha),
        "unit or area of the PAPA amounts? (pesticide_intensity.csv)"
      )),
      with(total, check_rows(
        "pesticides: kg/ha of a crop, all groups", crop, kg_ha,
        kg_ha > limits$pesticide_crop_kg_ha, str_c("> ", limits$pesticide_crop_kg_ha),
        "unit or area of the PAPA amounts? (pesticide_intensity.csv)"
      )),
      if (nrow(loads) > 0) with(
        summarise(loads, low = min(load), high = max(load), .by = scenario),
        check_rows("pesticides: highest load of a stratum (kg/ha)", scenario, high,
                   !is.finite(high) | low < 0 | high > limits$pesticide_crop_kg_ha,
                   str_c("< 0 or > ", limits$pesticide_crop_kg_ha),
                   "load of the strata outside the range of the crops")
      )
    )
  } else tibble()

  # the final strata of the site selection (ADR 30, 31; R/site_selection.R)
  consensus <- if (length(site_selection) >= 2) {
    final <- read_selection(site_selection[1], "strata")
    merges <- read_selection(site_selection[2], "merges")
    core_min <- definitions$site_selection$core_min %||% 0.5
    scenario_name <- final$scenario[1]
    scope <- str_c(final$selection_stratum, " (", final$members, ")")
    k <- nrow(final) + nrow(merges)
    bind_rows(
      with(final, check_rows(
        str_glue("selection: share of a final stratum in the consensus core [{scenario_name}]"),
        scope, core_share, core_share < core_min, str_c("< ", core_min),
        "still hinges on the choices of the method after the merges (rule 4; selection-strata plot)"
      )),
      with(final, check_rows(
        str_glue("selection: stability of a final stratum [{scenario_name}]"),
        scope, stability, stability < 0.5, "< 0.5",
        "the stratum dissolves in the bootstrap (rule 3; Hennig 2007)"
      )),
      check_rows(
        "selection: share of the strata merged away", scenario_name, nrow(merges) / k,
        nrow(merges) / k > limits$selection_merged_share,
        str_c("> ", limits$selection_merged_share),
        "many strata hinge on the choices of the method: fewer strata (k) for the scenario? (selection_merges.csv)"
      ),
      if (length(site_selection) >= 6) {
        # the tested values of core_min next to the chosen one, and whether
        # their final strata differ from the chosen
        core_min_rows <- read_selection(site_selection[6], "core_min") |>
          distinct(core_min, k_final, same_as_chosen) |>
          arrange(core_min)
        i <- which(core_min_rows$core_min == core_min)
        neighbours <- core_min_rows[intersect(c(i - 1, i + 1), seq_len(nrow(core_min_rows))), ]
        check_rows(
          str_glue("selection: final strata at the neighbouring values of core_min [{scenario_name}]"),
          str_c(neighbours$core_min, ": ", neighbours$k_final, " strata", collapse = "; "),
          sum(!neighbours$same_as_chosen), sum(!neighbours$same_as_chosen) > 0, "> 0",
          "the final strata hinge on the exact threshold of the consensus core (selection-core-min plot)"
        )
      }
    )
  } else tibble()

  checks <- bind_rows(sample, models, strata, pesticides, consensus)
  warnings <- filter(checks, status == "warn")
  if (nrow(warnings) > 0) {
    message(str_glue("result checks: {nrow(warnings)} of {nrow(checks)} to look at"))
    message(str_flatten(str_glue("  {warnings$check} [{warnings$scope}]: {warnings$value} ",
                                 "({warnings$limit})"), "\n"))
  } else {
    message(str_glue("result checks: all {nrow(checks)} ok"))
  }
  dir.create("results/checks", showWarnings = FALSE, recursive = TRUE)
  path <- "results/checks/result_checks.csv"
  write_csv(checks, path)
  path
}
