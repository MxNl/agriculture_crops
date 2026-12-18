# Field sites of the chosen scenario (ADR 31; targets site_selection and
# plots_site_selection): rules 4 and 5 of the decision rule (ADR 30) as
# steps after the strata scenarios and their sensitivity
#
# The chosen scenario (site_selection_scenario in definitions.yml) is also
# the base of the sensitivity (R/site_strata_sensitivity.R); set it to
# another scenario and every step below follows.
#
# 1. Merge (rule 4): the stratum with the smallest share of its arable land
#    in the consensus core is merged with its neighbour in the tree of the
#    strata: the stratum Ward clustering would join it with (the smallest
#    increase of the within-stratum variance, n_a n_b / (n_a + n_b) times
#    the squared distance of the centres in the feature space; sandy and
#    loamy apart: within its texture class while that has another stratum).
#    Then the consensus core is recomputed for the merged strata, until every
#    stratum has at least site_selection$core_min of its arable land in it.
#    Recomputed for a merged stratum:
#    - bootstrap stability: the same resamples as in R/site_strata.R, a
#      merged stratum matched to the new clusters of its members
#      (bootstrap_stability())
#    - agreement of the method variants: each stratum of a variant matched
#      to the merged stratum it overlaps most (as in
#      R/site_strata_sensitivity.R)
#    Before any merge both equal those of the scenario and the sensitivity.
# 2. Candidates (rule 5): per final stratum the site_selection$candidates
#    hexagons of its consensus core closest to its centre in the feature
#    space (rank 1: the typical hexagon of the core)
#
# The final strata are labelled A, B, ... by arable share; the strata of the
# scenario keep their numbers 1..k (members: "1 + 6").
#
# - results/selection/selection_strata.csv: scenario, final stratum, its
#   strata (members), name (of its largest member), colour, share of the
#   arable land, hexagons and their area (km2), stability (Jaccard index),
#   share in the consensus core, typical hexagon of the whole stratum
#   (medoid_hex)
# - results/selection/selection_merges.csv: step, the stratum merged (its
#   members and core share), the neighbour it joined (members, core share),
#   increase of the within-stratum variance
# - results/selection/selection_steps.parquet: step x stratum (members):
#   share in the consensus core and stability before the merge of the step
#   (the last step: the final strata)
# - results/selection/selection_hexagons.parquet: hexagon: stratum of the
#   scenario, final stratum, arable weight, stability, agreement, core
# - results/selection/selection_candidates.csv: final stratum, rank,
#   hexagon, distance to the centre (in units of the stratum's mean
#   distance), stability, agreement, longitude, latitude, state
#
# 3. Representativeness (target selection_representativeness;
#    compute_selection_representativeness()): what the final strata stand
#    for and how well they and their typical sites represent the arable land
#    of Germany, with the yardsticks of the scorecard (strata_yardsticks(),
#    R/strata_scorecard.R: the model predictors as normal scores, the
#    modelled crops)
#    - results/selection/selection_profiles.csv: final stratum x site
#      property: median (in the unit of the property) and mean normal score
#      (0: the German median, +-1: about one standard deviation above or
#      below), with the median of Germany; final stratum x crop: share of
#      the arable years and its ratio to the German share
#    - results/selection/selection_capture.csv: the share of the
#      differences between the hexagons (variance) in the site properties
#      and in the crop mix that lies between the strata, for the strata of
#      the scenario, the final strata and a geographic baseline with the
#      number of final strata (k-means on the hexagon centres), as in the
#      scorecard
#    - results/selection/selection_sites.csv: per site property and crop:
#      the German mean (of the hexagons, by arable land), the estimate from
#      the typical sites (rank 1), each weighted by the arable share of its
#      stratum, their difference in standard deviations of the hexagons, and
#      the mean absolute difference of as many sites drawn at random
#      (site_selection$random_sites draws, by arable land)

# column types of the selection tables: the strata ("4 + 9" or "8") and the
# state codes stay text, also when every value looks like a number
read_selection <- function(path, kind) {
  types <- switch(kind,
    strata = cols(members = col_character(), .default = col_guess()),
    merges = cols(stratum = col_character(), into = col_character(), .default = col_guess()),
    candidates = cols(state = col_character(), .default = col_guess()),
    core_min = cols(members = col_character(), .default = col_guess())
  )
  read_csv(path, col_types = types)
}

selection_caption <- str_c(
  "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
  "(ISRIC), DWD, Hengl & Parente (2021), KIT. Borders: Natural Earth."
)

compute_site_selection <- function(site_strata, scenarios, strata_sensitivity, definitions,
                                   legend_file, states, variables) {
  use_context(definitions, legend_file, states)
  settings <- definitions$site_selection
  scenario_name <- definitions$site_selection_scenario
  core_min <- settings$core_min %||% 0.5
  consensus_share <- definitions$site_strata_sensitivity$consensus_share %||% 0.75
  summary <- arrow::read_parquet(strata_sensitivity[1])
  stopifnot("The sensitivity was computed for another scenario than site_selection_scenario" =
              summary$base[1] == scenario_name)
  scenario <- scenarios_k(scenarios, site_strata) |> filter(name == scenario_name)
  paths <- site_strata[str_detect(site_strata, str_c("/", scenario_name, "/"))]
  path <- \(part) paths[str_detect(paths, str_c("strata_", part, "[.]parquet$"))]
  hexagons <- arrow::read_parquet(path("hexagons"))
  features <- arrow::read_parquet(path("features"))
  stopifnot(identical(features$hex, hexagons$hex))
  x <- as.matrix(select(features, -hex))
  k <- scenario$k
  apart <- isTRUE(scenario$apart)
  sandy <- hexagons$texture %in% "sandy"

  # the resamples of the scenario's bootstrap (same seed, same reclustering)
  boot <- strata_bootstrap(
    x, k, definitions$site_strata_bootstrap, definitions$site_sample_seed,
    recluster = if (apart) \(drawn) strata_cluster_apart(
      x[drawn, , drop = FALSE], sandy[drawn], scenario$k_sandy, scenario$k_loamy,
      hexagons$base[drawn]
    )
  )
  overlap <- arrow::read_parquet(strata_sensitivity[5])

  # consensus core of a grouping of the strata (group: the merged stratum of
  # each stratum 1..k)
  evaluate <- \(group) {
    hex_group <- group[hexagons$stratum]
    boot_stability <- bootstrap_stability(boot, hexagons$stratum, k, group)
    o <- overlap |>
      mutate(group = hex_group[match(hex, hexagons$hex)]) |>
      filter(!is.na(group))
    matched <- o |>
      summarise(w = sum(w), .by = c(variant, stratum, group)) |>
      arrange(variant, stratum, desc(w), group) |>
      distinct(variant, stratum, .keep_all = TRUE) |>
      select(variant, stratum, matched = group)
    agreement <- o |>
      left_join(matched, by = c("variant", "stratum")) |>
      summarise(agree = sum(w * (matched == group)) / sum(w) >= 0.5, .by = c(variant, hex)) |>
      summarise(agreement = mean(agree), variants = n(), .by = hex)
    hex_table <- hexagons |>
      transmute(hex, stratum, group = hex_group, base, stability = boot_stability$hexagons) |>
      left_join(agreement, by = "hex") |>
      mutate(core = !is.na(stability) & stability >= 0.75 &
               !is.na(agreement) & agreement >= consensus_share)
    strata <- hex_table |>
      summarise(core_share = sum(base * core) / sum(base), base = sum(base), hexagons = n(),
                .by = group) |>
      left_join(boot_stability$strata |> select(group = stratum, jaccard), by = "group") |>
      arrange(group)
    list(hexagons = hex_table, strata = strata)
  }

  # evaluate() of a grouping, computed once (the merges for several core_min
  # pass the same groupings)
  evaluated <- new.env()
  evaluate_once <- \(group) {
    key <- str_flatten(group, ",")
    if (is.null(evaluated[[key]])) evaluated[[key]] <- evaluate(group)
    evaluated[[key]]
  }

  # merge, one step at a time, the stratum with the smallest core share below
  # core_min into its neighbour in the tree of the strata
  merge_strata <- function(core_min, verbose = FALSE) {
    group <- seq_len(k)
    members <- \(g) str_flatten(which(group == g), " + ")
    steps <- list()
    merges <- list()
    repeat {
      state <- evaluate_once(group)
      step <- length(steps) + 1
      steps[[step]] <- state$strata |> mutate(step = step, members = map_chr(group, members))
      weak <- state$strata |> filter(core_share < core_min) |> arrange(core_share)
      if (nrow(weak) == 0 || nrow(state$strata) == 1) break
      g <- weak$group[1]
      hex_group <- group[hexagons$stratum]
      others <- setdiff(state$strata$group, g)
      # sandy and loamy apart: a neighbour of the same texture class, if any
      if (apart) {
        sandy_group <- \(s) mean(sandy[hex_group == s]) >= 0.5
        same <- others[map_lgl(others, \(s) sandy_group(s) == sandy_group(g))]
        if (length(same) > 0) others <- same
      }
      # Ward: the increase of the within-stratum variance by the merge
      a <- hex_group == g
      cost <- map_dbl(others, \(s) {
        b <- hex_group == s
        sum(a) * sum(b) / (sum(a) + sum(b)) *
          sum((colMeans(x[a, , drop = FALSE]) - colMeans(x[b, , drop = FALSE]))^2)
      })
      into <- others[which.min(cost)]
      # (computed before tibble(), whose column into would mask the variable)
      share_into <- state$strata$core_share[state$strata$group == into]
      merges[[step]] <- tibble(
        step = step, stratum = members(g), core_share = weak$core_share[1],
        into = members(into), core_share_into = share_into, cost = min(cost)
      )
      if (verbose) {
        message(str_glue("site selection: stratum {members(g)} (core ",
                         "{round(weak$core_share[1], 2)}) merged with {members(into)}"))
      }
      group[group %in% c(g, into)] <- min(g, into)
    }
    list(group = group, members = members, steps = steps, merges = merges, state = state,
         step = step)
  }

  chosen <- merge_strata(core_min, verbose = TRUE)
  group <- chosen$group
  members <- chosen$members
  steps <- chosen$steps
  merges <- chosen$merges
  state <- chosen$state
  step <- chosen$step
  chosen_members <- map_chr(state$strata$group, members)

  # sensitivity: the final strata for other values of core_min
  core_min_values <- sort(unique(c(as.numeric(settings$core_min_sensitivity %||%
                                                c(0.4, 0.45, 0.5, 0.55, 0.6)), core_min)))
  core_min_strata <- map(core_min_values, \(value) {
    run <- if (value == core_min) chosen else merge_strata(value)
    run$state$strata |>
      transmute(core_min = value, members = map_chr(group, run$members),
                arable_share = base / sum(base), hexagons, core_share, stability = jaccard)
  }) |>
    list_rbind() |>
    mutate(k_final = n(), .by = core_min) |>
    mutate(chosen = core_min == .env$core_min,
           # the same final strata as with the chosen value
           same_as_chosen = setequal(members, .env$chosen_members), .by = core_min)

  # unmerged: the stability as in the scenario
  if (step == 1 && max(abs(state$hexagons$stability - hexagons$stability), na.rm = TRUE) > 1e-9) {
    warning("The bootstrap of the site selection differs from that of scenario ", scenario_name)
  }

  # the final strata: A, B, ... by arable share; name and colour of the
  # largest member
  colours <- strata_palette(scenario_colours(site_strata, scenarios), scenario_name)
  names_scenario <- strata_names(paths, variables)
  final <- state$strata |>
    arrange(desc(base)) |>
    mutate(selection_stratum = LETTERS[row_number()])
  largest <- hexagons |>
    summarise(base = sum(base), .by = stratum) |>
    mutate(group = group[stratum]) |>
    slice_max(base, n = 1, by = group, with_ties = FALSE) |>
    select(group, largest = stratum)
  hex_final <- state$hexagons |>
    left_join(final |> select(group, selection_stratum), by = "group")
  # the typical hexagon of each final stratum (all its hexagons) and the
  # candidates of its core, by distance to its centre
  distances <- map(final$group, \(g) {
    i <- which(hex_final$group == g)
    centre <- colMeans(x[i, , drop = FALSE])
    distance <- sqrt(rowSums(sweep(x[i, , drop = FALSE], 2, centre)^2))
    tibble(hex = hex_final$hex[i], distance = distance / mean(distance))
  }) |>
    list_rbind()
  hex_final <- hex_final |> left_join(distances, by = "hex")
  medoids <- hex_final |>
    slice_min(distance, n = 1, by = selection_stratum, with_ties = FALSE) |>
    select(selection_stratum, medoid_hex = hex)
  strata <- final |>
    left_join(largest, by = "group") |>
    left_join(medoids, by = "selection_stratum") |>
    transmute(
      scenario = scenario_name, selection_stratum, members = map_chr(group, members),
      name = names_scenario$name[largest], colour = str_to_upper(colours[largest]),
      arable_share = round(base / sum(base), 3), hexagons,
      area_km2 = hexagons * definitions$site_strata_hex_km2,
      stability = round(jaccard, 3), core_share = round(core_share, 3), medoid_hex
    )

  candidates <- hex_final |>
    filter(core) |>
    slice_min(distance, n = settings$candidates %||% 5, by = selection_stratum,
              with_ties = FALSE) |>
    arrange(selection_stratum, distance) |>
    mutate(rank = row_number(), .by = selection_stratum)
  # position: centre of the hexagon (longitude, latitude) and its state
  centres <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    filter(hex %in% candidates$hex) |>
    st_set_agr("constant") |>
    st_centroid()
  centres$state <- states$name[st_nearest_feature(centres, states)]
  lonlat <- st_coordinates(st_transform(centres, 4326))
  centres <- tibble(hex = centres$hex, state = centres$state,
                    longitude = round(lonlat[, 1], 4), latitude = round(lonlat[, 2], 4))
  candidates <- candidates |>
    left_join(centres, by = "hex") |>
    transmute(selection_stratum, rank, hex, distance = round(distance, 3),
              stability = round(stability, 3), agreement = round(agreement, 3),
              longitude, latitude, state)

  merges <- list_rbind(merges)
  if (nrow(merges) == 0) {
    merges <- tibble(step = integer(), stratum = character(), core_share = double(),
                     into = character(), core_share_into = double(), cost = double())
  }
  dir.create("results/selection", showWarnings = FALSE, recursive = TRUE)
  out <- file.path("results/selection", c(
    "selection_strata.csv", "selection_merges.csv", "selection_steps.parquet",
    "selection_hexagons.parquet", "selection_candidates.csv", "selection_core_min.csv"
  ))
  write_csv(strata, out[1], na = "")
  write_csv(merges |> mutate(across(c(core_share, core_share_into), \(v) round(v, 3)),
                             cost = signif(cost, 3)),
            out[2], na = "")
  arrow::write_parquet(list_rbind(steps) |> select(step, members, base, hexagons, jaccard,
                                                    core_share),
                       out[3])
  arrow::write_parquet(hex_final |> select(hex, stratum, selection_stratum, base, stability,
                                           agreement, core, distance),
                       out[4])
  write_csv(candidates, out[5], na = "")
  write_csv(core_min_strata |>
              mutate(across(c(arable_share, core_share, stability), \(v) round(v, 3))),
            out[6], na = "")
  out
}

plot_site_selection <- function(site_selection, representativeness, site_strata, scenarios,
                                variables, definitions, legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  strata <- read_selection(site_selection[1], "strata")
  merges <- read_selection(site_selection[2], "merges")
  steps <- arrow::read_parquet(site_selection[3])
  hexagons <- arrow::read_parquet(site_selection[4])
  candidates <- read_selection(site_selection[5], "candidates")
  scenario_name <- strata$scenario[1]
  core_min <- definitions$site_selection$core_min %||% 0.5
  consensus_share <- definitions$site_strata_sensitivity$consensus_share %||% 0.75
  colours <- strata_palette(scenario_colours(site_strata, scenarios), scenario_name)
  paths <- site_strata[str_detect(site_strata, str_c("/", scenario_name, "/"))]
  names_scenario <- strata_names(paths, variables)
  axis_marquee <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  percent <- scales::label_percent(accuracy = 1)

  # 1. the merges: the core share of each stratum before each step. Every
  # panel has a row per stratum of the scenario, so the number of rows stays
  # and the merged strata leave rows empty; the bar of a merged stratum sits
  # in the row of its first member. The stratum merged in a step and the one
  # it joins in full colour, an arrow from the one to the other
  member_first <- \(m) as.integer(str_extract(m, "^[0-9]+"))
  # colour of a stratum of a step: that of its largest member
  member_largest <- \(m) map_int(str_split(m, " [+] "), \(s) {
    s <- as.integer(s)
    s[which.max(names_scenario$base[s])]
  })
  n_steps <- max(steps$step)
  k_scenario <- nrow(names_scenario)
  step_titles <- c(
    if (nrow(merges) > 0) {
      str_glue("Step {merges$step}: {merges$stratum} ({percent(merges$core_share)}) ",
               "joins {merges$into}")
    },
    str_glue("Final strata (each \u2265 {percent(core_min)})")
  )
  row_levels <- as.character(rev(seq_len(k_scenario)))
  steps_data <- steps |>
    left_join(merges |> select(step, merged = stratum, into), by = "step") |>
    mutate(
      role = case_when(step == n_steps ~ "final", members == merged ~ "merged",
                       members == into ~ "into", .default = "other"),
      colour = colours[member_largest(members)],
      fill = if_else(role == "other", mix_colours(colour, "#FFFFFF", 0.7), colour),
      title = factor(step_titles[step], levels = step_titles),
      row = factor(member_first(members), levels = row_levels),
      letter = if_else(step == n_steps, strata$selection_stratum[match(members, strata$members)],
                       NA_character_),
      label = str_c(
        if_else(is.na(letter), "", str_c("**", letter, "** ")),
        if_else(str_detect(members, "[+]"), str_c(members, " \u00B7 "), ""),
        percent(core_share)
      )
    )
  # the rows of the strata merged into another: "in 4 + 9"
  absorbed <- steps |>
    mutate(member = str_split(members, " [+] ")) |>
    unnest(member) |>
    mutate(member = as.integer(member)) |>
    filter(member != member_first(members)) |>
    transmute(step, title = factor(step_titles[step], levels = step_titles),
              row = factor(member, levels = row_levels), label = str_c("in ", members))
  # the arrow right of the labels of both strata (label width estimated from
  # its characters)
  label_end <- steps_data |>
    transmute(step, members,
              end = core_share + 0.015 + 0.0105 * nchar(str_remove_all(label, "[*]")))
  arrows <- merges |>
    left_join(label_end |> select(step, stratum = members, end_from = end),
              by = c("step", "stratum")) |>
    left_join(label_end |> select(step, into = members, end_to = end), by = c("step", "into")) |>
    transmute(title = factor(step_titles[step], levels = step_titles),
              from = factor(member_first(stratum), levels = row_levels),
              to = factor(member_first(into), levels = row_levels),
              x = pmax(end_from, end_to) + 0.08)
  axis_rows <- set_names(str_c("{", colours[seq_len(k_scenario)], " \u25A0} ", seq_len(k_scenario)),
                         seq_len(k_scenario))
  plot_steps <- steps_data |>
    ggplot(aes(core_share, row)) +
    geom_vline(xintercept = core_min, linetype = "dashed", colour = "grey30") +
    geom_col(aes(fill = fill), width = 0.7) +
    marquee::geom_marquee(aes(x = core_share + 0.015, label = label, colour = role == "other"),
                          hjust = 0, size = 3, show.legend = FALSE) +
    geom_text(aes(x = 0.015, label = label), data = absorbed, hjust = 0, size = 2.8,
              colour = "grey55", fontface = "italic") +
    # the bow always to the right, away from the bars: geom_curve bends to
    # the right of its direction with a negative curvature, so the arrows
    # going down (to a lower row) bend with -0.6 and those going up with 0.6
    geom_curve(aes(x = x, xend = x, y = from, yend = to),
               data = arrows |> filter(as.integer(to) < as.integer(from)),
               curvature = -0.6, linewidth = 0.7, colour = "grey15",
               arrow = arrow(length = unit(0.09, "inches"), type = "closed")) +
    geom_curve(aes(x = x, xend = x, y = from, yend = to),
               data = arrows |> filter(as.integer(to) > as.integer(from)),
               curvature = 0.6, linewidth = 0.7, colour = "grey15",
               arrow = arrow(length = unit(0.09, "inches"), type = "closed")) +
    scale_fill_identity() +
    scale_colour_manual(values = c(`TRUE` = "grey60", `FALSE` = "grey10")) +
    scale_y_discrete(labels = axis_rows, drop = FALSE) +
    scale_x_continuous(labels = scales::label_percent(), limits = c(0, 1.3),
                       breaks = seq(0, 1, 0.25), expand = expansion(0)) +
    facet_wrap(~title, ncol = min(3, n_steps)) +
    labs(x = "Share of the stratum's arable land in the consensus core", y = NULL,
         title = str_glue("Which strata hinge on the choices of the method, and where do they go? ",
                          "({scenario_name})"),
         subtitle = str_glue(
           "Rule 4 of the decision rule: a stratum with less than {percent(core_min)} of its arable ",
           "land in the consensus core (stable in the bootstrap and kept in at least ",
           "{percent(consensus_share)} of the method variants) gets no site of its own. One step at a ",
           "time the stratum with the smallest share joins its neighbour in the tree of the strata ",
           "(the stratum Ward clustering would join it with",
           if (any(str_detect(names_scenario$name, "^(Sandy|Loamy)"))) {
             ", of the same texture class"
           } else "",
           "); then the core is recomputed for the merged stratum, from the same bootstrap ",
           "resamples and method variants. In each step the two strata in full colour merge ",
           "(**\u2192** from the one merged to the one it joins); the merged stratum takes the row of ",
           "its first member. Rows: the {k_scenario} strata of the scenario."
         ),
         caption = selection_caption) +
    theme_charts() +
    theme(axis.text.y.left = axis_marquee, panel.grid.major.y = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0))
  save_plot(str_glue("plots/10_site_selection/selection-merges_{scenario_name}.png"),
            plot_steps, width = 6 * min(3, n_steps) + 2,
            height = 2.5 + ceiling(n_steps / 3) * (0.9 + 0.32 * k_scenario),
            dpi = 300, bg = "white")

  # 1b. the merges as a Sankey diagram: a column per step, from the strata of
  # the scenario to the final strata, each box a stratum of that step by its
  # share of the arable land, the flows coloured by the stratum of the
  # scenario they come from. Pale boxes have less than core_min in their core
  member_base <- steps |>
    filter(step == 1) |>
    transmute(member = as.integer(members), share = base / sum(base))
  # boxes ordered by their first member, a merged stratum after the single
  # one with that member (the first level on top)
  group_levels <- steps |>
    distinct(members) |>
    mutate(first = member_first(members), n = str_count(members, "[+]")) |>
    arrange(first, n) |>
    pull(members)
  column_titles <- c(
    str_glue("The {k_scenario} strata\nof the scenario"),
    if (nrow(merges) > 0) str_glue("Step {merges$step}:\n{merges$stratum} joins {merges$into}")
  )
  column_titles[n_steps] <- str_c(column_titles[n_steps], "\n= final strata")
  boxes <- steps |>
    mutate(group = factor(members, levels = group_levels),
           colour = colours[member_largest(members)],
           fill = if_else(core_share >= core_min, colour, mix_colours(colour, "#FFFFFF", 0.65)),
           letter = if_else(step == n_steps,
                            strata$selection_stratum[match(members, strata$members)],
                            NA_character_),
           label = str_c(if_else(is.na(letter), "", str_c(letter, ": ")), members, " \u00B7 ",
                         percent(core_share)),
           share = base / sum(base), .by = step) |>
    arrange(step, group) |>
    mutate(y = 1 - (cumsum(share) - share / 2), .by = step)
  sankey <- boxes |>
    select(step, group, members, fill) |>
    mutate(member = str_split(members, " [+] ")) |>
    unnest(member) |>
    mutate(member = as.integer(member)) |>
    left_join(member_base, by = "member") |>
    mutate(flow = colours[member])
  plot_sankey <- sankey |>
    ggplot(aes(x = step, y = share, stratum = group, alluvium = member)) +
    # colour "transparent", not NA: with NA the flows are not drawn at all
    # (ggalluvial 0.12 with ggplot2 4)
    ggalluvial::geom_flow(aes(fill = flow), width = 0.28, alpha = 0.5, colour = "transparent",
                          curve_type = "sigmoid") +
    ggalluvial::geom_stratum(aes(fill = fill), width = 0.28, colour = "white",
                             linewidth = 0.6) +
    # in the box, or beside it where the box is too low for the text
    geom_text(aes(x = step, y = y, label = label), data = boxes |> filter(share >= 0.03),
              inherit.aes = FALSE, size = 2.9, colour = "grey10") +
    geom_label(aes(x = step + 0.16, y = y, label = label), data = boxes |> filter(share < 0.03),
               inherit.aes = FALSE, size = 2.6, colour = "grey10", hjust = 0, fill = "white",
               linewidth = 0, label.padding = unit(0.1, "lines")) +
    scale_fill_identity() +
    scale_x_continuous(breaks = seq_len(n_steps), labels = column_titles, position = "top",
                       expand = expansion(add = c(0.25, 0.45))) +
    scale_y_continuous(expand = expansion(0)) +
    labs(x = NULL, y = NULL,
         title = str_glue("Where do the strata of the scenario go in the merges? ({scenario_name})"),
         subtitle = str_glue(
           "The merges of the selection-merges plot as flows: a column per step, from the ",
           "{k_scenario} strata of the scenario to the {nrow(strata)} final strata (letters). Each box ",
           "is a stratum of that step, its height its share of the arable land, labelled with the ",
           "strata of the scenario it is made of and the share of its arable land in the consensus ",
           "core; pale: less than {percent(core_min)}, so one of these joins its neighbour in the ",
           "tree in the next step (the one with the smallest share). The flows keep the colour of ",
           "the stratum of the scenario they come from."
         ),
         caption = selection_caption) +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.y = element_blank(),
          axis.text.x.top = element_text(face = "bold", lineheight = 1.05))
  save_plot(str_glue("plots/10_site_selection/selection-merges-sankey_{scenario_name}.png"),
            plot_sankey, width = 2.6 * n_steps + 3, height = 8, dpi = 300, bg = "white")

  # 2. the final strata: map of the consensus core with the candidates, and
  # the share of each stratum in its core
  final_colours <- set_names(strata$colour, strata$selection_stratum)
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    inner_join(hexagons, by = "hex") |>
    mutate(fill = if_else(core, final_colours[selection_stratum],
                          mix_colours(final_colours[selection_stratum], "#FFFFFF", 0.8)))
  candidates_sf <- hex_sf |>
    inner_join(candidates |> select(hex, rank), by = "hex")
  labels_sf <- candidates_sf |>
    filter(rank == 1) |>
    st_set_agr("constant") |>
    st_centroid()
  plot_map <- ggplot() +
    geom_sf(aes(fill = fill), data = hex_sf, colour = NA) +
    geom_sf(data = states, fill = NA, colour = "grey30", linewidth = 0.15) +
    geom_sf(data = candidates_sf, fill = NA, colour = "black", linewidth = 0.35) +
    geom_sf(data = candidates_sf |> filter(rank == 1), fill = NA, colour = "black",
            linewidth = 0.9) +
    ggrepel::geom_label_repel(
      aes(x = st_coordinates(labels_sf)[, 1], y = st_coordinates(labels_sf)[, 2],
          label = selection_stratum),
      data = labels_sf, size = 5.5, fontface = "bold", fill = "white", colour = "black",
      label.padding = unit(0.18, "lines"), label.r = unit(0.1, "lines"), label.size = 0.3,
      nudge_y = 45000, min.segment.length = 0, segment.colour = "black",
      segment.size = 0.4, box.padding = 0.4, seed = 1
    ) +
    scale_fill_identity() +
    coord_sf(datum = NA) +
    labs(x = NULL, y = NULL) +
    theme_maps()
  # key of the map symbols: hexagons as drawn in the map, in the colour of
  # the largest final stratum
  key_colour <- strata$colour[which.max(strata$arable_share)]
  hexagon_at <- \(x, y) tibble(x = x + 0.3 * cos(seq(30, 330, 60) * pi / 180),
                               y = y + 0.3 * sin(seq(30, 330, 60) * pi / 180))
  key <- tibble(
    x = c(0, 0, 5, 5),
    y = c(0.45, -0.45, 0.45, -0.45),
    text = c("consensus core", "transition or depends\non a choice of the method",
             "candidate hexagon", "typical hexagon\nof the core"),
    fill = c(key_colour, mix_colours(key_colour, "#FFFFFF", 0.8), key_colour, key_colour),
    line = c(0, 0, 0.35, 0.9)
  )
  key_hexagons <- key |>
    mutate(id = row_number(), shape = map2(x, y, hexagon_at)) |>
    select(-x, -y) |>
    unnest(shape)
  plot_key <- ggplot(key_hexagons, aes(x, y, group = id)) +
    geom_polygon(aes(fill = fill), colour = NA) +
    geom_polygon(aes(linewidth = line), data = key_hexagons |> filter(line > 0), fill = NA,
                 colour = "black") +
    geom_text(aes(x = x + 0.5, y = y, label = text), data = key, inherit.aes = FALSE,
              hjust = 0, size = 3.4, lineheight = 0.9, family = plot_font) +
    scale_fill_identity() +
    scale_linewidth_identity() +
    coord_equal(xlim = c(-0.4, 9.6), ylim = c(-0.8, 0.8), expand = FALSE, clip = "off") +
    theme_void()
  axis_final <- str_c("{", strata$colour, " \u25A0} **", strata$selection_stratum, "** (",
                      strata$members, "): ", strata$name)
  plot_bars <- strata |>
    mutate(axis = factor(axis_final, levels = rev(axis_final))) |>
    ggplot(aes(core_share, axis)) +
    geom_col(aes(fill = colour), width = 0.7) +
    geom_vline(xintercept = core_min, linetype = "dashed", colour = "grey30") +
    geom_text(aes(label = str_c(percent(core_share), " \u00B7 ", percent(arable_share),
                                " of the land")),
              hjust = -0.08, size = 3, colour = "grey20") +
    scale_fill_identity() +
    scale_x_continuous(labels = scales::label_percent(), limits = c(0, 1.6),
                       breaks = seq(0, 1, 0.25), expand = expansion(0)) +
    labs(x = "Share of the stratum's arable land in the consensus core", y = NULL,
         title = "The final strata") +
    theme_charts() +
    theme(axis.text.y.left = axis_marquee, plot.title = element_text(size = rel(0.9)))
  plot_final <- ((plot_map / plot_key + plot_layout(heights = c(1, 0.12))) | plot_bars) +
    plot_layout(widths = c(1.2, 1)) +
    plot_annotation(
      title = str_glue("Where to place the field sites? ({scenario_name})"),
      subtitle = str_glue(
        "The strata after the merges (letters; in brackets the strata of the scenario). ",
        "The consensus core is where a site does not hinge on the choices of the method. ",
        "Candidates: the {definitions$site_selection$candidates %||% 5} hexagons of the core of ",
        "each stratum closest to its centre in the site properties and crop mix; the closest, ",
        "lettered, is the typical hexagon of the core (rule 5). Bars: share of the ",
        "stratum's arable land in its core and of the arable land of Germany."
      ),
      caption = selection_caption,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/10_site_selection/selection-strata_{scenario_name}.png"),
            plot_final, width = 18, height = 11, dpi = 300, bg = "white")

  # 3. the final strata for other values of core_min: one row per value, the
  # final strata side by side by their arable share (ordered by their first
  # stratum of the scenario, so the same strata line up)
  core_min_strata <- read_selection(site_selection[6], "core_min") |>
    mutate(first = member_first(members), colour = colours[member_largest(members)],
           row = factor(percent(core_min), levels = rev(percent(sort(unique(core_min)))))) |>
    arrange(core_min, first) |>
    mutate(end = cumsum(arable_share), start = end - arable_share, .by = core_min)
  core_min_rows <- core_min_strata |>
    distinct(core_min, row, k_final, chosen, same_as_chosen) |>
    mutate(text = str_c(k_final, " strata",
                        case_when(chosen ~ " (chosen)", same_as_chosen ~ " (as chosen)",
                                  .default = "")))
  plot_core_min <- core_min_strata |>
    ggplot(aes(y = row)) +
    geom_rect(aes(xmin = start, xmax = end, ymin = as.integer(row) - 0.38,
                  ymax = as.integer(row) + 0.38, fill = colour),
              colour = "white", linewidth = 0.8) +
    geom_text(aes(x = (start + end) / 2, label = str_c(members, "\n", percent(core_share))),
              data = core_min_strata |> filter(arable_share >= 0.05),
              size = 2.8, lineheight = 0.9, colour = "white", fontface = "bold") +
    geom_text(aes(x = 1.02, label = text, fontface = if_else(chosen, "bold", "plain")),
              data = core_min_rows, hjust = 0, size = 3.2, colour = "grey20") +
    scale_fill_identity() +
    scale_x_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25),
                       limits = c(0, 1.25), expand = expansion(0)) +
    labs(x = "Share of the arable land", y = "Threshold: share of a stratum's arable land in the core",
         title = str_glue("Do the final strata hinge on the threshold of the consensus core? ",
                          "({scenario_name})"),
         subtitle = str_glue(
           "The merges of rule 4 run for each threshold: a stratum with less than core_min of its ",
           "arable land in the consensus core joins its neighbour in the tree, until every ",
           "stratum has at least core_min. Each row: the final strata for that threshold, side by ",
           "side by their share of the arable land, labelled with the strata of the scenario they ",
           "join and the share of their arable land in the core; colour: their largest stratum ",
           "of the scenario. The chosen threshold is {percent(core_min)}; where the neighbouring ",
           "rows show the same strata, the result does not hinge on its exact value."
         ),
         caption = selection_caption) +
    theme_charts() +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          axis.text.y = element_text(face = "bold"))
  save_plot(str_glue("plots/10_site_selection/selection-core-min_{scenario_name}.png"),
            plot_core_min, width = 13, height = 2.5 + 0.55 * nrow(core_min_rows), dpi = 300,
            bg = "white")

  # 4. what the final strata stand for, and how well they represent Germany
  plot_selection_representativeness(site_selection, representativeness, variables, definitions,
                                    scenario_name)
  logged_plots()
}

# weighted median of x (NA dropped)
weighted_median <- function(x, w) {
  keep <- !is.na(x) & !is.na(w)
  x <- x[keep]
  w <- w[keep]
  o <- order(x)
  x[o][which(cumsum(w[o]) >= sum(w) / 2)[1]]
}

compute_selection_representativeness <- function(site_selection, site_table, model_data,
                                                 definitions, legend_file, states, variables) {
  use_context(definitions, legend_file, states)
  final <- read_selection(site_selection[1], "strata")
  hexagons <- arrow::read_parquet(site_selection[4])
  candidates <- read_selection(site_selection[5], "candidates")
  table <- arrow::read_parquet(site_table)
  ys <- strata_yardsticks(table, model_data, states, definitions$site_strata_hex_km2,
                          hexagons$hex)
  predictors <- ys$predictors
  crop_cols <- str_c("crop_", ys$crops)
  crop_names <- legend$class[match(as.integer(ys$crops), legend$value)]
  short <- \(n) coalesce(variables$short[match(n, variables$name)], n)
  numeric_vars <- variables$name[variables$type == "numeric"]

  # the arable points of the hexagons of the selection, with their final
  # stratum and the values of the properties in their units
  points <- ys$points |>
    mutate(row = which(ys$arable)) |>
    filter(hex %in% hexagons$hex) |>
    mutate(selection_stratum = hexagons$selection_stratum[match(hex, hexagons$hex)])
  values <- table[points$row, predictors]

  # 1. profiles: median (unit) and mean normal score of each property, crop
  # shares and their ratio to Germany
  site_profiles <- map(predictors, \(n) {
    v <- values[[n]]
    tibble(selection_stratum = points$selection_stratum, v = v, score = points[[n]],
           w = points$base) |>
      summarise(median = if (n %in% numeric_vars) weighted_median(v, w) else NA_real_,
                score = weighted.mean(score, w), .by = selection_stratum) |>
      mutate(kind = "site", variable = n, label = short(n),
             germany = if (n %in% numeric_vars) weighted_median(v, points$base) else NA_real_)
  }) |>
    list_rbind()
  crop_profiles <- points |>
    select(selection_stratum, base, all_of(crop_cols)) |>
    pivot_longer(all_of(crop_cols), names_to = "variable", values_to = "years") |>
    summarise(years = sum(years), base = sum(base), .by = c(selection_stratum, variable)) |>
    mutate(share = years / base,
           germany = sum(years) / sum(base), .by = variable) |>
    mutate(ratio = share / germany, kind = "crop",
           label = crop_names[match(variable, crop_cols)])
  profiles <- bind_rows(
    site_profiles |> transmute(selection_stratum, kind, variable, label, median, score,
                               germany_median = germany),
    crop_profiles |> transmute(selection_stratum, kind, variable, label, share, ratio,
                               germany_share = germany)
  ) |>
    arrange(kind, variable, selection_stratum)

  # 2. captured: the share of the variance between the strata (as in the
  # scorecard), for the strata of the scenario, the final strata and a
  # geographic baseline with the k of the final strata
  h <- ys$hexagons |>
    inner_join(hexagons |> select(hex, stratum, selection_stratum), by = "hex")
  hex_sf <- site_hexagons(states, definitions$site_strata_hex_km2) |>
    filter(hex %in% h$hex)
  centres <- st_coordinates(st_centroid(st_geometry(hex_sf)))
  set.seed(definitions$site_sample_seed)
  k_final <- n_distinct(h$selection_stratum)
  geographic <- kmeans(centres[match(h$hex, hex_sf$hex), ], k_final, nstart = 20,
                       iter.max = 100)$cluster
  capture <- \(partition, g) tibble(
    partition = partition, k = n_distinct(g),
    measure = c("site", "crops"),
    value = c(mean(between_share(h[predictors], g, h$base)),
              mean(between_share(h[crop_cols], g, h$base)))
  )
  scenario_name <- final$scenario[1]
  captured <- bind_rows(
    capture(str_c("strata of ", scenario_name), h$stratum),
    capture("final strata", h$selection_stratum),
    capture("geographic baseline", geographic)
  )

  # 3. the typical sites (rank 1) against Germany, and as many random sites
  # without the properties of site_selection$representativeness_exclude
  # (the slope aspect: averaged over a hexagon close to 0 everywhere, so
  # tiny differences read as many standard deviations)
  hv <- h |> mutate(across(all_of(crop_cols), \(x) x^2))
  columns <- setdiff(c(predictors, crop_cols),
                     unlist(definitions$site_selection$representativeness_exclude))
  germany <- map_dbl(columns, \(n) weighted.mean(hv[[n]], hv$base))
  spread <- map_dbl(columns, \(n) sqrt(sum(hv$base * (hv[[n]] - weighted.mean(hv[[n]], hv$base))^2) /
                                         sum(hv$base)))
  typical <- candidates |>
    filter(rank == 1) |>
    left_join(final |> select(selection_stratum, arable_share), by = "selection_stratum")
  rows_typical <- match(typical$hex, hv$hex)
  estimate <- map_dbl(columns, \(n) sum(typical$arable_share * hv[[n]][rows_typical]) /
                       sum(typical$arable_share))
  set.seed(definitions$site_sample_seed)
  n_random <- definitions$site_selection$random_sites %||% 200
  random <- map(seq_len(n_random), \(i) {
    rows <- sample(nrow(hv), nrow(typical), prob = hv$base)
    abs(map_dbl(columns, \(n) mean(hv[[n]][rows])) - germany) / spread
  }) |>
    do.call(what = rbind)
  sites <- tibble(
    kind = if_else(columns %in% predictors, "site", "crop"), variable = columns,
    label = if_else(columns %in% predictors, short(columns),
                    crop_names[match(columns, crop_cols)]),
    germany = germany, typical_sites = estimate,
    difference_sd = (estimate - germany) / spread,
    random_abs_difference_sd = colMeans(random),
    random_q10 = apply(random, 2, quantile, 0.1),
    random_q90 = apply(random, 2, quantile, 0.9)
  )

  # 4. every candidate as the typical site of its stratum: the difference of
  # its hexagon from the German mean per property and crop, and the
  # difference of the typical sites if it replaced the rank 1 of its stratum
  # (the weighted mean shifts by the weight of the stratum times the change)
  weights <- set_names(typical$arable_share / sum(typical$arable_share),
                       typical$selection_stratum)
  rows_candidates <- match(candidates$hex, hv$hex)
  rows_own_typical <- rows_typical[match(candidates$selection_stratum, typical$selection_stratum)]
  w_candidates <- unname(weights[candidates$selection_stratum])
  candidate_sites <- map(seq_along(columns), \(j) {
    value <- hv[[columns[j]]][rows_candidates]
    own_typical <- hv[[columns[j]]][rows_own_typical]
    tibble(selection_stratum = candidates$selection_stratum, rank = candidates$rank,
           hex = candidates$hex, weight = w_candidates, kind = sites$kind[j],
           variable = columns[j], label = sites$label[j],
           difference_sd = (value - germany[j]) / spread[j],
           typical_difference_sd_if_chosen =
             (estimate[j] + w_candidates * (value - own_typical) - germany[j]) / spread[j])
  }) |>
    list_rbind()

  dir.create("results/selection", showWarnings = FALSE, recursive = TRUE)
  out <- file.path("results/selection", c("selection_profiles.csv", "selection_capture.csv",
                                          "selection_sites.csv", "selection_candidate_sites.csv"))
  write_csv(profiles |> mutate(across(where(is.double), \(x) signif(x, 4))), out[1], na = "")
  write_csv(captured |> mutate(value = round(value, 3)), out[2], na = "")
  write_csv(sites |> mutate(across(where(is.double), \(x) signif(x, 4))), out[3], na = "")
  write_csv(candidate_sites |> mutate(across(where(is.double), \(x) signif(x, 4))), out[4],
            na = "")
  out
}

# the plots of the representativeness (called by plot_site_selection())
plot_selection_representativeness <- function(site_selection, representativeness, variables,
                                              definitions, scenario_name) {
  final <- read_selection(site_selection[1], "strata")
  profiles <- read_csv(representativeness[1], show_col_types = FALSE)
  captured <- read_csv(representativeness[2], show_col_types = FALSE)
  sites <- read_csv(representativeness[3], show_col_types = FALSE)
  percent <- scales::label_percent(accuracy = 1)
  colours <- set_names(final$colour, final$selection_stratum)
  column_label <- str_c("{", final$colour, " \u25A0} **", final$selection_stratum, "**")
  x_scale <- scale_x_discrete(labels = set_names(column_label, final$selection_stratum),
                              position = "top")
  x_marquee <- marquee::element_marquee(hjust = 0.5, style = marquee::classic_style(
    align = "center", margin = marquee::trbl(0)
  ))
  # values in their unit: three significant digits, thousands separated
  number <- \(x) if_else(is.na(x), "", format(signif(x, 3), big.mark = ",", scientific = FALSE,
                                               trim = TRUE, drop0trailing = TRUE))

  # 1. what the final strata stand for: area, site properties, crops
  area <- final |>
    ggplot(aes(selection_stratum, arable_share)) +
    geom_col(aes(fill = colour), width = 0.7) +
    geom_text(aes(label = str_c(percent(arable_share), "\n",
                                scales::label_comma()(area_km2), " km\u00B2")),
              vjust = -0.2, size = 2.9, lineheight = 0.9, colour = "grey20") +
    scale_fill_identity() +
    x_scale +
    scale_y_continuous(labels = scales::label_percent(), limits = c(0, max(final$arable_share) * 1.45),
                       expand = expansion(0)) +
    labs(x = NULL, y = NULL,
         title = "Area: share of the arable land (and area of the hexagons)") +
    theme_charts() +
    theme(axis.text.x.top = x_marquee, panel.grid.major.x = element_blank(),
          plot.title = element_text(size = rel(0.9)))
  site <- profiles |>
    filter(kind == "site") |>
    left_join(variables |> select(variable = name, group), by = "variable") |>
    mutate(spread = sd(score), .by = variable) |>
    arrange(group, spread) |>
    mutate(row = fct_inorder(str_c(label, if_else(is.na(germany_median), "",
                                                  str_c(" (", number(germany_median), ")")))))
  limit <- max(2, max(abs(site$score)))
  plot_site <- site |>
    ggplot(aes(selection_stratum, row, fill = pmax(pmin(score, 1.5), -1.5))) +
    geom_tile(colour = "white", linewidth = 0.5) +
    geom_text(aes(label = number(median), colour = abs(score) > 1), size = 2.7,
              show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
    scico::scale_fill_scico(palette = "vik", limits = c(-1.5, 1.5), name = "Mean normal score\n(0 = German median)",
                            breaks = c(-1.5, -0.75, 0, 0.75, 1.5),
                            labels = c("\u2264 \u22121.5", "\u22120.75", "0", "0.75", "\u2265 1.5")) +
    x_scale +
    facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
    labs(x = NULL, y = NULL,
         title = "Site: median of each property (in brackets: Germany); colour: above or below the German median") +
    theme_charts() +
    theme(axis.text.x.top = x_marquee, panel.grid = element_blank(),
          strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold"),
          legend.position = "right", plot.title = element_text(size = rel(0.9)))
  crops <- profiles |>
    filter(kind == "crop") |>
    mutate(row = fct_reorder(str_c(label, " (", percent(germany_share), ")"), germany_share))
  plot_crops <- crops |>
    ggplot(aes(selection_stratum, row, fill = pmax(pmin(log2(ratio), 2), -2))) +
    geom_tile(colour = "white", linewidth = 0.5) +
    geom_text(aes(label = percent(share), colour = abs(log2(ratio)) > 1.3), size = 2.7,
              show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
    scico::scale_fill_scico(palette = "bam", limits = c(-2, 2), name = "Share against\nGermany",
                            breaks = c(-2, -1, 0, 1, 2),
                            labels = c("\u2264 \u00BC", "\u00BD", "1", "2", "\u2265 4")) +
    x_scale +
    labs(x = NULL, y = NULL,
         title = "Crops: share of the arable years (in brackets: Germany); colour: more or less than in Germany") +
    theme_charts() +
    theme(axis.text.x.top = x_marquee, panel.grid = element_blank(), legend.position = "right",
          plot.title = element_text(size = rel(0.9)))
  n_site <- n_distinct(site$variable)
  n_crop <- n_distinct(crops$variable)
  plot_profiles <- (area / plot_site / plot_crops) +
    plot_layout(heights = c(5, n_site + 1.5, n_crop)) +
    plot_annotation(
      title = str_glue("What do the final strata stand for? ({scenario_name})"),
      subtitle = str_c(
        "The final strata of the site selection (letters, as in the selection-strata plot), ",
        "from the arable sample points of their hexagons. Site: the median of each model ",
        "predictor in its unit; the colour is the mean normal score of its ranks in Germany ",
        "(0: at the German median, \u00B11: about one standard deviation above or below), ",
        "the scale on which the strata were formed. Crops: the share of the arable years with ",
        "the crop; the colour is the ratio to its share in Germany."
      ),
      caption = selection_caption,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/10_site_selection/selection-profiles_{scenario_name}.png"),
            plot_profiles, width = 7 + 1.3 * nrow(final),
            height = 4 + 0.27 * (n_site + n_crop) + 2.2, dpi = 300, bg = "white")

  # 2. how well the final strata and their typical sites represent Germany
  k_scenario <- captured$k[1]
  k_final <- nrow(final)
  capture_data <- captured |>
    mutate(
      who = c("scenario", "final", "geographic")[match(partition, unique(partition))],
      name = case_when(who == "scenario" ~ str_glue("{k} strata of the scenario"),
                       who == "final" ~ str_glue("{k} final strata"),
                       .default = str_glue("{k} compact map regions")),
      measure = factor(measure, levels = c("crops", "site"),
                       labels = c("Crop mix", "Site properties"))
    )
  plot_capture <- capture_data |>
    mutate(name = fct_rev(fct_inorder(name))) |>
    ggplot(aes(value, name)) +
    geom_col(aes(fill = who), width = 0.65, show.legend = FALSE) +
    geom_text(aes(label = percent(value)), hjust = -0.2, size = 3.2, colour = "grey20") +
    scale_fill_manual(values = c(scenario = "grey55", final = definitions$specialty_colour,
                                 geographic = "grey80")) +
    scale_x_continuous(labels = scales::label_percent(), limits = c(0, max(captured$value) * 1.2),
                       expand = expansion(0)) +
    facet_wrap(~fct_rev(measure), ncol = 1) +
    labs(x = "Share of the differences between the hexagons that lies between the strata",
         y = NULL,
         title = "Do the strata separate land that differs?",
         subtitle = str_glue(
           "More is better. From {k_scenario} to {k_final} strata the merges cost a part;\n",
           "compact map regions show what geography alone separates.")) +
    theme_charts() +
    theme(panel.grid.major.y = element_blank(), plot.title = element_text(size = rel(0.9)),
          plot.subtitle = element_text(size = rel(0.75), colour = "grey35", hjust = 0.5,
                                       lineheight = 1.1),
          strip.text = element_text(face = "bold", hjust = 0))

  sites_data <- sites |>
    mutate(distance = abs(difference_sd),
           closer = distance <= random_abs_difference_sd,
           direction = if_else(difference_sd < 0, "lower", "higher"),
           kind = factor(kind, levels = c("site", "crop"),
                         labels = c("Site properties", "Crops")),
           label = fct_reorder(label, -distance))
  n_closer <- sum(sites_data$closer)
  key_typical <- c(`TRUE` = "typical sites: closer than the random mean",
                   `FALSE` = "typical sites: farther")
  n_random <- definitions$site_selection$random_sites %||% 200
  plot_sites <- sites_data |>
    ggplot(aes(y = label)) +
    geom_segment(aes(x = random_q10, xend = random_q90, yend = label,
                     linetype = str_glue("{k_final} random hexagons: middle 80% of the draws")),
                 colour = "grey85", linewidth = 2.6, lineend = "round") +
    geom_point(aes(x = random_abs_difference_sd,
                   shape = str_glue("{k_final} random hexagons: mean")),
               size = 5, colour = "grey25") +
    # lollipops from 0: the distance of the typical sites from Germany
    geom_segment(aes(x = 0, xend = distance, yend = label,
                     colour = key_typical[as.character(closer)]), linewidth = 0.8) +
    geom_point(aes(x = distance, fill = key_typical[as.character(closer)]), shape = 21,
               size = 3, colour = "white", stroke = 0.5) +
    geom_text(aes(x = distance, label = direction), data = sites_data |> filter(!closer),
              hjust = -0.35, size = 2.7, colour = "grey30") +
    facet_grid(kind ~ ., scales = "free_y", space = "free_y") +
    scale_linetype_manual(values = "solid", name = NULL,
                          guide = guide_legend(order = 1, override.aes = list(linewidth = 2.6))) +
    scale_shape_manual(values = 124, name = NULL, guide = guide_legend(order = 2)) +
    scale_fill_manual(values = set_names(c(definitions$specialty_colour, "grey15"), key_typical),
                      name = NULL, guide = guide_legend(order = 3)) +
    scale_colour_manual(values = set_names(c(definitions$specialty_colour, "grey15"), key_typical),
                        name = NULL, guide = guide_legend(order = 3)) +
    scale_x_continuous(limits = c(0, max(c(sites_data$distance, sites_data$random_q90)) * 1.12),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(x = "Distance of the mean from the German mean (standard deviations of the hexagons)",
         y = NULL,
         title = str_glue("Are the {k_final} typical sites a good sample of Germany?"),
         subtitle = str_glue(
           "Shorter is better. A dot left of the random mean: the typical sites are closer to Germany ",
           "than random\nhexagons ({n_random} draws), for {n_closer} of {nrow(sites_data)} properties ",
           "and crops; \"lower\", \"higher\": the typical sites than Germany.")) +
    theme_charts() +
    theme(panel.grid.major.y = element_blank(), plot.title = element_text(size = rel(0.9)),
          plot.subtitle = element_text(size = rel(0.75), colour = "grey35", hjust = 0.5,
                                       lineheight = 1.1),
          strip.text.y = element_text(face = "bold", angle = 0, hjust = 0),
          legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0, "pt"),
          legend.margin = margin(0, 0, 0, 0))
  excluded <- unlist(definitions$site_selection$representativeness_exclude)
  excluded_text <- if (length(excluded) > 0) {
    str_c(" (without ", str_flatten_comma(str_to_lower(coalesce(
      variables$short[match(excluded, variables$name)], excluded)),
                                          " and "),
          ": the slope aspect averaged over a hexagon is close to 0 everywhere, so tiny ",
          "differences would read as many standard deviations)")
  } else ""
  plot_represent <- (plot_capture | plot_sites) +
    plot_layout(widths = c(1, 1.2)) +
    plot_annotation(
      title = str_glue("How well do the final strata and their sites represent the arable land of Germany? ({scenario_name})"),
      subtitle = str_glue(
        "Left: of all the differences between the hexagons (variance) in the site properties and ",
        "in the crop mix, the share that lies between the strata, as in the scorecard; compact map ",
        "regions of the same number (k-means on the coordinates) as a baseline. Right: the typical ",
        "sites (rank 1 of the candidates) taken as a sample of Germany: the mean of each site ",
        "property (normal scores) and crop share over them, each site weighted by the arable share ",
        "of its stratum, and how far it lies from the German mean, against as many hexagons drawn ",
        "at random by arable land{excluded_text}."
      ),
      caption = selection_caption,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/10_site_selection/selection-representativeness_{scenario_name}.png"),
            plot_represent, width = 16, height = 4.5 + 0.24 * nrow(sites), dpi = 300,
            bg = "white")

  # 3. the candidates as typical sites: which site pulls the mean of the
  # typical sites away from Germany, and would another candidate of its
  # stratum do better
  candidate_sites <- read_csv(representativeness[4], show_col_types = FALSE,
                              col_types = cols(selection_stratum = col_character(),
                                               .default = col_guess()))
  random_mean <- set_names(sites$random_abs_difference_sd, sites$variable)
  strip <- \(stratum, weight) str_c(stratum, " (weight ", percent(weight), ")")
  candidate_data <- candidate_sites |>
    mutate(strip = fct_reorder(strip(selection_stratum, weight), selection_stratum,
                               .fun = first),
           column = if_else(rank == 1, "1 typical", as.character(rank)),
           kind = factor(kind, levels = c("site", "crop"),
                         labels = c("Site properties", "Crops")),
           # rows as in the representativeness plot: the farthest at the top
           label = factor(label, levels = rev(levels(sites_data$label))))
  swaps <- candidate_data |>
    summarise(closer = sum(abs(typical_difference_sd_if_chosen) <= random_mean[variable],
                           na.rm = TRUE),
              .by = c(strip, column, rank, selection_stratum))
  plot_swaps <- swaps |>
    ggplot(aes(column, closer)) +
    geom_col(aes(fill = if_else(rank == 1, colours[selection_stratum], "grey75")),
             width = 0.7) +
    geom_text(aes(label = closer), vjust = -0.3, size = 2.8, colour = "grey20") +
    geom_hline(yintercept = n_closer, linetype = "dashed", linewidth = 0.3,
               colour = "grey30") +
    scale_fill_identity() +
    scale_y_continuous(limits = c(0, nrow(sites) * 1.15), expand = expansion(0)) +
    facet_grid(. ~ strip, scales = "free_x", space = "free_x") +
    labs(x = NULL, y = NULL,
         title = str_glue(
           "If this candidate were the typical site of its stratum: properties and crops ",
           "(of {nrow(sites)}) on which the typical sites are closer to Germany than random")) +
    theme_charts() +
    theme(panel.grid.major.x = element_blank(), axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(), plot.title = element_text(size = rel(0.85)),
          strip.text = element_text(face = "bold"))
  plot_cells <- candidate_data |>
    ggplot(aes(column, label, fill = pmax(pmin(difference_sd, 2), -2))) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_tile(data = candidate_data |> filter(rank == 1), fill = NA, colour = "grey10",
              linewidth = 0.35) +
    geom_text(aes(label = scales::label_number(accuracy = 0.1, style_negative = "minus")(
                    difference_sd),
                  colour = abs(difference_sd) > 1.2),
              size = 2.3, show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
    scico::scale_fill_scico(palette = "vik", limits = c(-2, 2), breaks = c(-2, -1, 0, 1, 2),
                            labels = c("\u2264 \u22122", "\u22121", "0", "1", "\u2265 2"),
                            name = "Hexagon against\nGermany (SD)") +
    facet_grid(kind ~ strip, scales = "free", space = "free") +
    labs(x = "Candidate (rank in its stratum: 1 the typical hexagon, the closest to the centre)",
         y = NULL,
         title = str_glue(
           "Each candidate against the German mean, in standard deviations of the hexagons; ",
           "framed: the typical sites (rows as in the representativeness plot, the farthest ",
           "on top)")) +
    theme_charts() +
    theme(panel.grid = element_blank(), plot.title = element_text(size = rel(0.85)),
          strip.text.x = element_text(face = "bold"),
          strip.text.y = element_text(face = "bold", angle = 0, hjust = 0),
          legend.position = "right")
  plot_candidates <- (plot_swaps / plot_cells) +
    plot_layout(heights = c(3, nrow(sites))) +
    plot_annotation(
      title = str_glue("Which site pulls the typical sites away from Germany, and would another candidate do better? ({scenario_name})"),
      subtitle = str_glue(
        "The mean of the typical sites weights each by the arable share of its stratum (weight), ",
        "so a site of a large stratum far from Germany pulls the mean most. Below: each ",
        "candidate's hexagon against the German mean (site properties as normal scores, crops ",
        "as shares). Above: how many of the {nrow(sites)} properties and crops would be closer ",
        "to Germany than the mean of {n_random} random draws (dashed: the typical sites, ",
        "{n_closer}) if this candidate replaced the typical site of its stratum, the other ",
        "strata kept. Lower ranks lie farther from the centre of their stratum: a better ",
        "sample of Germany can cost typicality for the stratum."
      ),
      caption = selection_caption,
      theme = theme_charts()
    )
  save_plot(str_glue("plots/10_site_selection/selection-candidates_{scenario_name}.png"),
            plot_candidates, width = 4.5 + 0.55 * n_distinct(candidate_data$hex),
            height = 4 + 0.24 * nrow(sites) + 2.5, dpi = 300, bg = "white")
}
