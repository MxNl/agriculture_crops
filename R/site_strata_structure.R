# How the strata of a scenario relate to each other (target
# plots_strata_structure): distances, variance and separation in the
# feature space of the clustering (R/site_strata.R)
#
# - plots/09_strata/strata-structure_<scenario>.png:
#   1. tree of the strata: the Ward merges above the chosen k (neighbouring
#      strata merge low in the tree and are candidates for merging)
#   2. distances between the stratum centres, and on the diagonal the
#      spread of each stratum (mean distance of its hexagons to its centre)
#   3. the hexagons on the first two principal components, with the centres
#   4. silhouette widths of the hexagons per stratum (< 0: the hexagon is
#      closer on average to another stratum)
#   5. what separates the strata: each feature's share of the variance
#      between the strata, and the share of its own variance that lies
#      between the strata (R^2)

# segments of a dendrogram (hclust) for ggplot, the leaves at y = 0
dendrogram_segments <- function(tree) {
  n <- length(tree$order)
  leaf_x <- set_names(seq_len(n), tree$order)
  node_x <- numeric(n - 1)
  position <- \(i) if (i < 0) leaf_x[as.character(-i)] else node_x[i]
  height <- \(i) if (i < 0) 0 else tree$height[i]
  map(seq_len(n - 1), \(m) {
    a <- tree$merge[m, 1]
    b <- tree$merge[m, 2]
    xa <- position(a)
    xb <- position(b)
    node_x[m] <<- (xa + xb) / 2
    tibble(x = c(xa, xb, xa), xend = c(xa, xb, xb), y = c(height(a), height(b), tree$height[m]),
           yend = rep(tree$height[m], 3))
  }) |>
    list_rbind()
}

plot_strata_structure <- function(site_strata, scenarios, variables, definitions, legend_file,
                                  states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  palette <- scenario_colours(site_strata, scenarios)
  map(seq_len(nrow(scenarios)), \(i) {
    name <- scenarios$name[i]
    paths <- site_strata[str_detect(site_strata, str_c("/", name, "/"))]
    plot_strata_structure_scenario(paths, scenarios[i, ], strata_palette(palette, name), variables,
                                   definitions)
  })
  logged_plots()
}

plot_strata_structure_scenario <- function(paths, scenario, colours, variables, definitions) {
  path <- \(part) paths[str_detect(paths, str_c("strata_", part, "\\.parquet$"))]
  hexagons <- arrow::read_parquet(path("hexagons"))
  features <- arrow::read_parquet(path("features"))
  medoids <- arrow::read_parquet(path("medoids"))
  strata <- strata_names(paths, variables)
  stratum <- hexagons$stratum[match(features$hex, hexagons$hex)]
  x <- as.matrix(features |> select(-hex))
  k <- max(stratum)
  n <- tabulate(stratum, k)
  centres <- apply(x, 2, \(v) tapply(v, stratum, mean))
  strata_axis <- str_c("{", colours, " \u25A0} ", seq_len(k))
  axis_marquee <- \(hjust) marquee::element_marquee(
    hjust = hjust, style = marquee::classic_style(align = "center", margin = marquee::trbl(0))
  )

  # 1. tree of the strata: Ward on the centres with their sizes reproduces
  # the merges of the full tree above the cut
  # (sandy and loamy apart: the two classes merge last; their merge drawn just
  # above the highest merge within the classes, not to scale)
  texture <- hexagons |> summarise(texture = first(texture), .by = stratum) |> arrange(stratum)
  apart <- "texture" %in% names(hexagons) && !all(is.na(texture$texture))
  centres_tree <- centres
  if (apart) {
    centres_tree <- cbind(centres, 4 * max(dist(centres)) * (texture$texture == "sandy"))
  }
  tree <- hclust(dist(centres_tree), method = "ward.D2", members = n)
  if (apart && k > 2) {
    tree$height[k - 1] <- 1.25 * max(tree$height[-(k - 1)])
  }
  segments <- dendrogram_segments(tree)
  leaves <- tibble(stratum = tree$order, x = seq_len(k))
  plot_tree <- ggplot() +
    geom_segment(aes(x, y, xend = xend, yend = yend), data = segments, colour = "grey30") +
    geom_point(aes(x, 0, colour = factor(stratum)), data = leaves, size = 6, show.legend = FALSE) +
    geom_text(aes(x, 0, label = stratum), data = leaves, size = 3, fontface = "bold",
              colour = "white") +
    scale_colour_manual(values = colours) +
    scale_x_continuous(breaks = NULL) +
    labs(x = NULL, y = "Ward merge height",
         title = if (apart) {
           "Tree of the strata: low merges = similar strata (top: sandy and loamy apart, not to scale)"
         } else {
           "Tree of the strata: low merges = similar strata"
         }) +
    theme_charts() +
    theme(plot.title = element_text(size = rel(0.9)))

  # 2. distances between the centres; diagonal: spread of the stratum
  between <- as.matrix(dist(centres))
  spread <- medoids$spread[order(medoids$stratum)]
  distances <- expand_grid(a = seq_len(k), b = seq_len(k)) |>
    mutate(
      distance = between[cbind(a, b)],
      diagonal = a == b,
      distance = if_else(diagonal, spread[a], distance),
      a = factor(strata_axis[a], levels = strata_axis[tree$order]),
      b = factor(strata_axis[b], levels = rev(strata_axis[tree$order]))
    )
  plot_distance <- distances |>
    ggplot(aes(a, b)) +
    geom_tile(aes(fill = if_else(diagonal, NA, distance)), colour = "white", linewidth = 0.4) +
    geom_tile(data = distances |> filter(diagonal), fill = "grey92", colour = "white") +
    geom_text(aes(label = scales::label_number(accuracy = 0.01)(distance),
                  fontface = if_else(diagonal, "italic", "plain")), size = 2.6) +
    scale_fill_gradientn(colours = scico::scico(256, palette = "lapaz", direction = -1, end = 0.9),
                         na.value = "grey92", name = "Distance of\nthe centres") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL,
         title = "Distances between the strata (diagonal, italic: spread within)") +
    theme_charts() +
    theme(panel.grid = element_blank(), axis.text.x.top = axis_marquee(0.5),
          axis.text.y.left = axis_marquee(1), plot.title = element_text(size = rel(0.9)))

  # 3. principal components
  pca <- prcomp(x, center = TRUE, scale. = FALSE)
  pc_share <- pca$sdev^2 / sum(pca$sdev^2)
  scores <- tibble(pc1 = pca$x[, 1], pc2 = pca$x[, 2], stratum = stratum)
  centre_scores <- scores |> summarise(pc1 = mean(pc1), pc2 = mean(pc2), .by = stratum)
  plot_pca <- scores |>
    ggplot(aes(pc1, pc2, colour = factor(stratum))) +
    geom_point(size = 0.7, alpha = 0.6, show.legend = FALSE) +
    geom_point(data = centre_scores, size = 6, show.legend = FALSE) +
    geom_text(aes(label = stratum), data = centre_scores, size = 3, fontface = "bold",
              colour = "white") +
    scale_colour_manual(values = colours) +
    labs(x = str_glue("PC 1 ({scales::label_percent(accuracy = 1)(pc_share[1])})"),
         y = str_glue("PC 2 ({scales::label_percent(accuracy = 1)(pc_share[2])})"),
         title = str_glue("The hexagons ({definitions$site_strata_hex_km2} km\u00B2) on the first two principal components")) +
    theme_charts() +
    theme(plot.title = element_text(size = rel(0.9)))

  # 4. silhouette widths per stratum
  silhouette <- tibble(stratum = stratum, s = silhouette_widths(as.matrix(dist(x)), stratum))
  negative <- silhouette |> summarise(negative = mean(s < 0), mean = mean(s), .by = stratum)
  plot_silhouette <- silhouette |>
    mutate(axis = factor(strata_axis[stratum], levels = rev(strata_axis))) |>
    ggplot(aes(s, axis, fill = factor(stratum))) +
    geom_vline(xintercept = 0, colour = "grey50", linetype = "dashed") +
    geom_violin(colour = NA, alpha = 0.8, scale = "width", show.legend = FALSE) +
    geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white", colour = "grey30") +
    geom_text(aes(x = max(silhouette$s) + 0.05, y = axis, label = str_c(
      scales::label_percent(accuracy = 1)(negative), " < 0"
    )), data = negative |> mutate(axis = factor(strata_axis[stratum], levels = rev(strata_axis))),
    hjust = 0, size = 2.8, inherit.aes = FALSE) +
    scale_fill_manual(values = colours) +
    scale_x_continuous(expand = expansion(mult = c(0.02, 0.18))) +
    labs(x = "Silhouette width of the hexagons (< 0: closer to another stratum)", y = NULL,
         title = "How clearly the hexagons belong to their stratum") +
    theme_charts() +
    theme(axis.text.y.left = axis_marquee(1), plot.title = element_text(size = rel(0.9)))

  # 5. what separates the strata: per feature its share of the between-
  # strata sum of squares and its own R^2
  centre_rows <- centres[as.character(stratum), , drop = FALSE]
  total_ss <- colSums(scale(x, scale = FALSE)^2)
  between_ss <- colSums(sweep(centre_rows, 2, colMeans(x))^2)
  crop_names <- legend |> select(value, class)
  separation <- tibble(feature = colnames(x), between = between_ss,
                       r2 = between_ss / pmax(total_ss, 1e-12)) |>
    filter(total_ss > 1e-12) |>
    mutate(
      share = between / sum(between),
      block = if_else(str_starts(feature, "site:"), "Site property", "Crop share"),
      id = str_remove(feature, "^(site|crop):"),
      label = if_else(
        block == "Site property",
        coalesce(variables$short[match(id, variables$name)], id),
        crop_names$class[match(id, as.character(crop_names$value))]
      )
    ) |>
    slice_max(share, n = 20) |>
    mutate(label = fct_reorder(label, share))
  plot_separation <- separation |>
    ggplot(aes(share, label, fill = block)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = str_c("R\u00B2 ", scales::label_number(accuracy = 0.01)(r2))),
              hjust = -0.1, size = 2.6, colour = "grey30") +
    scale_fill_manual(values = c(`Site property` = "#8C6D31", `Crop share` = "#59A14F"),
                      name = NULL) +
    scale_x_continuous(labels = scales::label_percent(),
                       expand = expansion(mult = c(0, 0.2))) +
    labs(x = "Share of the variance between the strata", y = NULL,
         title = "What separates the strata (R\u00B2: share of the feature's variance between them)") +
    theme_charts() +
    theme(legend.position = "top", plot.title = element_text(size = rel(0.9)))

  explained <- sum(between_ss) / sum(total_ss)
  plot <- ((plot_tree | plot_distance | plot_pca) + plot_layout(widths = c(1, 1.1, 1))) /
    ((plot_silhouette | plot_separation) + plot_layout(widths = c(1, 1.1))) +
    plot_layout(heights = c(1, 1)) +
    plot_annotation(
      title = str_glue("How the strata relate to each other ({scenario$name})"),
      subtitle = str_glue(
        "Feature space of the clustering (site properties weighted by importance",
        "{if (scenario$crop_weight > 0) str_c(', crop mix ', scales::label_percent()(scenario$crop_weight), ' of the weight') else ''}",
        "{if ((scenario$pesticide_weight %||% 0) > 0) str_c(', pesticide load ', scales::label_percent()(scenario$pesticide_weight)) else ''}",
        "). The strata hold ",
        "{scales::label_percent(accuracy = 1)(explained)} of the variance between them; mean ",
        "silhouette width {scales::label_number(accuracy = 0.01)(mean(silhouette$s))}. ",
        "Strata that merge low in the tree, have close centres and many hexagons with a ",
        "negative silhouette are hard to tell apart and candidates for merging."
      ),
      caption = str_c(
        "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), BGR, SoilGrids 2.0 ",
        "(ISRIC), DWD, Hengl & Parente (2021), KIT."
      ),
      theme = theme_charts()
    )
  save_plot(str_glue("plots/09_strata/strata-structure_{scenario$name}.png"), plot,
            width = 22, height = 14, dpi = 300, bg = "white")
}
