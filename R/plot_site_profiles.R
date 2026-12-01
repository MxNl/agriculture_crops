# Plots of the site profiles of R/site_profiles.R (target
# plots_site_profiles; returns the paths of the plots):
#
# - plots/site_profiles_shift.png: crops x site variables, the shift of the
#   crop's median from the median of all arable land
# - plots/site_profiles_deciles_<group>.png: per variable the selection ratio
#   of each crop in the ten classes of the variable on all arable land
# - plots/site_profiles_<variable>.png: per categorical variable (soil type,
#   groundwater class) the selection ratio per class

# selection ratio scale: log2, symmetric (0.5 and 2 equally far from 1)
scale_fill_ratio <- function(definitions, ...) {
  scale_fill_gradientn(
    colours = scico::scico(256, palette = definitions$field_palette_ratio),
    trans = "log2",
    limits = c(1 / 4, 4),
    breaks = c(1 / 4, 1 / 2, 1, 2, 4),
    labels = c("\u00BC", "\u00BD", "1", "2", "4"),
    oob = scales::squish,
    na.value = "grey95",
    ...
  )
}

# crops by area (weight of the profiles) as factor labels with a square in
# their legend colour (marquee), largest first
crop_labels <- function(weights) {
  weights |>
    summarise(weight = max(weight), .by = value) |>
    left_join(legend |> select(value, class, colour), by = "value") |>
    arrange(desc(weight)) |>
    mutate(crop_label = fct_inorder(str_c("{", colour, " \u25A0} ", class)))
}

plot_site_profiles <- function(site_profiles, variables, category_labels, definitions,
                               legend_file) {
  use_context(definitions, legend_file)
  start_plot_log()

  profiles <- arrow::read_parquet(site_profiles[1])
  deciles <- arrow::read_parquet(site_profiles[2])
  categories <- arrow::read_parquet(site_profiles[3])

  caption_site <- str_c(
    "Data: DLR CropTypes V02 (Asam et al. 2022; Gessner et al. 2025), BGR (B\u00DCK200/250, H\u00DCK250, SQR1000), ",
    "SoilGrids 2.0 (ISRIC), DWD, Hengl & Parente (2021), KIT."
  )
  sample_text <- str_glue(
    "{scales::label_comma()(definitions$site_sample_n)} random arable 10 m ",
    "pixels, each weighted by its years with the crop ",
    "({min(years)}\u2013{max(years)})"
  )

  # crops by area (weight), with a square in their legend colour (marquee)
  crops <- crop_labels(profiles)
  crop_levels <- rev(levels(crops$crop_label))
  add_crop <- \(d) {
    d |>
      left_join(crops |> select(value, crop_label), by = "value") |>
      mutate(crop_label = factor(crop_label, levels = crop_levels))
  }
  element_crops <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )
  group_levels <- c("soil", "terrain", "climate", "hydrology")
  variable_info <- variables |>
    # numeric variables with a profile (sparse ones are left out)
    filter(type == "numeric", name %in% profiles$variable) |>
    mutate(group = factor(group, levels = group_levels))

  scale_ratio <- \(...) scale_fill_ratio(definitions, ...)

  # 1. shift of the median -------------------------------------------------------
  shift <- profiles |>
    add_crop() |>
    left_join(variable_info |> select(variable = name, label, group), by = "variable") |>
    mutate(label = factor(label, levels = variable_info$label))

  plot_shift <- shift |>
    ggplot(aes(label, crop_label, fill = shift)) +
    geom_tile(colour = "white", linewidth = 0.6) +
    geom_text(
      aes(label = scales::label_number(accuracy = 0.1, style_positive = "plus")(shift)),
      size = 2.9, colour = "grey15"
    ) +
    scale_fill_gradientn(
      colours = scico::scico(256, palette = definitions$field_palette_ratio),
      limits = c(-1, 1),
      oob = scales::squish,
      name = "Shift of the median\n(IQRs of all arable land)"
    ) +
    scale_x_discrete(position = "top") +
    facet_grid(cols = vars(group), scales = "free_x", space = "free_x") +
    labs(
      title = "Where are the crops grown?",
      subtitle = str_glue(
        "Median of each site property where a crop grows, compared with all ",
        "arable land: difference of the medians in interquartile ranges (IQR) ",
        "of all arable land; +1 = one IQR higher. {sample_text}."
      ),
      caption = caption_site,
      x = NULL,
      y = NULL
    ) +
    theme_charts() +
    theme(
      panel.grid = element_blank(),
      axis.text.y.left = element_crops,
      axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.title.position = "top"
    )
  save_plot("plots/site_profiles_shift.png", plot_shift,
            width = 5 + 0.42 * nrow(variable_info), height = 12, dpi = 300, bg = "white")

  # 2. selection ratios per decile, one plot per group -------------------------------
  for (g in group_levels) {
    vars_g <- variable_info |> filter(group == g)
    if (nrow(vars_g) == 0) next
    # at most six panels per row
    n_col <- min(6, nrow(vars_g))
    n_row <- ceiling(nrow(vars_g) / n_col)
    d <- deciles |>
      filter(variable %in% vars_g$name) |>
      add_crop() |>
      left_join(vars_g |> select(variable = name, label), by = "variable") |>
      group_by(variable) |>
      # strip: the variable and the medians of its lowest and highest class
      mutate(strip = str_c(
        str_wrap(label, 24), "\n", signif(min(position), 3), " \u2192 ", signif(max(position), 3)
      )) |>
      ungroup() |>
      mutate(strip = factor(strip, levels = unique(strip[order(match(variable, vars_g$name))])))

    plot_deciles <- d |>
      ggplot(aes(class, crop_label, fill = ratio)) +
      geom_tile(colour = "white", linewidth = 0.3) +
      scale_ratio(name = "Selection ratio\n(1 = as on all arable land)") +
      scale_x_continuous(breaks = c(1, 10), labels = c("low", "high"), expand = expansion(0)) +
      facet_wrap(~strip, ncol = n_col) +
      labs(
        title = str_glue("Where are the crops grown? {str_to_sentence(g)}"),
        subtitle = str_glue(
          "Each site property split into ten classes of equal area on all ",
          "arable land (low to high); colour: how often a crop is grown in ",
          "a class compared with all arable land (2 = twice as often). ",
          "{sample_text}."
        ),
        caption = caption_site,
        x = NULL,
        y = NULL
      ) +
      theme_charts() +
      theme(
        panel.grid = element_blank(),
        axis.text.y.left = element_crops,
        strip.text = element_text(face = "bold", size = rel(0.85)),
        legend.position = "bottom",
        legend.key.width = unit(2.5, "cm"),
        legend.title.position = "top"
      )
    save_plot(
      str_glue("plots/site_profiles_deciles_{g}.png"), plot_deciles,
      width = 4 + 2.6 * n_col, height = 3 + 7 * n_row, dpi = 300, bg = "white"
    )
  }

  # 3. categorical variables, one plot each --------------------------------------------
  for (var in unique(categories$variable)) {
    info <- variables |> filter(name == var)
    d <- categories |>
      filter(variable == var) |>
      add_crop() |>
      # crops largest first from the left
      mutate(crop_label = fct_rev(crop_label)) |>
      left_join(category_labels |> filter(variable == var) |> select(class, label),
                by = "class") |>
      mutate(class_label = str_trunc(coalesce(label, class), 60))
    class_order <- d |>
      distinct(class_label, base_share) |>
      arrange(base_share) |>
      pull(class_label)

    plot_classes <- d |>
      mutate(class_label = factor(class_label, levels = class_order)) |>
      ggplot(aes(crop_label, class_label, fill = ratio)) +
      geom_tile(colour = "white", linewidth = 0.4) +
      scale_ratio(name = "Selection ratio\n(1 = as on all arable land)") +
      scale_x_discrete(position = "top") +
      labs(
        title = str_glue("Where are the crops grown? {info$label}"),
        subtitle = str_glue(
          "Classes with \u2265 0.5% of the arable land, largest at the top; ",
          "colour: how often a crop is grown in a class compared with all ",
          "arable land. {sample_text}."
        ),
        caption = caption_site,
        x = NULL,
        y = NULL
      ) +
      theme_charts() +
      theme(
        panel.grid = element_blank(),
        axis.text.x.top = marquee::element_marquee(
          angle = 90, hjust = 0, style = marquee::classic_style(margin = marquee::trbl(0))
        ),
        axis.text.y = element_text(size = rel(0.75)),
        legend.position = "bottom",
        legend.key.width = unit(2.5, "cm"),
        legend.title.position = "top"
      )
    save_plot(str_glue("plots/site_profiles_{var}.png"), plot_classes, width = 16,
              height = 4 + 0.32 * length(class_order), dpi = 300, bg = "white")
  }

  logged_plots()
}
