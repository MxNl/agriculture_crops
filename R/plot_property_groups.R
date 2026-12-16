# Groups of correlated site properties and the property that stands for each
# (target plots_property_groups; groups from R/site_overview.R and
# R/site_models.R):
#
# - plots/06_site_profiles/site_property_groups.png: two trees of the
#   numeric properties (complete linkage on 1 - |Spearman r|, as in
#   variable_groups()), left the overview (all numeric properties, groups at
#   |r| >= site_redundancy_r, one property per group ranked per crop and
#   used for the site regions), right the model predictors (the model
#   candidates, groups at |r| >= site_model_redundancy_r, one predictor per
#   group); the property that stands for a group in bold

plot_property_groups <- function(site_table, site_importance, model_data, variables,
                                 definitions, legend_file) {
  use_context(definitions, legend_file)
  start_plot_log()
  table <- arrow::read_parquet(site_table)
  info <- variables |> select(variable = name, short, theme = group, source)
  label_marquee <- marquee::element_marquee(
    hjust = 1, style = marquee::classic_style(align = "right", margin = marquee::trbl(0))
  )

  # one tree: groups (variable, representative), the |r| of the cut
  tree_panel <- \(groups, r_min, title) {
    r <- variable_correlation(table, groups$variable, definitions$site_sample_seed)
    hc <- variable_tree(r)
    cut <- cutree(hc, h = 1 - r_min)
    leaves <- tibble(variable = hc$labels[hc$order], y = seq_along(hc$order)) |>
      mutate(group = cut[variable]) |>
      left_join(groups |> select(variable, representative), by = "variable") |>
      left_join(info, by = "variable") |>
      mutate(
        short = coalesce(short, variable),
        # the property that stands for its group in bold, the non-site
        # drivers grey (ranked, but not in the site scores or the models)
        text = if_else(variable == representative, str_c("**", short, "**"), short),
        label = case_when(
          source == "driver" ~ str_c("{#8C8C8C ", text, "}"),
          .default = str_c("{", site_group_colours[theme], " \u25A0} ", text)
        )
      )
    # groups of more than one property shaded, alternately
    bands <- leaves |>
      summarise(ymin = min(y) - 0.5, ymax = max(y) + 0.5, n = n(), .by = group) |>
      arrange(ymin) |>
      filter(n > 1) |>
      mutate(fill = rep_len(c("grey88", "grey94"), n()))
    segments <- dendro_segments(hc)
    ggplot() +
      geom_rect(aes(xmin = 1, xmax = r_min, ymin = ymin, ymax = ymax, fill = fill),
                data = bands) +
      geom_segment(aes(x = 1 - y, xend = 1 - yend, y = x, yend = xend), data = segments,
                   colour = "grey25", linewidth = 0.35) +
      geom_vline(xintercept = r_min, linetype = "dashed", colour = "grey30") +
      annotate("text", x = r_min, y = nrow(leaves) + 1, label = str_c("|r| = ", r_min),
               hjust = -0.1, vjust = 0, size = 3.2, colour = "grey20") +
      scale_fill_identity() +
      scale_x_reverse(limits = c(1, 0), breaks = seq(1, 0, -0.2), expand = expansion(0)) +
      scale_y_continuous(breaks = leaves$y, labels = leaves$label,
                         expand = expansion(add = c(0.6, 1.8))) +
      labs(x = "Spearman |r| at which the properties join", y = NULL, title = title,
           subtitle = str_glue("{nrow(leaves)} properties in {n_distinct(cut)} groups")) +
      theme_charts() +
      theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
            axis.text.y.left = label_marquee,
            plot.title = element_text(size = rel(0.95), face = "bold"))
  }

  overview <- arrow::read_parquet(site_importance[2]) |>
    filter(str_starts(group, "g"))
  models <- arrow::read_parquet(model_data[2])
  panel_overview <- tree_panel(
    overview, definitions$site_redundancy_r,
    "Overview: ranking of the properties per crop, site regions"
  )
  panel_models <- tree_panel(
    models, definitions$site_model_redundancy_r,
    "Models of the crop locations: predictors"
  )
  n_leaves <- max(nrow(overview), nrow(models))
  plot <- (panel_overview | panel_models) +
    plot_annotation(
      title = "Which site properties go together? Groups of correlated properties",
      subtitle = str_c(
        "Correlation of the numeric properties on the arable sample points (Spearman, ",
        "200,000 sample points). Properties join where the tree branches meet; a cut at the dashed ",
        "line gives the groups (shaded): every pair in a group correlates at least that ",
        "strongly. In bold the property that stands for its group: the one that distinguishes ",
        "the crops most on average (right: the only one of its group used as a predictor, as ",
        "correlated predictors split their joint effect into opposite curves). Left the ",
        "overview with a loose cut, right the model predictors with a strict one", if (length(definitions$site_model_exclude) > 0) {
          str_c(" and without ", str_flatten_comma(as.character(definitions$site_model_exclude)))
        } else "",
        "; grey: non-site drivers (ranked in the overview, not in the models)."
      ),
      caption = str_c(
        "Data: BGR (B\u00DCK200/250, H\u00DCK250, SQR1000), SoilGrids 2.0 (ISRIC), DWD, ",
        "Hengl & Parente (2021), KIT."
      ),
      theme = theme_charts()
    )
  save_plot("plots/06_site_profiles/site_property_groups.png", plot, width = 18,
            height = 4 + 0.27 * n_leaves, dpi = 300, bg = "white")
  logged_plots()
}
