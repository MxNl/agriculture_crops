# Pesticide intensity of the crops from the JKI PAPA surveys (Panel
# Pflanzenschutzmittel-Anwendungen), for the strata scenarios with a
# pesticide load (targets papa_files, pesticide_intensity; ADR 26).
#
# PAPA: per crop, year and active substance the amount applied in Germany
# (Schaetzwert, extrapolated from the panel farms; taken as kg of active
# substance per year). The data are confidential: they are read from the
# share (papa_root, set in definitions.local.yml) and only the intensity per
# crop (kg/ha) is written to results.
#
# - papa_rdata: the crops of the R data file (one tibble: Wirkstoffname,
#   Schaetzwert, ..., kultur, jahr, gruppe)
# - papa_potatoes: folder of the potato tables, one per group and year
#   ("Anwendungsmengen <group> (Kartoffeln <year>).xlsx/.xls"; Wirkstoffname,
#   Schaetzwert, ...)
#
# Intensity = amount / DLR area of the crop in the same year (kg/ha), per
# group (herbicides, fungicides, insecticides, growth regulators;
# pheromones left out: their mass says nothing about the chemical
# pressure), mean over the years in both PAPA and the DLR maps. Crops
# without PAPA data take the intensity of a similar crop (papa_proxies);
# crops in neither get none (0), e.g. forage and legumes.
#
# - results/pesticides/pesticide_intensity.csv: value, crop, source (PAPA
#   crop or proxy), group, kg_ha, years

# the PAPA group of a group name (also the misspellings of the files);
# NA: left out
papa_group <- function(x) {
  case_when(
    str_detect(x, "^Herb") ~ "herbicides",
    str_detect(x, "^Fung") ~ "fungicides",
    str_detect(x, "^Insekt|^Mollusk") ~ "insecticides",
    str_detect(x, "^Wachstum") ~ "growth_regulators",
    .default = NA_character_
  )
}

# the input files on the share (format = "file": the targets rerun when the
# files change)
papa_input_files <- function(definitions) {
  root <- definitions$papa_root
  rdata <- file.path(root, definitions$papa_rdata)
  potatoes <- list.files(file.path(root, definitions$papa_potatoes),
                         "^Anwendungsmengen .*\\.xlsx?$", full.names = TRUE)
  missing <- c(rdata, file.path(root, definitions$papa_potatoes))[
    !file.exists(c(rdata, file.path(root, definitions$papa_potatoes)))
  ]
  if (length(missing) > 0) {
    stop("PAPA data not found (papa_root in definitions.local.yml): ",
         str_flatten_comma(missing))
  }
  c(rdata, potatoes)
}

# the amounts of the PAPA files: kultur, year, group, kg (sum over the
# active substances)
read_papa <- function(papa_files) {
  rdata <- papa_files[str_detect(papa_files, "\\.[Rr][Dd]ata$")]
  env <- new.env()
  load(rdata, envir = env)
  tables <- keep(as.list(env), \(o) is.data.frame(o) && all(c("kultur", "jahr") %in% names(o)))
  if (length(tables) != 1) stop("PAPA R data: expected one table with kultur and jahr")
  papa <- tables[[1]]
  amounts <- tibble(
    kultur = papa$kultur, year = as.integer(papa$jahr), group = papa$gruppe,
    substance = papa[[1]], kg = as.numeric(papa[[2]])
  )

  # potatoes: group and year from the file name
  tables_potatoes <- papa_files[str_detect(papa_files, "\\.xlsx?$")]
  potatoes <- map(tables_potatoes, \(f) {
    name <- str_match(basename(f), "Anwendungsmengen (.+) \\((\\S+) (\\d{4})\\)")
    t <- readxl::read_excel(f)
    tibble(kultur = name[3], year = as.integer(name[4]), group = name[2],
           substance = t[[1]], kg = suppressWarnings(as.numeric(t[[2]])))
  }) |>
    list_rbind()

  bind_rows(amounts, potatoes) |>
    filter(!is.na(kg), !is.na(substance)) |>
    # the same crop, year and substance in both sources: the R data
    distinct(kultur, year, group, substance, .keep_all = TRUE) |>
    mutate(group = papa_group(group)) |>
    filter(!is.na(group)) |>
    summarise(kg = sum(kg), .by = c(kultur, year, group))
}

# the intensity of each arable crop of the DLR maps (target
# pesticide_intensity)
papa_intensity <- function(papa_files, pixel_counts, definitions, legend_file) {
  use_context(definitions, legend_file)
  amounts <- read_papa(papa_files)
  crops <- unlist(definitions$papa_crops)
  amounts <- amounts |>
    mutate(value = as.integer(crops[enc2utf8(kultur)])) |>
    filter(!is.na(value))
  # DLR area of each crop and year (ha)
  area <- map(pixel_counts, \(f) {
    year <- as.integer(str_extract(basename(f), "\\d{4}"))
    read_csv(f, show_col_types = FALSE) |> transmute(value, year = year, ha = area_km2 * 100)
  }) |>
    list_rbind()

  # per PAPA crop: kg/ha in the years of both, else (no common year) the
  # mean amount over the mean area
  papa <- amounts |>
    left_join(area, by = c("value", "year")) |>
    nest(.by = c(value, group)) |>
    mutate(
      common = map(data, \(d) d |> filter(!is.na(ha))),
      kg_ha = pmap_dbl(list(value, data, common), \(v, d, c) {
        if (nrow(c) > 0) mean(c$kg / c$ha)
        else mean(d$kg) / mean(area$ha[area$value == v])
      }),
      years = map2_chr(data, common, \(d, c) {
        y <- if (nrow(c) > 0) c$year else d$year
        str_c(min(y), "\u2013", max(y))
      })
    ) |>
    select(value, group, kg_ha, years) |>
    mutate(source = "PAPA")
  if (any(!crops %in% papa$value)) {
    message("PAPA: no amounts for ", str_flatten_comma(names(crops)[!crops %in% papa$value]))
  }

  # crops without PAPA data: the intensity of their proxy
  proxies <- unlist(definitions$papa_proxies)
  proxy <- tibble(value = as.integer(names(proxies)), from = as.integer(proxies)) |>
    filter(!value %in% papa$value) |>
    inner_join(papa |> select(from = value, group, kg_ha, years),
               by = "from", relationship = "many-to-many") |>
    left_join(legend |> select(from = value, from_class = class), by = "from") |>
    transmute(value, group, kg_ha, years, source = str_c("proxy: ", from_class))

  intensity <- bind_rows(papa, proxy) |>
    left_join(legend |> select(value, crop = class), by = "value") |>
    select(value, crop, source, group, kg_ha, years) |>
    arrange(value, group)
  dir.create("results/pesticides", showWarnings = FALSE, recursive = TRUE)
  path <- "results/pesticides/pesticide_intensity.csv"
  write_csv(intensity, path)
  path
}

# the pesticide load of the hexagons: per group the sum over the crops of
# the crop share (crop years / arable years) times the crop's intensity
# (kg/ha of arable land and year). crop_sums: hexagon x crop (sum of the
# crop years, columns named by value), base: sum of the arable years
pesticide_load <- function(crop_sums, base, intensity) {
  groups <- sort(unique(intensity$group))
  map(groups, \(g) {
    i <- intensity |> filter(group == g, as.character(value) %in% colnames(crop_sums))
    if (nrow(i) == 0) return(rep(0, length(base)))
    drop(crop_sums[, as.character(i$value), drop = FALSE] %*% i$kg_ha) / base
  }) |>
    set_names(str_c("load_", groups)) |>
    as_tibble()
}

# plots/09_strata/pesticide_intensity.png (target plots_pesticides):
# 1. the intensity of the crops per pesticide group (kg/ha and year;
#    proxies named), 2. the pesticide load of the hexagons per group
#    (kg/ha of arable land and year, from the crops grown there)
plot_pesticides <- function(pesticide_intensity, site_strata, scenarios, definitions,
                            legend_file, states) {
  use_context(definitions, legend_file, states)
  start_plot_log()
  intensity <- read_csv(pesticide_intensity, show_col_types = FALSE)
  group_labels <- c(herbicides = "Herbicides", fungicides = "Fungicides",
                    insecticides = "Insecticides, acaricides, molluscicides",
                    growth_regulators = "Growth regulators")
  group_colours <- c(herbicides = "#8CB369", fungicides = "#4E79A7", insecticides = "#E15759",
                     growth_regulators = "#B07AA1")

  # 1. intensity per crop
  crops <- intensity |>
    summarise(total = sum(kg_ha), source = first(source), years = first(years),
              .by = c(value, crop)) |>
    mutate(label = str_c(crop, if_else(
      source == "PAPA", str_c(" (", years, ")"),
      str_c(" (as ", str_to_lower(str_remove(source, "^proxy: ")), ")")
    )),
           label = fct_reorder(label, total))
  plot_intensity <- intensity |>
    left_join(crops |> select(value, label), by = "value") |>
    mutate(group = factor(group, levels = rev(names(group_labels)))) |>
    ggplot(aes(kg_ha, label, fill = group)) +
    geom_col(width = 0.7) +
    scale_fill_manual(values = group_colours, labels = group_labels, name = NULL,
                      breaks = names(group_labels)) +
    guides(fill = guide_legend(nrow = 2)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Active substance applied (kg/ha of the crop and year)", y = NULL,
         title = "Pesticide intensity of the crops (PAPA)") +
    theme_charts() +
    theme(legend.position = "top", plot.title = element_text(size = rel(0.9)))

  # 2. load of the hexagons (from the first scenario: the same for all)
  path <- site_strata[str_detect(site_strata, str_c("/", scenarios$name[1],
                                                    "/strata_hexagons\\.parquet$"))]
  hexagons <- arrow::read_parquet(path) |>
    select(hex, starts_with("load_")) |>
    pivot_longer(starts_with("load_"), names_to = "group", names_prefix = "load_",
                 values_to = "load") |>
    left_join(site_hexagons(states, definitions$site_strata_hex_km2), by = "hex") |>
    st_as_sf()
  maps <- map(intersect(names(group_labels), unique(hexagons$group)), \(g) {
    hexagons |>
      filter(group == g) |>
      ggplot() +
      geom_sf(aes(fill = load), colour = NA) +
      geom_sf(data = states, fill = NA, colour = "grey40", linewidth = 0.15) +
      scale_fill_gradientn(colours = scico::scico(256, palette = "lajolla", direction = -1),
                           name = "kg/ha") +
      coord_sf(datum = NA) +
      labs(title = group_labels[g]) +
      theme_maps() +
      theme(legend.position = "bottom", legend.key.width = unit(1.2, "cm"),
            legend.title.position = "top", plot.title = element_text(size = rel(0.9)))
  })
  plot <- (plot_intensity | wrap_plots(maps, nrow = 1)) +
    plot_layout(widths = c(1, 2.4)) +
    plot_annotation(
      title = "Pesticide load of the arable land (PAPA)",
      subtitle = str_glue(
        "Left: active substance applied per crop (JKI PAPA, extrapolated for Germany, divided ",
        "by the crop's area in the DLR maps of the same years); crops without PAPA data take ",
        "the intensity of a similar crop (in brackets), forage and legumes none. Right: per ",
        "hexagon of {definitions$site_strata_hex_km2} km\u00B2 the load per hectare of arable ",
        "land, from the crops grown there (shares of the years ",
        "{min(definitions$years)}\u2013{max(definitions$years)}): a national ",
        "intensity per crop, so the maps show where the sprayed crops are, not how farms ",
        "spray differently."
      ),
      caption = "Data: JKI PAPA (Panel Pflanzenschutzmittel-Anwendungen), DLR CropTypes v2.1.",
      theme = theme_charts()
    )
  save_plot("plots/09_strata/pesticide_intensity.png", plot, width = 22, height = 9, dpi = 300,
            bg = "white")
  logged_plots()
}
