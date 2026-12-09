# Shared settings, legend, borders and helpers of the pipeline steps
# (_targets.R). Paths are relative to the project root.

# context of the steps ---------------------------------------------------------

# The steps share the settings, the DLR legend and the state borders as
# global objects (definitions, years, legend, crop_values, arable_values, states,
# borders_states, borders_country, plot_font), as the helpers below use them.
# They come from targets: each step calls use_context() with them first, and
# as its target lists them as arguments, a change of definitions.yml, the
# legend or the borders reruns the step
use_context <- function(definitions, legend_file = NULL, states = NULL) {
  global <- globalenv()
  # GeoTIFFs whose keys define a CRS slightly differently from the EPSG
  # registry (e.g. ETRS89, EPSG:4258): the registry, which also silences
  # GDAL's message about it
  Sys.setenv(GTIFF_SRS_SOURCE = "EPSG")
  terra::setGDALconfig("GTIFF_SRS_SOURCE", "EPSG")
  assign("definitions", definitions, envir = global)
  assign("years", sort(definitions$years), envir = global)

  if (!is.null(legend_file)) {
    legend <- read_legend(legend_file)
    assign("legend", legend, envir = global)
    assign(
      "crop_values",
      legend |> filter(!value %in% non_crop_values) |> pull(value),
      envir = global
    )
    assign(
      "arable_values",
      legend |> filter(!value %in% c(non_crop_values, permanent_crop_values)) |> pull(value),
      envir = global
    )
  }

  if (!is.null(states)) {
    assign("states", states, envir = global)
    assign("borders_states", as_path_data(st_geometry(states)), envir = global)
    assign("borders_country", as_path_data(st_union(states)), envir = global)
  }

  assign("plot_font", use_font(definitions$font %||% "sans"), envir = global)
  invisible()
}

# settings: definitions.yml, with the entries of definitions.local.yml (if
# it exists; not in git, e.g. for the fileshare path) replacing those of the
# same name
path_definitions_local <- "definitions.local.yml"
read_definitions <- function(path, path_local = path_definitions_local) {
  definitions <- yaml::read_yaml(path, fileEncoding = "UTF-8")
  if (file.exists(path_local)) {
    definitions <- modifyList(definitions, yaml::read_yaml(path_local, fileEncoding = "UTF-8"))
  }
  definitions
}

# the settings a long-running step reads: its target reruns only when these
# change, not on every change of definitions.yml (e.g. of plot settings)
pick_settings <- function(definitions, names) definitions[names]

# no data, permanent grassland, fruit trees/woody vegetation, other use
non_crop_values <- c(0L, 83L, 100L, 111L)
# crops that are permanent crops, not arable crops: vineyard, hops
permanent_crop_values <- c(90L, 110L)

caption <- str_c(
  "Data: DLR CropTypes v2.1 (Asam et al. 2022; Gessner et al. 2025), ",
  "CC BY 4.0. Borders: Natural Earth."
)

path_croptypes <- function(year) {
  file.path(
    "data",
    str_glue("CROPTYPES_DE_P1Y_{year}_V021_epsg{definitions$crs_reference}.tif")
  )
}

# legend: class names from the DLR legend file -------------------------------

path_legend <- "cache/croptypes_dlr/LEGEND_CropTypes_v21.txt"

# DLR provides no colours. These follow the JRC EUCROPMAP palette, which uses
# the USDA NASS Cropland Data Layer (CDL) colours; classes without an
# EUCROPMAP counterpart take the CDL colour or a tint of a related class
colours <- tribble(
  ~value, ~colour,
  11L,  "#A57000", # winter wheat (EUCROPMAP common wheat)
  12L,  "#E2007C", # winter barley (EUCROPMAP barley)
  13L,  "#AA007C", # winter rye (EUCROPMAP rye)
  14L,  "#D69EBC", # other winter cereals (EUCROPMAP triticale/other cereals)
  21L,  "#D9B56C", # spring wheat (CDL spring wheat)
  22L,  "#F08FC1", # spring barley (lighter barley, CDL has no split)
  23L,  "#A05989", # spring oat (EUCROPMAP oats)
  30L,  "#FFD300", # maize (EUCROPMAP maize)
  40L,  "#F2A377", # legumes (EUCROPMAP dry pulses)
  41L,  "#267000", # soybeans (EUCROPMAP soya)
  42L,  "#F9CFB4", # lupins (lighter dry pulses)
  50L,  "#DDA50A", # potatoes (EUCROPMAP potatoes)
  60L,  "#A800E2", # sugar beet (EUCROPMAP sugar beet)
  71L,  "#D1FF00", # rapeseed (EUCROPMAP rapeseed)
  72L,  "#FFFF00", # sunflowers (EUCROPMAP sunflower)
  83L,  "#E8FFBF", # permanent grassland (EUCROPMAP grasslands)
  84L,  "#E8BFFF", # forage (EUCROPMAP fodder crops)
  90L,  "#704489", # vineyard (CDL grapes)
  100L, "#93CC93", # fruit trees/woody vegetation (EUCROPMAP woodland incl. permanent crops)
  110L, "#00AF49", # hops (CDL hops)
  111L, "#BFBF7A", # other agricultural use (CDL fallow/idle cropland)
  120L, "#FF6666"  # vegetables/strawberries (CDL misc. vegetables & fruits)
)

# lines look like "11<TAB>Winterweizen<TAB>winter wheat" (one uses a space)
read_legend <- function(path) {
  read_lines(path, skip = 1) |>
    str_trim() |>
    str_match("^(\\d+)\\s+(.+)\\t(.+)$") |>
    as_tibble(.name_repair = ~ c("line", "value", "class_de", "class")) |>
    transmute(value = as.integer(value), class = str_to_sentence(class)) |>
    left_join(colours, by = "value") |>
    # labels on the crop colour: tone-on-tone, a darker shade on light colours
    # and a lighter shade on dark ones
    mutate(
      is_light = farver::decode_colour(
        coalesce(colour, "#FFFFFF"),
        to = "lab"
      )[, "l"] > 60,
      text_colour = if_else(is_light, "black", "white"),
      tone_colour = if_else(
        is_light,
        scales::col_darker(colour, 35),
        scales::col_lighter(colour, 35)
      )
    ) |>
    select(-is_light)
}

# state borders for orientation ----------------------------------------------

# Natural Earth layer (1:10 m, cultural), downloaded into cache/ once.
# ne_download() returns only the file name when it downloads, so the layer is
# always read with ne_load() afterwards
read_naturalearth <- function(type) {
  destdir <- "cache/naturalearth"
  dir.create(destdir, showWarnings = FALSE, recursive = TRUE)
  args <- list(scale = 10, type = type, category = "cultural", destdir = destdir)
  loaded <- try(
    do.call(rnaturalearth::ne_load, c(args, returnclass = "sf")),
    silent = TRUE
  )
  if (inherits(loaded, "try-error")) {
    do.call(rnaturalearth::ne_download, c(args, load = FALSE))
    loaded <- do.call(rnaturalearth::ne_load, c(args, returnclass = "sf"))
  }
  loaded
}

# German states in the reference CRS (a target)
read_states <- function(crs_reference) {
  read_naturalearth("admin_1_states_provinces") |>
    filter(adm0_a3 == "DEU") |>
    st_transform(crs_reference)
}

# geom_raster needs a linear coordinate system, so borders are drawn as paths
as_path_data <- function(x) {
  x |>
    st_cast("MULTILINESTRING") |>
    st_coordinates() |>
    as_tibble() |>
    mutate(group = str_c(L1, L2, sep = "_"))
}

# geom_raster() draws a panel without a warning only if its cells form a
# complete grid: rows for the missing x and y positions (other columns NA,
# drawn transparent with na.value = NA in the fill scale), per group (e.g.
# the facet variable). Coordinates are rounded to 0.01 to remove
# floating-point noise
complete_raster_axes <- function(data, by = character()) {
  add_axes <- function(d, key) {
    d <- d |> mutate(across(c(x, y), \(v) round(v, 2)))
    steps <- \(v) {
      u <- sort(unique(v))
      if (length(u) < 2) return(u)
      round(seq(min(u), max(u), by = min(diff(u))), 2)
    }
    missing_x <- setdiff(steps(d$x), d$x)
    missing_y <- setdiff(steps(d$y), d$y)
    bind_rows(
      d,
      tibble(x = missing_x, y = rep(d$y[1], length(missing_x))),
      tibble(x = rep(d$x[1], length(missing_y)), y = missing_y)
    )
  }
  data |>
    group_by(across(all_of(by))) |>
    group_modify(add_axes) |>
    ungroup()
}

# state and country borders as two thin, light geom_path layers (dark lines
# would be confused with the near-black highlighted crop pixels)
geom_borders <- function() {
  list(
    geom_path(
      aes(X, Y, group = group),
      data = borders_states,
      inherit.aes = FALSE,
      colour = "grey85",
      linewidth = 0.15
    ),
    geom_path(
      aes(X, Y, group = group),
      data = borders_country,
      inherit.aes = FALSE,
      colour = "grey70",
      linewidth = 0.25
    )
  )
}

# pixel counts per class ----------------------------------------------------

path_pixel_counts <- \(year) str_glue("results/croptypes_dlr_{year}_pixel_counts.csv")

# pixel counts per class at full resolution, written to results/ (a target
# per year); returns the path
write_pixel_counts <- function(croptypes_file, year, legend_file) {
  croptypes <- rast(croptypes_file)
  path_counts <- path_pixel_counts(year)
  dir.create("results", showWarnings = FALSE)

  freq(croptypes) |>
    as_tibble() |>
    transmute(value = as.integer(value), count) |>
    left_join(read_legend(legend_file) |> select(value, class), by = "value") |>
    mutate(area_km2 = count * prod(res(croptypes)) / 1e6) |>
    arrange(desc(count)) |>
    write_csv(path_counts)

  path_counts
}

# pixel counts of a year (written by write_pixel_counts()) with the legend
count_classes <- function(year) {
  read_csv(path_pixel_counts(year), show_col_types = FALSE) |>
    select(value, count, area_km2) |>
    left_join(legend, by = "value") |>
    mutate(year = year)
}

# crops ranked by mean area over all years (rank 1 = largest)
rank_crops_overall <- function(counts) {
  counts |>
    filter(value %in% crop_values) |>
    group_by(value, class, colour, text_colour, tone_colour) |>
    summarise(area_km2 = mean(area_km2), .groups = "drop") |>
    mutate(rank = min_rank(desc(area_km2))) |>
    arrange(rank)
}

# plot helpers ---------------------------------------------------------------

# font of all plots (font in definitions.yml), set by use_context(). A font
# that is not installed is downloaded from Google Fonts into cache/fonts/
# (and registered from there in later sessions); without it the system's
# sans-serif font is used
use_font <- function(font) {
  cached <- list.files("cache/fonts", "\\.(ttf|otf)$", full.names = TRUE, recursive = TRUE)
  if (length(cached) > 0) systemfonts::add_fonts(cached)
  dir.create("cache/fonts", showWarnings = FALSE, recursive = TRUE)
  systemfonts::require_font(
    font,
    fallback = "sans", dir = "cache/fonts", error = FALSE, verbose = FALSE
  )
  font
}

# subtitles are marquee markdown (element_subtitle(), below)
theme_maps <- function() {
  theme_void(base_size = 14, base_family = plot_font) +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.4), hjust = 0.5),
      plot.subtitle = element_subtitle(),
      plot.caption = element_text(
        colour = "grey50", size = rel(0.7), margin = margin(t = 14)
      ),
      strip.text = element_text(
        face = "bold", lineheight = 1.1, margin = margin(4, 4, 4, 4)
      ),
      panel.spacing.x = unit(1.5, "lines"),
      plot.margin = margin(10, 15, 10, 15),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# facet strips filled with each crop's legend colour and tone-on-tone text;
# crops must be in facet order and have columns colour and tone_colour.
# With markdown = TRUE the text colour comes from the label's markup (ggh4x
# only accepts plain text elements per strip), see strip_label_markdown()
strip_crops <- function(crops, markdown = FALSE) {
  # outline in the fill colour, i.e. no visible border
  background <- elem_list_rect(fill = crops$colour, colour = crops$colour)

  if (markdown) {
    strip_themed(background_x = background)
  } else {
    strip_themed(
      background_x = background,
      text_x = elem_list_text(colour = crops$tone_colour)
    )
  }
}

# two-line strip label in marquee markdown: bold title, smaller detail line,
# both in the tone colour; a backslash at the end of a line breaks it. Needs
# theme_strip_markdown()
strip_label_markdown <- function(title, detail, tone_colour) {
  str_c(
    # gsub(fixed = TRUE): str_replace_all() would drop the backslash
    "{", tone_colour, " **", gsub("\n", "**\\\n**", title, fixed = TRUE), "**\\\n",
    "{.9 ", detail, "}}"
  )
}

theme_strip_markdown <- function() {
  theme(
    # line height in the style: marquee ignores the element's (default 1.6)
    strip.text = marquee::element_marquee(
      size = 11, margin = margin(4, 4, 4, 4),
      style = marquee::classic_style(
        align = "center", lineheight = 1.15, margin = marquee::trbl(0)
      )
    )
  )
}

# theme of the charts, as in the ranking and rotation charts: centred title
# and subtitle
theme_charts <- function(base_size = 14) {
  theme_minimal(base_size = base_size, base_family = plot_font) +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.4), hjust = 0.5),
      plot.subtitle = element_subtitle(),
      plot.caption = element_text(
        colour = "grey50", size = rel(0.7), margin = margin(t = 18)
      ),
      panel.grid.minor = element_blank(),
      plot.margin = margin(20, 20, 15, 20),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# field boundaries (Fields of the World) --------------------------------------

# harmonised field boundaries, one GeoParquet per state and edition:
# https://source.coop/ftw/harmonized-field-data
url_fields <- "https://data.source.coop/ftw/harmonized-field-data"
dir_fields_raw <- "cache/fields_ftw"

# download a collection, year = NULL for the latest edition. An existing file
# is kept, so delete it to update to a newer edition
download_fields <- function(collection, year = NULL) {
  dir.create(dir_fields_raw, showWarnings = FALSE, recursive = TRUE)
  if (is.null(year)) {
    file <- str_glue("{collection}.parquet")
    url <- str_glue("{url_fields}/{collection}/latest/{file}")
  } else {
    file <- str_glue("{collection}-{year}.parquet")
    url <- str_glue("{url_fields}/{collection}/year={year}/{file}")
  }
  path_raw <- file.path(dir_fields_raw, file)

  if (!file.exists(path_raw)) {
    status <- curl::multi_download(url, path_raw, resume = TRUE, progress = FALSE)
    if (!status$success) {
      stop("Download failed for ", url, ": ", status$error)
    }
  }

  path_raw
}

# all attributes and the geometry of a downloaded collection, in the CRS of
# the source (taken from the GeoParquet metadata)
read_fields_ftw <- function(path_raw) {
  geo <- jsonlite::fromJSON(arrow::open_dataset(path_raw)$metadata$geo)
  fields <- arrow::read_parquet(path_raw, col_select = -bbox)

  st_sf(
    # ids are not unique where a field has sub-fields (Lower Saxony), so the
    # repeats get a suffix: _1, _2, ...
    select(fields, -geometry) |>
      mutate(id = make.unique(as.character(id), sep = "_")),
    geometry = st_as_sfc(
      structure(as.list(fields$geometry), class = "WKB"),
      crs = st_crs(str_c("EPSG:", geo$columns$geometry$crs$id$code))
    )
  )
}

# land use --------------------------------------------------------------------

# each collection codes land use differently; mapped to arable, grassland,
# permanent crops or other (landscape elements, forest, non-agricultural)
land_use_groups <- c("arable", "grassland", "permanent crops", "other")

# x recoded to the names of the arguments whose values contain it, others
# to .default (as dplyr's case_match(), deprecated in dplyr 1.2, whose
# replacement recode_values() older versions lack)
recode_classes <- function(x, ..., .default = NA_character_) {
  classes <- list(...)
  out <- rep(.default, length(x))
  for (class in names(classes)) out[x %in% classes[[class]]] <- class
  out
}

classify_land_use <- function(fields, collection) {
  land_use <- switch(
    collection,
    # HCAT codes: 3301 arable crops, 3302 grassland, 3303 permanent crops
    de_bb = , de_nds = , de_nrw = recode_classes(
      fields$`hcat:code` %/% 1e6,
      arable = 3301, grassland = 3302, `permanent crops` = 3303
    ),
    de_by_block = , de_he = , de_st = recode_classes(
      fields$`crop:name`,
      arable = "Ackerland", grassland = "Dauergr\u00FCnland", `permanent crops` = "Dauerkultur"
    ),
    de_sh = recode_classes(
      fields$hbn,
      arable = "Ackerland", grassland = "Dauergr\u00FCnland", `permanent crops` = "Dauerkulturen"
    ),
    # crop groups of the application; landscape elements and other areas
    # are not fields
    de_sl = recode_classes(
      fields$name,
      grassland = "Dauergr\u00FCnland",
      `permanent crops` = "Dauerkulturen",
      other = c(
        "Greening/Greening-Landschaftselemente", "Sonstige Fl\u00E4chen",
        "Stilllegung/ Aufforstung"
      ),
      .default = "arable"
    ),
    # AL arable, GL grassland, OD fruit, RF vineyards, HO hops
    de_sax = recode_classes(
      fields$FB_BN_KAT,
      arable = "AL", grassland = "GL", `permanent crops` = c("OD", "RF", "HO")
    ),
    de_th = recode_classes(
      fields$bnk,
      arable = "AL", grassland = "GL", `permanent crops` = "DK"
    ),
    # AL arable (AF: agroforestry), GL grassland (ELP: local practice, MO: moor),
    # DK permanent crops
    de_bb_block = case_when(
      str_starts(fields$hbn, "AL") ~ "arable",
      str_starts(fields$hbn, "GL") ~ "grassland",
      fields$hbn == "DK" ~ "permanent crops"
    ),
    de_nds_block = case_when(
      fields$bnk_txt == "Ackerland" ~ "arable",
      str_starts(fields$bnk_txt, "Gr\u00FCnland") ~ "grassland",
      str_starts(fields$bnk_txt, "Dauerkulturen") ~ "permanent crops"
    ),
    stop("No land use mapping for collection ", collection)
  )

  coalesce(land_use, "other")
}

# area (ha) and perimeter (m) in the source CRS if it is projected (UTM zone
# of the state), otherwise in the reference CRS; geometry in the reference CRS
measure_fields <- function(fields) {
  geometry <- st_geometry(fields)
  if (st_is_longlat(geometry)) {
    geometry <- st_transform(geometry, definitions$crs_reference)
  }
  measured <- list(
    area_ha = as.numeric(st_area(geometry)) / 1e4,
    # length of the outline (st_perimeter() would need lwgeom)
    perimeter_m = as.numeric(st_length(st_boundary(geometry))),
    geometry = st_transform(geometry, definitions$crs_reference)
  )
  measured
}

# polygons of a collection that intersect a window (bbox in the reference
# CRS), read via the bbox column without loading the whole file; with land
# use, area (ha) and geometry in the reference CRS
read_fields_window <- function(collection, window) {
  path_raw <- download_fields(collection)
  geo <- jsonlite::fromJSON(arrow::open_dataset(path_raw)$metadata$geo)
  crs_source <- st_crs(str_c("EPSG:", geo$columns$geometry$crs$id$code))
  box <- st_bbox(st_transform(st_geometry(window), crs_source))

  fields <- arrow::open_dataset(path_raw) |>
    filter(
      bbox$xmax >= box[["xmin"]], bbox$xmin <= box[["xmax"]],
      bbox$ymax >= box[["ymin"]], bbox$ymin <= box[["ymax"]]
    ) |>
    select(-bbox) |>
    collect()

  fields <- st_sf(
    select(fields, -geometry),
    geometry = st_as_sfc(
      structure(as.list(fields$geometry), class = "WKB"),
      crs = crs_source
    )
  )
  measured <- measure_fields(fields)

  st_sf(
    land_use = classify_land_use(fields, collection),
    area_ha = measured$area_ha,
    geometry = measured$geometry
  )
}

# text around the plots ------------------------------------------------------

# plot_text in definitions.yml: show title, subtitle and caption, and align
# title and subtitle centre or left. Works on ggplots and on patchworks
# (whose text is in plot_annotation()). With the plot width (inches), marquee
# subtitles (element_subtitle()) are wrapped to the width of the plot within
# its margins, as the whole plot is their cell. Their height is measured
# before the plot is laid out, so a relative width would wrap them into more
# lines than measured
apply_plot_text <- function(plot, width = NULL) {
  settings <- definitions$plot_text %||% list()
  show <- \(x) isTRUE(settings[[x]] %||% TRUE)
  hjust <- if (identical(settings$align, "left")) 0 else 0.5

  # set hjust (and halign of markdown elements) of title and subtitle,
  # keeping the class and all other properties of the elements
  align <- function(theme) {
    marquee <- inherits(theme$plot.subtitle, "element_marquee") && !is.null(width)
    elements <- c("plot.title", "plot.subtitle") |>
      set_names() |>
      map(\(name) {
        element <- theme[[name]]
        if (!inherits(element, "element_text")) element <- element_text()
        element$hjust <- hjust
        if (!is.null(element$halign)) element$halign <- hjust
        element
      })
    if (marquee) {
      plot_margin <- theme$plot.margin %||% theme_grey()$plot.margin
      elements$plot.subtitle$width <- unit(width, "in") - plot_margin[2] - plot_margin[4]
    }
    position <- if (hjust == 0 || marquee) "plot" else "panel"
    theme + do.call(theme_fn, c(elements, list(plot.title.position = position)))
  }
  theme_fn <- ggplot2::theme

  hidden <- c("title", "subtitle", "caption") |> discard(show)

  if (inherits(plot, "patchwork")) {
    annotation <- plot$patches$annotation
    for (x in hidden) annotation[x] <- list(NULL)
    annotation$theme <- align(annotation$theme %||% theme_fn())
    plot$patches$annotation <- annotation
    plot
  } else {
    if (length(hidden) > 0) {
      plot <- plot + do.call(labs, set_names(rep(list(NULL), length(hidden)), hidden))
    }
    plot$theme <- align(plot$theme %||% theme_fn())
    plot
  }
}

# subtitle as marquee markdown (e.g. {#1b7837 **word**} for a coloured word),
# wrapped to the width of the plot instead of str_wrap(); the default of
# theme_maps() and theme_charts(). Aligned as the title (align in
# plot_text); with justify: true as justified text, the last line aligned as
# the title. Further arguments (e.g. margin) go to element_marquee();
# plot.subtitle overrides must use element_subtitle() too, element_text()
# turns the subtitle back into plain text
element_subtitle <- function(margin = ggplot2::margin(t = 6, b = 16), ...) {
  settings <- definitions$plot_text %||% list()
  align <- if (identical(settings$align, "left")) "left" else "center"
  # line height in the style: marquee ignores the element's (default 1.6)
  style <- marquee::classic_style(align = align, lineheight = 1.2, margin = marquee::trbl(0))
  # justified only in the paragraphs: textshaping 1.0.5 crashes (at random)
  # when it justifies an empty string, which marquee passes for the body
  if (isTRUE(settings$justify)) {
    style <- marquee::modify_style(style, "p", align = str_c("justified-", align))
  }
  marquee::element_marquee(
    colour = "grey35",
    # set to the plot width by save_plot()
    width = unit(1, "npc"),
    margin = margin,
    style = style,
    ...
  )
}

# ggsave() with the plot_text settings applied; width in inches. The files
# are recorded, so a plot step can return them (start_plot_log() at its
# start, logged_plots() at its end) for its file target
plot_log <- new.env()
start_plot_log <- function() assign("files", character(), envir = plot_log)
logged_plots <- function() plot_log$files

save_plot <- function(filename, plot, width, ...) {
  dir.create(dirname(filename), showWarnings = FALSE, recursive = TRUE)
  ggsave(filename, apply_plot_text(plot, width), width = width, ...)
  plot_log$files <- c(plot_log$files, as.character(filename))
  invisible(filename)
}
