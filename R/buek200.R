# Soil attributes of the BGR soil map 1:200 000 (BUEK200) for the sample
# points, joined via the map units of the BUEK250 polygons:
#
#   point -> BUEK250 polygon (TKLE_NR, site variable buek250_unit)
#         -> tblZuordnungGLE_BLE (TKLE_NR -> GEN_ID)
#         -> tblProfile (GEN_ID; the dominant soil, BOF_NR = 1)
#
# The two tables (Excel exports of the Access database on the fileshare) are
# converted once to parquet (target buek200_tables); everything else is a
# table lookup.
#
# Derived site variables (registry source "buek200"):
# - soil_type: main soil type (BODTYP, KA5 code, e.g. BB, LL, GG)
# - groundwater_level: mean groundwater level MGW in dm below surface, from
#   its class ("< 2" -> 1, "2 - 4" -> 3, "> 20" -> 25)
# - groundwater_class: groundwater level class GWS ("none" where the
#   dominant soil has none)

# the two tables, exported from the Access database
# BUEK200DE_Sachdaten_V0.6.accdb as Excel files next to it on the fileshare
dir_buek200 <- "soil_type/germany/time_invariant/shape/buek200"
buek200_table_names <- c(units = "tblZuordnungGLE_BLE", profiles = "tblProfile")

# the Excel files on the fileshare (target buek200_xlsx)
buek200_files <- function(definitions) {
  paths <- file.path(definitions$fileshare_root, dir_buek200,
                     str_c(buek200_table_names, ".xlsx"))
  missing <- paths[!file.exists(paths)]
  if (length(missing) > 0) stop("Not on the fileshare: ", str_flatten_comma(missing))
  paths
}

# keys as text: numbers without decimals or exponent ("13", not "13.0" or
# "1e+05"), so the same key matches from Excel, the shapefile and parquet
normalize_key <- function(x) {
  x <- str_trim(as.character(x))
  n <- suppressWarnings(as.numeric(x))
  if_else(!is.na(n), format(n, scientific = FALSE, trim = TRUE, drop0trailing = TRUE), x)
}

# the two tables as parquet in cache/site/buek200 (all columns as text,
# names in upper case, keys normalized); reading Excel is slow, so once
export_buek200_tables <- function(paths_xlsx) {
  dir_out <- "cache/site/buek200"
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  map_chr(paths_xlsx, \(path) {
    path_out <- file.path(dir_out, str_replace(basename(path), "\\.xlsx$", ".parquet"))
    readxl::read_excel(path, col_types = "text") |>
      rename_with(str_to_upper) |>
      mutate(
        across(everything(), str_squish),
        across(any_of(c("TKLE_NR", "GEN_ID", "BOF_NR")), normalize_key)
      ) |>
      arrow::write_parquet(path_out)
    path_out
  })
}

# the parquet file of a table ("units" or "profiles") among the paths of
# target buek200_tables
buek200_path <- function(paths, table) {
  paths[basename(paths) == str_c(buek200_table_names[[table]], ".parquet")]
}

# mean of a class like "2 - 4"; "< a" -> a / 2, "> a" -> 1.25 * a
parse_class_range <- function(x) {
  x <- str_replace_all(x, ",", ".")
  low <- as.numeric(str_extract(x, "[0-9.]+"))
  high <- as.numeric(str_extract(x, "(?<=-)\\s*[0-9.]+"))
  case_when(
    str_detect(x, "^\\s*<") ~ low / 2,
    str_detect(x, "^\\s*>") ~ low * 1.25,
    !is.na(high) ~ (low + high) / 2,
    .default = low
  )
}

# the dominant soil per map unit TKLE_NR, with the derived variables
buek200_units <- function(buek200_tables) {
  units <- arrow::read_parquet(buek200_path(buek200_tables, "units")) |>
    distinct(TKLE_NR, GEN_ID)
  ambiguous <- units |> count(TKLE_NR) |> filter(n > 1)
  if (nrow(ambiguous) > 0) {
    warning(nrow(ambiguous), " BUEK250 map units with several BUEK200 legend units; ",
            "the first is used")
    units <- units |> distinct(TKLE_NR, .keep_all = TRUE)
  }
  dominant <- arrow::read_parquet(buek200_path(buek200_tables, "profiles")) |>
    filter(BOF_NR == "1") |>
    distinct(GEN_ID, .keep_all = TRUE) |>
    transmute(
      GEN_ID,
      soil_type = na_if(BODTYP, ""),
      groundwater_level = parse_class_range(MGW),
      groundwater_class = coalesce(na_if(GWS, ""), "none")
    )
  units |>
    inner_join(dominant, by = "GEN_ID") |>
    select(-GEN_ID)
}

# the BUEK200 variables added to the site table from its column buek250_unit
derive_buek200 <- function(table, buek200_tables) {
  units <- buek200_units(buek200_tables)
  i <- match(normalize_key(table$buek250_unit), units$TKLE_NR)
  # points in a map unit without an entry in the database
  no_entry <- !is.na(table$buek250_unit) & is.na(i)
  if (any(no_entry)) {
    message(scales::label_percent(accuracy = 0.1)(mean(no_entry)), " of the points in ",
            "BUEK250 map units without a BUEK200 entry, e.g. ",
            str_flatten_comma(head(unique(table$buek250_unit[no_entry]), 5)))
  }
  table |>
    mutate(
      soil_type = units$soil_type[i],
      groundwater_level = units$groundwater_level[i],
      groundwater_class = units$groundwater_class[i]
    )
}

# labels of the classes of the categorical variables (variable, class,
# label): soil types by the text of their normal subtype (BBn
# Normbraunerde or Norm-Braunerde -> Braunerde), groundwater classes by their most frequent
# mean groundwater level
site_category_labels <- function(buek200_tables) {
  profiles <- arrow::read_parquet(buek200_path(buek200_tables, "profiles"))
  soil_type <- profiles |>
    filter(!is.na(BODTYP), BODTYP != "") |>
    mutate(normal = BO_SUBTYP == str_c(BODTYP, "n")) |>
    summarise(
      text = first(BO_SUBTYP_TXT[normal], na_rm = TRUE),
      .by = BODTYP
    ) |>
    transmute(
      variable = "soil_type", class = BODTYP,
      label = str_c(BODTYP, " ", coalesce(str_to_sentence(str_remove(text, "^Norm-?")), ""))
    )
  groundwater_class <- profiles |>
    filter(BOF_NR == "1", !is.na(GWS), GWS != "", !is.na(MGW), MGW != "") |>
    count(GWS, MGW) |>
    slice_max(n, n = 1, by = GWS, with_ties = FALSE) |>
    transmute(variable = "groundwater_class", class = GWS,
              label = str_c(GWS, " (MGW ", MGW, " dm)"))
  bind_rows(
    soil_type, groundwater_class,
    tibble(variable = "groundwater_class", class = "none", label = "none")
  ) |>
    mutate(label = str_squish(label))
}
