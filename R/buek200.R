# Soil attributes of the BGR soil map 1:200 000 (BUEK200) for the sample
# points, joined via the map units of the BUEK250 polygons:
#
#   point -> BUEK250 polygon (TKLE_NR, site variable buek250_unit)
#         -> tblZuordnungGLE_BLE (TKLE_NR -> GEN_ID)
#         -> tblProfile (GEN_ID; the dominant soil, BOF_NR = 1)
#
# The two tables of the Access database on the fileshare are exported once
# to parquet (target buek200_tables); everything else is a table lookup.
#
# Derived site variables (registry source "buek200"):
# - soil_type: main soil type (BODTYP, KA5 code, e.g. BB, LL, GG)
# - groundwater_level: mean groundwater level MGW in dm below surface, from
#   its class ("< 2" -> 1, "2 - 4" -> 3, "> 20" -> 25)
# - groundwater_class: groundwater level class GWS ("none" where the
#   dominant soil has none)

path_buek200_accdb <- "soil_type/germany/time_invariant/shape/buek200/BUEK200DE_Sachdaten_V0.6.accdb"
buek200_table_names <- c(units = "tblZuordnungGLE_BLE", profiles = "tblProfile")

# the Access database on the fileshare (target buek200_file)
buek200_file <- function(definitions) {
  path <- file.path(definitions$fileshare_root, path_buek200_accdb)
  if (!file.exists(path)) stop("Not on the fileshare: ", path)
  path
}

# the two tables as parquet in cache/site/buek200 (all columns as text,
# names in upper case); returns the paths, named units and profiles.
# Windows: ODBC with the Microsoft Access Driver (Microsoft Access Database
# Engine, 64 bit like R) and the packages DBI and odbc; elsewhere mdb-export
# of mdbtools
export_buek200_tables <- function(path_accdb) {
  dir_out <- "cache/site/buek200"
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  paths <- file.path(dir_out, str_c(buek200_table_names, ".parquet")) |>
    set_names(names(buek200_table_names))

  if (.Platform$OS.type == "windows") {
    con <- DBI::dbConnect(
      odbc::odbc(),
      .connection_string = str_c(
        "Driver={Microsoft Access Driver (*.mdb, *.accdb)};Dbq=",
        normalizePath(path_accdb), ";"
      )
    )
    on.exit(DBI::dbDisconnect(con))
    read_table <- \(name) DBI::dbReadTable(con, name)
  } else {
    read_table <- \(name) {
      lines <- system2("mdb-export", c(shQuote(path_accdb), name), stdout = TRUE)
      read_csv(I(lines), col_types = cols(.default = col_character()))
    }
  }

  walk2(buek200_table_names, paths, \(name, path) {
    read_table(name) |>
      as_tibble() |>
      rename_with(str_to_upper) |>
      mutate(across(everything(), \(x) {
        x <- as.character(x)
        # text that is not UTF-8 comes in the Windows code page
        bad <- !is.na(x) & !validUTF8(x)
        x[bad] <- iconv(x[bad], "windows-1252", "UTF-8")
        str_squish(x)
      })) |>
      arrow::write_parquet(path)
  })
  paths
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
  i <- match(table$buek250_unit, units$TKLE_NR)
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
# Norm-Braunerde -> Braunerde), groundwater classes by their most frequent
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
      label = str_c(BODTYP, " ", coalesce(str_remove(text, "^Norm-"), ""))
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
