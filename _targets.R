# Pipeline of the project (https://docs.ropensci.org/targets/): downloads,
# statistics and plots, rebuilt only where settings, code or inputs changed.
# The functions of the steps are in R/, the settings in definitions.yml.
#
# Run from the project root:
#   targets::tar_make()                          # build everything outdated
#   targets::tar_make(names = plots_field_sizes) # one step and what it needs
#   targets::tar_outdated()                      # what would be rebuilt
#   targets::tar_visnetwork()                    # dependency graph
#   targets::tar_read(field_summary)             # a result, e.g. farmland per state
#
# With workers > 1 in definitions.yml, independent steps run in parallel
# (package crew); each worker needs memory for its step, so reduce workers
# if memory runs out.
#
# Steps:
# - DLR CropTypes maps per year (download, reprojection, pixel counts), the
#   500 m change statistics (about an hour) and their plots
# - Fields of the World field boundaries per state (download, field tables,
#   crops per polygon, validation) and the field size plots
# - specialty crop regions from the Thuenen crop type map
#
# Files are written to cache/ (downloads), data/ (reprojected maps), results/
# and plots/ as before; targets keeps its records in _targets/. Downloads,
# the reprojected maps and resampled Thuenen map are kept once they exist
# (delete them to download again); everything else is rebuilt by targets
# when it is outdated.

library(targets)

# loaded in this order for every step (later packages mask earlier ones,
# e.g. terra's area() and mask()), and here, as the files in R/ use some of
# them when they are sourced
packages <- c(
  "arrow", "exactextractr", "gghighlight", "ggalluvial", "patchwork", "stars",
  "tidyverse", "terra", "sf", "ggh4x"
)
for (package in packages) {
  suppressPackageStartupMessages(library(package, character.only = TRUE))
}
tar_source("R")

# independent steps (e.g. the branches per year or state) run in parallel in
# `workers` R processes (workers in definitions.yml or definitions.local.yml;
# 1 = one after another, needs the package crew). Each worker reads and
# writes its results itself and frees memory after each step. Large files
# (maps, downloads) are only hashed again when their time stamp changes
# (needs targets >= 1.8.0)
workers <- read_definitions("definitions.yml")$workers %||% 1
# the comparisons with the soil-climate regions and the CEPI regions only
# where their maps are available (bkr_compare, cepi_compare)
compare_bkr <- isTRUE(read_definitions("definitions.yml")$bkr_compare)
compare_cepi <- isTRUE(read_definitions("definitions.yml")$cepi_compare)
# the pesticide scenarios need the PAPA data (papa_strata, papa_root in
# definitions.local.yml)
use_papa <- isTRUE(read_definitions("definitions.yml")$papa_strata)
# the regionalisations compared, as an argument of the scorecard, e.g.
# c(bkr = bkr): the targets of their maps where available, else none
region_kinds <- c(if (compare_bkr) "bkr", if (compare_cepi) "cepi")
region_files <- as.call(c(quote(c), sapply(region_kinds, as.name, simplify = FALSE)))
tar_option_set(
  packages = packages,
  trust_timestamps = TRUE,
  controller = if (workers > 1) crew::crew_controller_local(workers = workers, seconds_idle = 60),
  storage = "worker",
  retrieval = "worker",
  memory = "transient",
  garbage_collection = TRUE
)

list(
  # settings and shared inputs ------------------------------------------------
  tar_target(definitions_file, "definitions.yml", format = "file"),
  # read on every run, so changes of definitions.local.yml (not tracked as a
  # file, it may not exist) are noticed; the steps rerun only if the
  # settings changed
  tar_target(definitions, read_definitions(definitions_file), cue = tar_cue(mode = "always")),
  tar_target(legend_file, download_croptypes_legend(), format = "file"),
  # class accuracies of the maps (F1 scores), shown next to the crops
  tar_target(crop_accuracy, download_croptypes_accuracy(), format = "file"),
  tar_target(states, read_states(definitions$crs_reference)),

  # settings of the long-running steps, so they rerun only when these change
  tar_target(settings_change, pick_settings(definitions, c("years", "crs_reference", "change_top_n", "change_stats_bands"))),
  tar_target(settings_fields, pick_settings(definitions, "crs_reference")),
  tar_target(settings_crops, pick_settings(definitions, c("years", "crs_reference"))),
  tar_target(
    settings_validation,
    pick_settings(
      definitions,
      c("years", "crs_reference", "field_crop_validation", "field_min_ha", "field_crop_min_share")
    )
  ),

  # DLR CropTypes maps (R/croptypes.R, R/crop_change_stats.R) -----------------
  tar_target(year, sort(definitions$years)),
  tar_target(
    croptypes,
    prepare_croptypes(year, definitions$crs_reference),
    pattern = map(year),
    format = "file"
  ),
  tar_target(
    pixel_counts,
    write_pixel_counts(croptypes, year, legend_file),
    pattern = map(croptypes, year),
    format = "file"
  ),
  # the 500 m rows split into bands, computed in parallel and merged
  tar_target(
    change_setup,
    setup_change_stats(croptypes, pixel_counts, settings_change, legend_file)
  ),
  tar_target(change_band_rows, change_setup$bands),
  tar_target(
    change_band,
    compute_change_band(change_band_rows, change_setup, croptypes),
    pattern = map(change_band_rows),
    format = "file"
  ),
  tar_target(
    change_stats,
    merge_change_bands(change_band, change_setup, pixel_counts, settings_change, legend_file),
    format = "file"
  ),

  # Fields of the World (R/field_tables.R, R/field_crops.R) -------------------
  tar_target(field_collection, field_collection_names(definitions)),
  tar_target(
    field_download,
    download_fields(field_collection),
    pattern = map(field_collection),
    format = "file"
  ),
  tar_target(
    field_table,
    reduce_collection(field_download, field_collection, settings_fields),
    pattern = map(field_download, field_collection),
    format = "file"
  ),
  tar_target(field_summary, summarise_field_tables(field_table)),
  tar_target(field_edition, field_editions(definitions)),
  tar_target(
    field_edition_download,
    download_fields(field_edition$collection, field_edition$year),
    pattern = map(field_edition),
    format = "file"
  ),
  tar_target(
    field_edition_table,
    reduce_edition(
      field_edition_download, field_edition$collection, field_edition$year, settings_fields
    ),
    pattern = map(field_edition_download, field_edition),
    format = "file"
  ),
  tar_target(field_crop_collection, field_crop_collection_names(definitions)),
  tar_target(
    field_crops,
    crops_collection(field_crop_collection, field_download, croptypes, settings_crops),
    pattern = map(field_crop_collection),
    format = "file"
  ),
  tar_target(
    field_crop_validation,
    validate_field_crops(field_edition_download, croptypes, settings_validation, legend_file),
    format = "file"
  ),

  # site profiles of the crops (R/site_sample.R) --------------------------------
  tar_target(settings_site_sample, pick_settings(definitions, c("years", "crs_reference", "site_sample_n", "site_sample_seed"))),
  tar_target(
    site_sample,
    sample_site_pixels(croptypes, settings_site_sample, legend_file),
    format = "file"
  ),
  tar_target(site_sample_check, check_site_sample(site_sample, pixel_counts, definitions, legend_file)),
  # site variables (R/site_data.R): one branch per variable
  tar_target(settings_site_data, pick_settings(definitions, c("crs_reference", "fileshare_root", "site_data_root"))),
  tar_target(site_registry, site_variables()),
  # the variables read from a layer; the BUEK200 ones are derived (R/buek200.R)
  tar_target(site_variable, site_layer_variables(site_registry)),
  tar_target(buek200_xlsx, buek200_files(settings_site_data), format = "file"),
  tar_target(buek200_tables, export_buek200_tables(buek200_xlsx), format = "file"),
  tar_target(
    site_layer,
    get_site_layer(site_variable, settings_site_data),
    pattern = map(site_variable),
    format = "file"
  ),
  tar_target(
    site_values,
    extract_site_values(site_layer, site_variable, site_sample, settings_site_data$crs_reference),
    pattern = map(site_layer, site_variable),
    format = "file"
  ),
  # non-site drivers (R/site_drivers.R): districts, biogas and processing
  # plants, livestock per district
  tar_target(settings_site_drivers, pick_settings(definitions, c("crs_reference", "fileshare_root", "site_data_root", "driver_radius_km"))),
  tar_target(driver_vg250, get_vg250(settings_site_drivers), format = "file"),
  tar_target(driver_biogas, get_biogas_plants(settings_site_drivers, driver_vg250), format = "file"),
  tar_target(driver_osm, get_osm_germany(settings_site_drivers), format = "file"),
  tar_target(driver_plants, extract_processing_plants(driver_osm, settings_site_drivers), format = "file"),
  tar_target(driver_livestock_table, livestock_table_file(settings_site_drivers), format = "file"),
  tar_target(driver_livestock, prepare_livestock(driver_livestock_table, driver_vg250), format = "file"),
  tar_target(
    driver_values,
    extract_driver_values(site_sample, driver_biogas, driver_plants, driver_livestock, driver_vg250, settings_site_drivers),
    format = "file"
  ),
  tar_target(site_table, build_site_table(site_values, site_layer, site_registry, site_sample, buek200_tables, driver_values), format = "file"),
  # check of the site layers: downsampled previews (one per variable) on a map
  tar_target(
    site_layer_preview,
    preview_site_layer(site_layer, site_variable, settings_site_data$crs_reference),
    pattern = map(site_layer, site_variable),
    iteration = "list"
  ),
  tar_target(
    plots_site_layers,
    plot_site_layers(site_layer_preview, definitions, states, driver_plants, driver_biogas,
                     driver_livestock, driver_vg250),
    format = "file"
  ),
  # descriptive profiles of the crops (R/site_profiles.R, R/plot_site_profiles.R)
  tar_target(category_labels, site_category_labels(buek200_tables)),
  tar_target(settings_site_overview, pick_settings(definitions, c(
    "years", "site_sample_n", "site_sample_seed", "site_redundancy_r", "site_regions_k", "site_regions_k_range",
    "site_types_k", "site_residual_hex_km2", "site_map_crops"
  ))),
  tar_target(
    site_profiles,
    compute_site_profiles(site_table, site_registry, settings_site_sample, legend_file),
    format = "file"
  ),
  # overview: importance of the properties per crop, site regions
  # (R/site_overview.R, R/plot_site_overview.R)
  tar_target(
    site_importance,
    compute_site_importance(site_table, site_registry, settings_site_overview, legend_file),
    format = "file"
  ),
  tar_target(
    site_regions,
    compute_site_regions(site_table, site_importance, site_registry, settings_site_overview, legend_file),
    format = "file"
  ),
  # models of the crop locations (R/site_models.R): one branch per crop
  tar_target(settings_site_models, pick_settings(definitions, c(
    "years", "site_sample_seed", "site_map_crops", "site_crops_extra", "site_model_n", "site_model_block_km",
    "site_model_folds", "site_model_threads", "site_model_redundancy_r", "site_model_exclude",
    "crs_reference"
  ))),
  tar_target(
    model_data,
    prepare_model_data(site_table, site_importance, site_registry, settings_site_models, legend_file),
    format = "file"
  ),
  tar_target(model_crop_values, model_crops(model_data)),
  tar_target(
    model_crop,
    fit_crop_models(model_data, model_crop_values, settings_site_models),
    pattern = map(model_crop_values),
    format = "file"
  ),
  tar_target(
    plots_site_models,
    plot_site_models(model_crop, model_data, site_registry, definitions, legend_file, crop_accuracy),
    format = "file"
  ),
  # diagnostics of the models (R/site_model_diagnostics.R)
  tar_target(
    plots_model_diagnostics,
    plot_model_diagnostics(model_crop, model_data, site_registry, definitions, legend_file, states),
    format = "file"
  ),
  # strata for the field-site selection (R/site_strata.R), one branch per
  # scenario, and their comparisons (R/site_strata_compare.R)
  tar_target(settings_site_strata, pick_settings(definitions, c(
    "years", "site_map_crops", "site_strata_hex_km2", "site_strata_min_points", "site_strata_k_max",
    "site_strata_k_range", "site_strata_crop_weight", "site_strata_scenarios",
    "site_strata_bootstrap", "site_sample_seed", "site_strata_texture_sand", "papa_strata"
  ))),
  tar_target(strata_scenarios, site_strata_scenarios(settings_site_strata)),
  # pesticide intensity of the crops (R/papa.R; PAPA data, confidential)
  if (use_papa) list(
    tar_target(settings_papa, pick_settings(definitions, c(
      "papa_root", "papa_rdata", "papa_potatoes", "papa_crops", "papa_proxies"
    ))),
    tar_target(papa_files, papa_input_files(settings_papa), format = "file"),
    tar_target(
      pesticide_intensity,
      papa_intensity(papa_files, pixel_counts, settings_papa, legend_file),
      format = "file"
    ),
    tar_target(
      plots_pesticides,
      plot_pesticides(pesticide_intensity, site_strata, strata_scenarios, definitions,
                      legend_file, states),
      format = "file"
    )
  ) else list(
    tar_target(pesticide_intensity, character(0))
  ),
  tar_target(
    site_strata,
    compute_site_strata(site_table, model_data, model_crop, strata_scenarios, settings_site_strata,
                        legend_file, states, pesticide_intensity),
    pattern = map(strata_scenarios),
    format = "file"
  ),
  tar_target(
    plots_site_strata,
    plot_all_site_strata(site_strata, strata_scenarios, site_registry, definitions, legend_file,
                         states, crop_accuracy),
    format = "file"
  ),
  # how the strata relate to each other (R/site_strata_structure.R)
  tar_target(
    plots_strata_structure,
    plot_strata_structure(site_strata, strata_scenarios, site_registry, definitions, legend_file,
                          states),
    format = "file"
  ),
  # sensitivity of the strata to the choices of the method
  # (R/site_strata_sensitivity.R)
  tar_target(settings_strata_sensitivity, pick_settings(definitions, c(
    "site_strata_sensitivity", "site_selection_scenario"
  ))),
  tar_target(
    strata_sensitivity,
    compute_strata_sensitivity(site_table, model_data, model_crop, site_strata, strata_scenarios,
                               settings_site_strata, settings_strata_sensitivity, legend_file,
                               states),
    format = "file"
  ),
  tar_target(
    plots_strata_sensitivity,
    plot_strata_sensitivity(strata_sensitivity, site_strata, strata_scenarios, site_registry,
                            definitions, legend_file, states),
    format = "file"
  ),
  # field sites of the chosen scenario (R/site_selection.R; ADR 30, 31): its
  # strata merged until each has enough of its arable land in the consensus
  # core, candidate hexagons per stratum, and how well the final strata and
  # their typical sites represent the arable land
  tar_target(settings_site_selection, pick_settings(definitions, c(
    "site_selection_scenario", "site_selection", "site_strata_sensitivity",
    "site_strata_bootstrap", "site_sample_seed", "site_strata_hex_km2"
  ))),
  tar_target(
    site_selection,
    compute_site_selection(site_strata, strata_scenarios, strata_sensitivity,
                           settings_site_selection, legend_file, states, site_registry),
    format = "file"
  ),
  tar_target(
    selection_representativeness,
    compute_selection_representativeness(site_selection, site_table, model_data,
                                         settings_site_selection, legend_file, states,
                                         site_registry),
    format = "file"
  ),
  tar_target(
    plots_site_selection,
    plot_site_selection(site_selection, selection_representativeness, site_strata,
                        strata_scenarios, site_registry, definitions, legend_file, states),
    format = "file"
  ),
  # the strata of all scenarios for the interactive map of the Quarto report
  # (R/strata_export.R)
  tar_target(
    strata_map_export,
    export_strata_map(site_strata, strata_scenarios, site_registry, settings_site_strata,
                      legend_file, states, strata_sensitivity),
    format = "file"
  ),
  tar_target(
    plots_strata_scenarios,
    compare_strata_scenarios(site_strata, strata_scenarios, definitions, states),
    format = "file"
  ),
  # the scenarios measured with the same yardsticks (R/strata_scorecard.R)
  # against baselines and the regionalisations compared (ADR 30)
  tar_target(settings_strata_scorecard, pick_settings(definitions, c(
    "years", "site_strata_hex_km2", "site_strata_bootstrap", "site_sample_seed",
    "site_strata_scorecard_random", "specialty_colour", "bkr_field", "cepi_field",
    "site_selection_scenario"
  ))),
  tar_target_raw(
    "strata_scorecard_plots",
    bquote(strata_scorecard(site_table, model_data, site_strata, strata_scenarios,
                            settings_strata_scorecard, legend_file, states, .(region_files),
                            site_regions)),
    format = "file"
  ),
  if (compare_bkr) list(
    tar_target(settings_bkr, pick_settings(definitions, c("fileshare_root", "bkr_path"))),
    tar_target(bkr, regions_file(settings_bkr, "bkr"), format = "file"),
    tar_target(
      plots_strata_bkr,
      compare_strata_regions(site_strata, strata_scenarios, bkr, definitions, states, "bkr"),
      format = "file"
    )
  ) else list(),
  if (compare_cepi) list(
    tar_target(settings_cepi, pick_settings(definitions, c("cepi_path", "cepi_field"))),
    tar_target(cepi, regions_file(settings_cepi, "cepi"), format = "file"),
    tar_target(
      plots_strata_cepi,
      compare_strata_regions(site_strata, strata_scenarios, cepi, definitions, states, "cepi"),
      format = "file"
    )
  ) else list(),
  # plausibility checks of the results (R/result_checks.R)
  tar_target(settings_checks, pick_settings(definitions, c(
    "years", "checks", "site_strata_hex_km2", "site_selection"
  ))),
  tar_target(
    result_checks,
    check_results(model_crop, model_data, site_strata, strata_scenarios, pesticide_intensity,
                  site_sample_check, settings_checks, legend_file, states, site_selection),
    format = "file"
  ),
  # crop shares compared with what the sites suggest (R/site_residuals.R)
  tar_target(
    site_residuals,
    compute_site_residuals(site_table, site_importance, settings_site_overview, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_site_residuals,
    plot_site_residuals(site_residuals, definitions, legend_file, states),
    format = "file"
  ),
  # crop share against its most distinctive site property (R/site_bivariate.R)
  tar_target(
    site_bivariate,
    compute_site_bivariate(site_table, site_importance, settings_site_overview, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_site_bivariate,
    plot_site_bivariate(site_bivariate, site_registry, definitions, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_site_overview,
    plot_site_overview(site_importance, site_profiles, site_regions, site_registry,
                       category_labels, definitions, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_property_groups,
    plot_property_groups(site_table, site_importance, model_data, site_registry, definitions,
                         legend_file),
    format = "file"
  ),
  tar_target(
    plots_site_profiles,
    plot_site_profiles(site_profiles, site_registry, category_labels, definitions, legend_file),
    format = "file"
  ),

  # Thuenen crop type map --------------------------------------------------------
  tar_target(thuenen_legend_file, definitions$thuenen_legend, format = "file"),

  # plots (R/plot_*.R) -------------------------------------------------------------
  tar_target(
    plots_top_crops,
    plot_top_crops(croptypes, pixel_counts, definitions, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_top_crops_cumulative,
    plot_top_crops_cumulative(pixel_counts, definitions, legend_file),
    format = "file"
  ),
  tar_target(
    plots_crop_change,
    plot_crop_change(change_stats, pixel_counts, definitions, legend_file, states),
    format = "file"
  ),
  tar_target(
    plots_field_sizes,
    plot_field_sizes(
      field_table, field_edition_table, field_crops, field_crop_validation, change_stats,
      definitions, legend_file, states
    ),
    format = "file"
  ),
  tar_target(
    plots_specialty_regions,
    plot_specialty_regions(thuenen_legend_file, definitions, legend_file, states),
    format = "file"
  )
)
