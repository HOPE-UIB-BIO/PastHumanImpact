#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#       Single-proxy H1 design sensitivities: inputs with
#        climate components, transformed proxies, or ages
#                  close to HYDE source layers
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines the inputs of the single-proxy H1 design sensitivities.
# Run with:
#   R/analyses/91_sensitivity_analyses/human_proxy_h1_design_sensitivity/
#   00_run.R
# Sourcing this script only declares targets; it does not execute them.
# Reads the public inputs of the single-proxy H1 runs and the HYDE source
#   ages of the human-proxy data layer; both stores are read only. Every
#   design variant gets its own copy of the reference record and
#   region-by-age units, so the reference inputs stay unchanged.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

store_reference_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

runner_reference_inputs <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

store_human_proxies <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "data_preparation/human_proxies"
  )

runner_data_preparation <-
  "R/analyses/01_data_preparation/00_run.R"

path_profiles <-
  here::here("R", "analyses", "00_profiles", "analysis_profiles.csv")

path_tables <-
  here::here(
    "Outputs", "Tables", "H1", "Sensitivity",
    "Human_proxy_h1_design_sensitivity", "Inputs"
  )

config_h1_design_sensitivity <-
  list(
    configuration_reference = "human_proxy_h1_design_sensitivity",
    design_variants = c(
      "climate_principal_components",
      "proxy_rank_within_unit",
      "proxy_log_half_min_positive",
      "proxy_log_hyde_fixed_floor",
      "hyde_layer_ages"
    ),
    # Proxy columns of the three main proxies at the SPD buffer; the proxy
    #   variants transform these columns.
    human_columns = c(
      "spd__spd_buffer",
      "kk10__spd_buffer",
      "hyde_3_5_land_use__spd_buffer"
    ),
    climate_pc_prefix = "climate_pc_",
    # Settings decided by O. Mottl on 2026-12-08 (issue #354).
    # Share of climate variance the kept components reach.
    min_climate_variance_explained = 0.9,
    # Half the smallest positive value of each proxy (SPD and KK10).
    log_offset_fraction = 0.5,
    # Fixed constant for HYDE 3.5 land use, whose smallest positive value
    #   (about 2.5e-10) gives near-zero values extreme leverage on the log
    #   scale; used by the fixed-floor log variant, which runs HYDE only.
    hyde_log_floor = 1e-4,
    hyde_log_floor_columns = "hyde_3_5_land_use__spd_buffer",
    # HYDE 3.5 land use is cropland plus grazing land; both share one time
    #   axis, read from the cropland row of the layer provenance.
    layer_source_id = "hyde_3_5_cropland",
    # Ages within 50 years of a HYDE source layer.
    layer_max_distance_years = 50
  )

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the reference single-proxy inputs so changed units,
  #   climate selections, or settings invalidate this store.
  targets::tar_target(
    name = "fingerprint_h1_proxy_reference_inputs",
    command = compute_target_store_fingerprint(
      store = store_reference_inputs,
      target_names = c(
        "data_h1_proxy_specifications",
        "h1_proxy_config",
        "h1_proxy_response_variables",
        "data_h1_proxy_meta",
        "data_h1_proxy_record_units",
        "data_h1_proxy_slice_units",
        "data_h1_proxy_record_climate",
        "data_h1_proxy_slice_climate"
      ),
      runner = runner_reference_inputs
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the data-layer provenance that holds the HYDE source
  #   ages.
  targets::tar_target(
    name = "fingerprint_h1_proxy_layer_provenance",
    command = compute_target_store_fingerprint(
      store = store_human_proxies,
      target_names = "table_human_proxy_layer_provenance",
      runner = runner_data_preparation
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Track the profile registry so new or changed sensitivity profiles
  #   invalidate the run specifications.
  targets::tar_target(
    name = "file_h1_proxy_profiles",
    command = path_profiles,
    format = "file"
  ),
  # Why: Keep the validated design-sensitivity profiles that define every
  #   run.
  targets::tar_target(
    name = "data_h1_proxy_profiles",
    command = load_analysis_profiles(file_h1_proxy_profiles) |>
      dplyr::filter(
        .data[["configuration_reference"]] ==
          config_h1_design_sensitivity[["configuration_reference"]],
        .data[["enabled"]]
      )
  ),
  # Why: Import the reference settings so every sensitivity run uses the
  #   seed, thresholds, and bootstrap settings of the reference runs.
  targets::tar_target(
    name = "h1_proxy_reference_config",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "h1_proxy_config",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Publish the reference settings extended by the sensitivity
  #   settings, under the name the run pipelines read.
  targets::tar_target(
    name = "h1_proxy_config",
    command = utils::modifyList(
      h1_proxy_reference_config,
      config_h1_design_sensitivity
    )
  ),
  # Why: Publish the shared response columns.
  targets::tar_target(
    name = "h1_proxy_response_variables",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "h1_proxy_response_variables",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Publish record regions, climate zones, and coordinates.
  targets::tar_target(
    name = "data_h1_proxy_meta",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_meta",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the reference run specifications each sensitivity copies.
  targets::tar_target(
    name = "data_h1_proxy_reference_specifications",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_specifications",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the reference record histories.
  targets::tar_target(
    name = "data_h1_proxy_reference_record_units",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_record_units",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the reference region-by-age units.
  targets::tar_target(
    name = "data_h1_proxy_reference_slice_units",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_slice_units",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the reference climate selections of records, for the check
  #   that proxy variants keep the climate block.
  targets::tar_target(
    name = "data_h1_proxy_reference_record_climate",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_record_climate",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the reference climate selections of region-by-age units.
  targets::tar_target(
    name = "data_h1_proxy_reference_slice_climate",
    command = {
      fingerprint_h1_proxy_reference_inputs

      load_target_store_value(
        store = store_reference_inputs,
        target_name = "data_h1_proxy_slice_climate",
        runner = runner_reference_inputs
      )
    }
  ),
  # Why: Import the data-layer provenance, which lists the HYDE source
  #   ages used for the 500-year grid.
  targets::tar_target(
    name = "table_h1_proxy_layer_provenance",
    command = {
      fingerprint_h1_proxy_layer_provenance

      load_target_store_value(
        store = store_human_proxies,
        target_name = "table_human_proxy_layer_provenance",
        runner = runner_data_preparation
      )
    }
  ),
  # Why: Translate every design-sensitivity profile into its reference run
  #   specification, variant, and unit sets.
  targets::tar_target(
    name = "data_h1_proxy_specifications",
    command = build_human_proxy_design_sensitivity_specifications(
      data_profiles = data_h1_proxy_profiles,
      data_reference_specifications = data_h1_proxy_reference_specifications,
      design_variants = config_h1_design_sensitivity[["design_variants"]],
      slice_sets = c(
        common_cohort = h1_proxy_reference_config[["common_slice_set"]],
        native = h1_proxy_reference_config[["native_slice_set"]]
      )
    )
  ),
  # Why: Select the analysis ages within the tolerance of a HYDE 3.5 source
  #   layer; no 500-year age is itself a HYDE layer.
  targets::tar_target(
    name = "h1_proxy_layer_ages",
    command = select_human_proxy_layer_ages(
      target_ages_bp = data_h1_proxy_reference_slice_units |>
        dplyr::pull("age") |>
        unique(),
      source_ages_bp = table_h1_proxy_layer_provenance |>
        dplyr::filter(
          .data[["source_id"]] ==
            config_h1_design_sensitivity[["layer_source_id"]]
        ) |>
        dplyr::pull("source_ages_bp") |>
        stringr::str_split_1(pattern = ";") |>
        as.numeric(),
      max_distance_years =
        config_h1_design_sensitivity[["layer_max_distance_years"]]
    )
  ),
  # Why: Stop unless every spatial H1 layer-age run keeps enough ages per
  #   record to be estimable.
  targets::tar_target(
    name = "check_h1_proxy_layer_age_counts",
    command = data_h1_proxy_specifications |>
      dplyr::filter(
        .data[["design_variant"]] == "hyde_layer_ages",
        .data[["analytical_unit"]] == "within_dataset"
      ) |>
      dplyr::mutate(
        n_layer_ages = purrr::map2_int(
          .data[["age_min_bp"]],
          .data[["age_max_bp"]],
          .f = ~ sum(h1_proxy_layer_ages >= .x & h1_proxy_layer_ages <= .y)
        )
      ) |>
      dplyr::pull("n_layer_ages") |>
      magrittr::is_weakly_greater_than(
        h1_proxy_reference_config[["min_unique_ages"]]
      ) |>
      all() |>
      assertthat::assert_that(
        msg = "A spatial H1 layer-age run has too few ages to be estimable."
      )
  ),
  # Why: Compute the constant added before the log transformation of each
  #   proxy over every reference record history.
  targets::tar_target(
    name = "table_h1_proxy_log_offsets",
    command = compute_human_proxy_log_offsets(
      data_units = data_h1_proxy_reference_record_units,
      human_columns = config_h1_design_sensitivity[["human_columns"]],
      offset_fraction = config_h1_design_sensitivity[["log_offset_fraction"]]
    )
  ),
  # Why: Give each log variant its constants: half the smallest positive
  #   value for every proxy, or the same with the fixed HYDE floor.
  targets::tar_target(
    name = "list_h1_proxy_log_offsets",
    command = list(
      proxy_log_half_min_positive = table_h1_proxy_log_offsets |>
        dplyr::mutate(offset_rule = "half_min_positive"),
      proxy_log_hyde_fixed_floor = table_h1_proxy_log_offsets |>
        dplyr::mutate(
          is_floor = .data[["column"]] %in%
            config_h1_design_sensitivity[["hyde_log_floor_columns"]],
          offset = dplyr::if_else(
            .data[["is_floor"]],
            config_h1_design_sensitivity[["hyde_log_floor"]],
            .data[["offset"]]
          ),
          offset_fraction = dplyr::if_else(
            .data[["is_floor"]],
            NA_real_,
            .data[["offset_fraction"]]
          ),
          offset_rule = dplyr::if_else(
            .data[["is_floor"]],
            "fixed_floor",
            "half_min_positive"
          )
        ) |>
        dplyr::select(-dplyr::all_of("is_floor"))
    )
  ),
  # Why: Build the record histories of every variant from the reference
  #   histories of the windows its spatial H1 runs need.
  targets::tar_target(
    name = "data_h1_proxy_record_units",
    command = {
      check_h1_proxy_layer_age_counts

      config_h1_design_sensitivity[["design_variants"]] |>
        purrr::map(
          .f = ~ prepare_human_proxy_design_sensitivity_units(
            data_units = data_h1_proxy_reference_record_units |>
              dplyr::filter(
                .data[["window_id"]] %in%
                  dplyr::pull(
                    dplyr::filter(
                      data_h1_proxy_specifications,
                      .data[["design_variant"]] == .x,
                      .data[["analytical_unit"]] == "within_dataset"
                    ),
                    "reference_window_id"
                  )
              ),
            id_column = "window_id",
            design_variant = .x,
            human_columns = config_h1_design_sensitivity[["human_columns"]],
            climate_candidates =
              h1_proxy_reference_config[["climate_candidates"]],
            log_offsets = list_h1_proxy_log_offsets[[.x]],
            layer_ages_bp = h1_proxy_layer_ages,
            min_variance_explained =
              config_h1_design_sensitivity[["min_climate_variance_explained"]],
            pc_prefix = config_h1_design_sensitivity[["climate_pc_prefix"]]
          )
        ) |>
        dplyr::bind_rows()
    }
  ),
  # Why: Build the region-by-age units of every variant from the reference
  #   unit sets its temporal H1 runs need.
  targets::tar_target(
    name = "data_h1_proxy_slice_units",
    command = config_h1_design_sensitivity[["design_variants"]] |>
      purrr::map(
        .f = ~ prepare_human_proxy_design_sensitivity_units(
          data_units = data_h1_proxy_reference_slice_units |>
            dplyr::filter(
              .data[["slice_set"]] %in%
                dplyr::pull(
                  dplyr::filter(
                    data_h1_proxy_specifications,
                    .data[["design_variant"]] == .x,
                    .data[["analytical_unit"]] == "time_slice"
                  ),
                  "reference_slice_set"
                )
            ),
          id_column = "slice_set",
          design_variant = .x,
          human_columns = config_h1_design_sensitivity[["human_columns"]],
          climate_candidates =
            h1_proxy_reference_config[["climate_candidates"]],
          log_offsets = list_h1_proxy_log_offsets[[.x]],
          layer_ages_bp = h1_proxy_layer_ages,
          min_variance_explained =
            config_h1_design_sensitivity[["min_climate_variance_explained"]],
          pc_prefix = config_h1_design_sensitivity[["climate_pc_prefix"]]
        )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Name the climate candidates of every variant: the components for
  #   the component variant, the four climate variables otherwise.
  targets::tar_target(
    name = "list_h1_proxy_climate_candidates",
    command = config_h1_design_sensitivity[["design_variants"]] |>
      rlang::set_names() |>
      purrr::map(
        .f = ~ if (
          identical(.x, "climate_principal_components")
        ) {
          stringr::str_c(
            config_h1_design_sensitivity[["climate_pc_prefix"]],
            seq_along(h1_proxy_reference_config[["climate_candidates"]])
          )
        } else {
          h1_proxy_reference_config[["climate_candidates"]]
        }
      )
  ),
  # Why: Select climate once per variant record history without the
  #   response, so every proxy of a record and variant shares one block.
  targets::tar_target(
    name = "data_h1_proxy_record_climate",
    command = list_h1_proxy_climate_candidates |>
      purrr::imap(
        .f = ~ select_shared_climate_predictors(
          data_units = data_h1_proxy_record_units |>
            dplyr::filter(
              stringr::str_starts(
                .data[["window_id"]],
                stringr::str_c(.y, "__")
              )
            ),
          unit_columns = c("window_id", "dataset_id"),
          climate_candidates = .x,
          max_cor = h1_proxy_reference_config[["max_cor"]],
          max_vif = h1_proxy_reference_config[["max_vif"]]
        )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Select climate once per variant region-by-age unit without the
  #   response.
  targets::tar_target(
    name = "data_h1_proxy_slice_climate",
    command = list_h1_proxy_climate_candidates |>
      purrr::imap(
        .f = ~ select_shared_climate_predictors(
          data_units = data_h1_proxy_slice_units |>
            dplyr::filter(
              stringr::str_starts(
                .data[["slice_set"]],
                stringr::str_c(.y, "__")
              )
            ),
          unit_columns = c("slice_set", "region", "age"),
          climate_candidates = .x,
          max_cor = h1_proxy_reference_config[["max_cor"]],
          max_vif = h1_proxy_reference_config[["max_vif"]]
        )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Compare each variant's climate blocks with the reference blocks of
  #   the same units; proxy variants must keep them unchanged.
  targets::tar_target(
    name = "table_h1_proxy_climate_reuse",
    command = dplyr::bind_rows(
      record = data_h1_proxy_record_climate |>
        dplyr::mutate(
          design_variant = stringr::str_extract(
            .data[["window_id"]], "^[a-z0-9_]+?(?=__)"
          ),
          window_id = stringr::str_remove(
            .data[["window_id"]], "^[a-z0-9_]+?__"
          )
        ) |>
        dplyr::left_join(
          data_h1_proxy_reference_record_climate |>
            dplyr::select(
              dplyr::all_of(c("window_id", "dataset_id")),
              reference_climate_set = "climate_set"
            ),
          by = c("window_id", "dataset_id")
        ),
      slice = data_h1_proxy_slice_climate |>
        dplyr::mutate(
          design_variant = stringr::str_extract(
            .data[["slice_set"]], "^[a-z0-9_]+?(?=__)"
          ),
          slice_set = stringr::str_remove(
            .data[["slice_set"]], "^[a-z0-9_]+?__"
          )
        ) |>
        dplyr::left_join(
          data_h1_proxy_reference_slice_climate |>
            dplyr::select(
              dplyr::all_of(c("slice_set", "region", "age")),
              reference_climate_set = "climate_set"
            ),
          by = c("slice_set", "region", "age")
        ),
      .id = "unit_level"
    ) |>
      dplyr::summarise(
        n_units = dplyr::n(),
        n_same_climate = sum(
          dplyr::coalesce(.data[["climate_set"]], "") ==
            dplyr::coalesce(.data[["reference_climate_set"]], "")
        ),
        .by = dplyr::all_of(c("unit_level", "design_variant"))
      )
  ),
  # Why: Stop if a proxy variant, or the layer-age region-by-age units,
  #   changed a climate block; only the proxy or the age set may differ.
  targets::tar_target(
    name = "check_h1_proxy_climate_reuse",
    command = table_h1_proxy_climate_reuse |>
      dplyr::filter(
        .data[["design_variant"]] %in%
          c(
            "proxy_rank_within_unit",
            "proxy_log_half_min_positive",
            "proxy_log_hyde_fixed_floor"
          ) |
          (.data[["design_variant"]] == "hyde_layer_ages" &
            .data[["unit_level"]] == "slice")
      ) |>
      dplyr::summarise(
        is_same = all(.data[["n_units"]] == .data[["n_same_climate"]])
      ) |>
      dplyr::pull("is_same") |>
      assertthat::assert_that(
        msg = "A proxy variant changed the shared climate selection."
      )
  ),
  # Why: Record the sensitivity settings and upstream fingerprints.
  targets::tar_target(
    name = "table_h1_proxy_input_provenance",
    command = tibble::tibble(
      field = c(
        "design_variants",
        "min_climate_variance_explained",
        "log_offset_fraction",
        "hyde_log_floor",
        "layer_source_id",
        "layer_max_distance_years",
        "layer_ages_bp",
        "fingerprint_reference_inputs",
        "fingerprint_layer_provenance",
        "status"
      ),
      value = c(
        stringr::str_c(
          config_h1_design_sensitivity[["design_variants"]],
          collapse = ";"
        ),
        as.character(
          config_h1_design_sensitivity[["min_climate_variance_explained"]]
        ),
        as.character(config_h1_design_sensitivity[["log_offset_fraction"]]),
        as.character(config_h1_design_sensitivity[["hyde_log_floor"]]),
        config_h1_design_sensitivity[["layer_source_id"]],
        as.character(
          config_h1_design_sensitivity[["layer_max_distance_years"]]
        ),
        stringr::str_c(h1_proxy_layer_ages, collapse = ";"),
        fingerprint_h1_proxy_reference_inputs,
        fingerprint_h1_proxy_layer_provenance,
        "decided by O. Mottl on 2026-12-08"
      )
    )
  ),
  # Why: Export the specifications, settings, offsets, unit coverage, and
  #   climate selections under stable file names.
  targets::tar_target(
    name = "files_h1_proxy_input_tables",
    command = {
      check_h1_proxy_climate_reuse

      list_tables <-
        list(
          human_proxies__design_sensitivity__run_specifications =
            data_h1_proxy_specifications,
          human_proxies__design_sensitivity__log_offsets =
            list_h1_proxy_log_offsets |>
              dplyr::bind_rows(.id = "design_variant"),
          human_proxies__design_sensitivity__record_units__coverage =
            data_h1_proxy_record_units |>
              dplyr::mutate(
                n_ages = purrr::map_int(.data[["data_merge"]], nrow)
              ) |>
              dplyr::summarise(
                n_records = dplyr::n(),
                n_rows = sum(.data[["n_ages"]]),
                .by = "window_id"
              ),
          human_proxies__design_sensitivity__slice_units__coverage =
            data_h1_proxy_slice_units |>
              dplyr::select(
                dplyr::all_of(c("slice_set", "region", "age", "n_samples"))
              ),
          human_proxies__design_sensitivity__climate_selection__time_control =
            data_h1_proxy_record_climate |>
              dplyr::select(-dplyr::all_of("selection_audit")),
          human_proxies__design_sensitivity__climate_selection__space_control =
            data_h1_proxy_slice_climate |>
              dplyr::select(-dplyr::all_of("selection_audit")),
          human_proxies__design_sensitivity__climate_reuse =
            table_h1_proxy_climate_reuse,
          human_proxies__design_sensitivity__inputs__provenance =
            table_h1_proxy_input_provenance
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
