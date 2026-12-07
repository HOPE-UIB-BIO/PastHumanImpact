#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#                  General temporal models
#      diagnosis of the accepted human-proxy predictor models
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Diagnoses the human-proxy predictor models whose evaluation failed after
#   repeated refits and which are predicted anyway
#   (`temporal_accepted_model_ids` in `../05_predictions/pipeline.R`), next to
#   one passing reference model per proxy (the passing model with the most
#   records). No model is fitted.
# For each model, the table reports the evaluation diagnostics, the zero
#   structure of its records, the stability of its group trend across chains
#   and divergent draws, its agreement with the observed equal-weighted dataset
#   mean, and its agreement with earlier fit attempts.
# The age windows are those of the single-proxy H2 runs, read from
#   Outputs/Tables/H2/Proxies/h2_human_proxies__windows.csv, so the H2
#   pipeline (`R/analyses/04_h2_multidimensional_shifts/human_proxies/`) must
#   have been run first.
# Writes:
#   Outputs/Tables/Diagnostics/Temporal_models/
#     human_proxy_predictors__accepted_model_diagnosis.csv


#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

path_temporal_models <-
  file.path(data_storage_path, "Temporal_models")

path_model_dir <-
  file.path(path_temporal_models, "Mods")

path_output <-
  here::here(
    "Outputs", "Tables", "Diagnostics", "Temporal_models",
    "human_proxy_predictors__accepted_model_diagnosis.csv"
  )

path_h2_windows <-
  here::here(
    "Outputs", "Tables", "H2", "Proxies",
    "h2_human_proxies__windows.csv"
  )

vec_proxy_variables <-
  c("sqrt_spd", "kk10", "hyde_3_5_land_use")


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_config <-
  RUtilpol::get_latest_file(
    file_name = "general_model_config_table",
    dir = path_temporal_models,
    verbose = FALSE
  )

data_h2_windows <-
  readr::read_csv(
    file = path_h2_windows,
    show_col_types = FALSE
  )

# The common window is the same for every proxy; the native window is that
#   of the H2 run whose human predictor is the modelled variable.
common_window <-
  data_h2_windows |>
  dplyr::filter(.data[["age_window"]] == "common_cohort") |>
  dplyr::distinct(.data[["age_from"]], .data[["age_to"]]) |>
  unlist(use.names = FALSE)

assertthat::assert_that(
  length(common_window) == 2L,
  msg = "The H2 windows table must hold exactly one common window."
)

list_native_windows <-
  vec_proxy_variables |>
  rlang::set_names() |>
  purrr::map(
    .f = ~ data_h2_windows |>
      dplyr::filter(
        .data[["age_window"]] == "native",
        .data[["human_predictor"]] == .x
      ) |>
      dplyr::distinct(.data[["age_from"]], .data[["age_to"]]) |>
      unlist(use.names = FALSE)
  )

assertthat::assert_that(
  all(purrr::map_int(list_native_windows, length) == 2L),
  msg = "The H2 windows table must hold one native window per proxy."
)

data_temporal_model <-
  load_target_store_value(
    store = resolve_pipeline_store_path(
      data_storage_path = data_storage_path,
      store_relative_path = "temporal_models/inputs"
    ),
    target_name = "data_temporal_model",
    runner = "R/analyses/03_temporal_models/00_run.R"
  )

data_proxy_models <-
  data_config |>
  dplyr::filter(
    .data[["is_model_eligible"]] %in% TRUE,
    .data[["variable"]] %in% vec_proxy_variables
  )

vec_failed_ids <-
  data_proxy_models |>
  dplyr::filter(.data[["need_to_run"]] %in% TRUE) |>
  dplyr::pull("model_id")

vec_reference_ids <-
  data_proxy_models |>
  dplyr::filter(.data[["need_to_run"]] %in% FALSE) |>
  dplyr::slice_max(
    order_by = .data[["n_records"]],
    n = 1L,
    with_ties = FALSE,
    by = "variable"
  ) |>
  dplyr::pull("model_id")


#----------------------------------------------------------#
# 2. Diagnose -----
#----------------------------------------------------------#

data_diagnosis <-
  c(vec_failed_ids, vec_reference_ids) |>
  purrr::map(
    .f = ~ diagnose_accepted_temporal_model(
      model_id = .x,
      data_config = data_config,
      data_temporal_model = data_temporal_model,
      model_dir = path_model_dir,
      common_window = common_window,
      native_window = list_native_windows[[
        data_config[["variable"]][data_config[["model_id"]] == .x]
      ]]
    )
  ) |>
  dplyr::bind_rows() |>
  dplyr::mutate(
    model_role = dplyr::if_else(
      .data[["is_evaluation_failed"]],
      "accepted",
      "passing_reference"
    ),
    .after = "model_id"
  ) |>
  dplyr::arrange(
    .data[["model_role"]], .data[["variable"]], .data[["region"]],
    .data[["climatezone"]]
  )


#----------------------------------------------------------#
# 3. Save -----
#----------------------------------------------------------#

readr::write_csv(
  x = data_diagnosis,
  file = path_output
)
