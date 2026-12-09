#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#                  General temporal models
#          summary of the sampler diagnostics of accepted models
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Counts, for each kind of temporal model (`analysis`), the eligible models,
#   the accepted models (those that do not need to be run again), the accepted
#   models with transitions that reached the maximum tree depth, the accepted
#   models with divergent transitions, and the accepted models with
#   divergent transitions that were initialised at zero. No model is fitted.
# The manuscript reads this table with inline R, so the reported counts follow
#   the model register.
# Writes:
#   Outputs/Tables/Diagnostics/Temporal_models/
#     temporal_models__acceptance_summary.csv


#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

path_temporal_models <-
  file.path(data_storage_path, "Temporal_models")

path_output <-
  here::here(
    "Outputs", "Tables", "Diagnostics", "Temporal_models",
    "temporal_models__acceptance_summary.csv"
  )


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

name_config_file <-
  RUtilpol::get_latest_file_name(
    file_name = "general_model_config_table",
    dir = path_temporal_models
  )

data_config <-
  readr::read_csv(
    file = file.path(path_temporal_models, name_config_file),
    show_col_types = FALSE
  )


#----------------------------------------------------------#
# 2. Summarise -----
#----------------------------------------------------------#

table_acceptance <-
  data_config |>
  dplyr::filter(.data[["is_model_eligible"]] %in% TRUE) |>
  dplyr::summarise(
    n_eligible = dplyr::n(),
    n_accepted = sum(.data[["need_to_run"]] %in% FALSE),
    n_accepted_max_treedepth = sum(
      .data[["need_to_run"]] %in% FALSE &
        .data[["last_run_max_treedepth_transitions"]] > 0,
      na.rm = TRUE
    ),
    n_accepted_divergent = sum(
      .data[["need_to_run"]] %in% FALSE &
        .data[["last_run_divergent_transitions"]] > 0,
      na.rm = TRUE
    ),
    n_accepted_divergent_init_zero = sum(
      .data[["need_to_run"]] %in% FALSE &
        .data[["last_run_divergent_transitions"]] > 0 &
        .data[["init"]] %in% "zero",
      na.rm = TRUE
    ),
    .by = "analysis"
  ) |>
  dplyr::mutate(
    config_file = name_config_file
  ) |>
  dplyr::arrange(.data[["analysis"]])


#----------------------------------------------------------#
# 3. Save -----
#----------------------------------------------------------#

readr::write_csv(
  x = table_acceptance,
  file = path_output
)
