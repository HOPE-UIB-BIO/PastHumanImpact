#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#               Pollen data preparation
#
#
#                   O. Mottl, V.A. Felde
#                         2024
#
#----------------------------------------------------------#
# Defines the pollen data preparation target graph.
# Run with:
#   R/analyses/01_data_preparation/00_run.R
#   or, for the stricter pollen-count filter,
#   R/analyses/91_sensitivity_analyses/pollen_count_threshold/00_run.R
# Sourcing this script only declares targets; it does not execute them.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

# Load configuration
source(
  here::here(
    "R/00_Config_file.R"
  )
)

# - Load meta data
source(
  here::here(
    "R/analyses/01_data_preparation/01_metadata/02_metadata.R"
  )
)

# - Resolve the pollen-count filter of the active store. Each filter setting
#     has its own store (script_profile in pipeline_contracts.csv); calls
#     without a registered store, such as targets::tar_manifest(), see the
#     canonical setting.
pollen_count_filter <-
  resolve_store_pollen_count_filter(
    data_filters = load_pollen_count_filters(
      here::here("R", "analyses", "00_profiles", "pollen_count_filters.csv")
    ),
    data_contracts = readr::read_csv(
      here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
      show_col_types = FALSE
    ),
    script = "R/analyses/01_data_preparation/04_pollen/pipeline.R",
    store = targets::tar_path_store(),
    data_storage_path = data_storage_path
  )

# - Keep only the arguments of filter_all_data(), so edits to the registry
#     descriptions do not invalidate the filtered pollen.
pollen_count_filter_settings <-
  pollen_count_filter[c(
    "min_n_grains",
    "target_n_grains",
    "percentage_samples",
    "maximum_age_extrapolation",
    "min_n_levels"
  )]

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # 1. Pollen data prepartion -----
  # get path to the data assembly
  # Why: Track assembly path as a file target so file changes invalidate
  #   downstream results.
  targets::tar_target(
    name = "file_assembly_path",
    command = resolve_latest_file_path(
      file_name = "data_assembly",
      dir = paste0(
        data_storage_path,
        "Assembly/"
      )
    ),
    format = "file"
  ),
  # - load data assembly from path
  # Why: Prepare assembly so downstream targets share one canonical dataset.
  targets::tar_target(
    name = "data_assembly",
    command = resolve_file_path(file_assembly_path)
  ),
  # - filter pollen data
  # Why: Prepare assembly filtered so downstream targets share one canonical
  #   dataset. The count thresholds come from the store's pollen-count
  #   filter setting.
  targets::tar_target(
    name = "data_assembly_filtered",
    command = filter_all_data(
      data_source = data_assembly,
      min_n_grains = pollen_count_filter_settings[["min_n_grains"]],
      target_n_grains = pollen_count_filter_settings[["target_n_grains"]],
      percentage_samples =
        pollen_count_filter_settings[["percentage_samples"]],
      maximum_age_extrapolation =
        pollen_count_filter_settings[["maximum_age_extrapolation"]],
      min_n_levels = pollen_count_filter_settings[["min_n_levels"]]
    )
  ),
  # 2. Get pollen data and relevant variables for PAP estimation -----
  # Why: Prepare pollen so downstream targets share one canonical dataset.
  targets::tar_target(
    name = "data_pollen",
    command = prepare_pollen_data(
      data_assembly = data_assembly_filtered,
      variables = c(
        "dataset_id",
        "counts_harmonised",
        "levels",
        "age_uncertainty",
        "end_of_interest_period",
        "pollen_percentage"
      )
    )
  )
) # end of targets
