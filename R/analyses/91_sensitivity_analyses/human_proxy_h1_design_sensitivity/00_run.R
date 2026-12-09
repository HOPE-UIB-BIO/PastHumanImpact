#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#     Run the single-proxy H1 design-sensitivity pipelines
#
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Builds the design-sensitivity inputs from the reference single-proxy
#   inputs, fits spatial and temporal H1 once per design-sensitivity
#   profile (each in its own store
#   sensitivity_analyses/human_proxy_h1_design_sensitivity/<profile_id>),
#   and assembles the outcomes. Needs the reference single-proxy runs
#   (R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R).

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

visualise_pipeline <- FALSE

path_design_sensitivity <-
  here::here(
    "R", "analyses", "91_sensitivity_analyses",
    "human_proxy_h1_design_sensitivity"
  )

store_root <-
  "sensitivity_analyses/human_proxy_h1_design_sensitivity"

data_profiles <-
  load_analysis_profiles(
    here::here("R", "analyses", "00_profiles", "analysis_profiles.csv")
  ) |>
  dplyr::filter(
    .data[["configuration_reference"]] ==
      "human_proxy_h1_design_sensitivity",
    .data[["enabled"]]
  )

#----------------------------------------------------------#
# 1. List pipelines in dependency order -----
#----------------------------------------------------------#

data_runs <-
  data_profiles |>
  dplyr::mutate(
    script_relative_path = dplyr::if_else(
      .data[["analytical_unit"]] == "within_dataset",
      "02_time_control/pipeline.R",
      "03_spatial_control/pipeline.R"
    ),
    store_relative_path = file.path(store_root, .data[["profile_id"]])
  ) |>
  dplyr::select(
    dplyr::all_of(c("script_relative_path", "store_relative_path"))
  )

data_pipelines <-
  dplyr::bind_rows(
    tibble::tibble(
      script_relative_path = "01_inputs/pipeline.R",
      store_relative_path = file.path(store_root, "inputs")
    ),
    data_runs,
    tibble::tibble(
      script_relative_path = "04_outcomes/pipeline.R",
      store_relative_path = file.path(store_root, "outcomes")
    )
  ) |>
  dplyr::mutate(
    script = file.path(
      path_design_sensitivity,
      .data[["script_relative_path"]]
    ),
    store = purrr::map_chr(
      .data[["store_relative_path"]],
      ~ resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = .x
      )
    )
  )

#----------------------------------------------------------#
# 2. Run pipelines -----
#----------------------------------------------------------#

purrr::pwalk(
  .l = data_pipelines |>
    dplyr::select(dplyr::all_of(c("script", "store"))),
  .f = ~ run_target_pipeline(
    script = ..1,
    store = ..2,
    visualise = visualise_pipeline
  )
)
