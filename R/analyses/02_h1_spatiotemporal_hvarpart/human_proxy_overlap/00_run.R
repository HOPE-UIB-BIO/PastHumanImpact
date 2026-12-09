#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#      Run the demography and land-use overlap pipelines
#
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Fits spatial and temporal H1 once per overlap profile (each in its own
#   store analyses_h1/human_proxy_overlap/<profile_id>) and assembles the
#   summary tables. Expects the single-proxy pipelines to be built first
#   (R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R); their
#   stores are read only.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

visualise_pipeline <- FALSE

path_human_proxy_overlap <-
  here::here(
    "R", "analyses", "02_h1_spatiotemporal_hvarpart", "human_proxy_overlap"
  )

data_profiles <-
  load_analysis_profiles(
    here::here("R", "analyses", "00_profiles", "analysis_profiles.csv")
  ) |>
  dplyr::filter(
    .data[["configuration_reference"]] == "human_proxy_h1_overlap",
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
      "01_time_control/pipeline.R",
      "02_spatial_control/pipeline.R"
    ),
    store_relative_path = file.path(
      "analyses_h1", "human_proxy_overlap", .data[["profile_id"]]
    )
  ) |>
  dplyr::select(
    dplyr::all_of(c("script_relative_path", "store_relative_path"))
  )

data_pipelines <-
  dplyr::bind_rows(
    data_runs,
    tibble::tibble(
      script_relative_path = "03_summary/pipeline.R",
      store_relative_path = "analyses_h1/human_proxy_overlap/summary"
    )
  ) |>
  dplyr::mutate(
    script = file.path(
      path_human_proxy_overlap,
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
