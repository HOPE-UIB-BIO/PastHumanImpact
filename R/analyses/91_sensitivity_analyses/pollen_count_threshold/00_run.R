#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#         Run the pollen-count threshold sensitivity of H1
#
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Rebuilds pollen, events, PAPs, and predictors under the stricter
#   pollen-count filter (target_300_min_150 in
#   R/analyses/00_profiles/pollen_count_filters.csv), each in its own store,
#   fits single-proxy H1 for square-root SPD on the common cohort under that
#   filter, and compares it with the canonical run. Canonical stores are
#   read only.
# SPD does not depend on pollen counts. The store
#   data_preparation/spd_target_300_min_150 starts as a copy of the canonical
#   SPD store, which lacks the current SPD products the predictors read;
#   running the SPD pipeline in the copy adds only those products.
# The PAP store takes several hours (rate-of-change randomisations and the
#   R 3.5 change-point runtime); run it unattended.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

visualise_pipeline <- FALSE

#----------------------------------------------------------#
# 1. List pipelines in dependency order -----
#----------------------------------------------------------#

data_pipelines <-
  tibble::tribble(
    ~script_relative_path, ~store_relative_path,
    "01_data_preparation/04_pollen/pipeline.R",
    "data_preparation/pollen_target_300_min_150",
    "01_data_preparation/03_archaeological_proxies/events/pipeline.R",
    "data_preparation/events_target_300_min_150",
    "01_data_preparation/03_archaeological_proxies/spd/pipeline.R",
    "data_preparation/spd_target_300_min_150",
    "01_data_preparation/05_paps/pipeline.R",
    "data_preparation/paps_target_300_min_150",
    "01_data_preparation/06_predictors/pipeline.R",
    "data_preparation/predictors_target_300_min_150",
    "02_h1_spatiotemporal_hvarpart/human_proxies/01_inputs/pipeline.R",
    "analyses_h1/pollen_target_300_min_150/human_proxy_inputs",
    "02_h1_spatiotemporal_hvarpart/human_proxies/02_time_control/pipeline.R",
    stringr::str_c(
      "analyses_h1/pollen_target_300_min_150/",
      "within_dataset_spd_spd_buffer_common_cohort_time_control"
    ),
    "02_h1_spatiotemporal_hvarpart/human_proxies/03_spatial_control/pipeline.R",
    stringr::str_c(
      "analyses_h1/pollen_target_300_min_150/",
      "time_slice_spd_spd_buffer_common_cohort_spatial_control"
    ),
    "91_sensitivity_analyses/pollen_count_threshold/pipeline.R",
    "sensitivity_analyses/pollen_count_threshold"
  ) |>
  dplyr::mutate(
    script = purrr::map_chr(
      .data[["script_relative_path"]],
      ~ here::here("R", "analyses", .x)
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
# 2. Seed the SPD store from the canonical SPD store -----
#----------------------------------------------------------#

store_spd_seed <-
  data_pipelines |>
  dplyr::filter(
    .data[["store_relative_path"]] ==
      "data_preparation/spd_target_300_min_150"
  ) |>
  dplyr::pull("store")

if (
  !dir.exists(store_spd_seed)
) {
  fs::dir_copy(
    path = resolve_pipeline_store_path(
      data_storage_path = data_storage_path,
      store_relative_path = "data_preparation/spd"
    ),
    new_path = store_spd_seed
  )
}

#----------------------------------------------------------#
# 3. Run pipelines -----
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
