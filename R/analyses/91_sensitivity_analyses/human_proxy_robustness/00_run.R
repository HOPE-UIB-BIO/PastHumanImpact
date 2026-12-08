#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#        Run the single-proxy H1 robustness pipelines
#
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Runs the robustness checks of the single-proxy H1 runs (issue #353), each
#   in its own store under sensitivity_analyses/human_proxy_robustness/.
#   Requires the single-proxy H1 stores of
#   R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

visualise_pipeline <- FALSE

path_robustness <-
  here::here(
    "R", "analyses", "91_sensitivity_analyses", "human_proxy_robustness"
  )

#----------------------------------------------------------#
# 1. List pipelines in dependency order -----
#----------------------------------------------------------#

# The summary reads every other store, so it runs last.
data_pipelines <-
  tibble::tibble(
    script_relative_path = c(
      "variant_runs/pipeline.R",
      "variant_runs/pipeline.R",
      "variant_runs/pipeline.R",
      "spatial_robustness/pipeline.R",
      "summary/pipeline.R"
    ),
    store_name = c(
      "neighbourhood_size",
      "reduced_paps",
      "model_diagnostics",
      "spatial_robustness",
      "summary"
    )
  ) |>
  dplyr::mutate(
    script = file.path(path_robustness, .data[["script_relative_path"]]),
    store = purrr::map_chr(
      .data[["store_name"]],
      ~ resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = file.path(
          "sensitivity_analyses", "human_proxy_robustness", .x
        )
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
