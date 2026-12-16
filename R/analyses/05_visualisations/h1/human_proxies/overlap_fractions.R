#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#    Human-presence and land-use overlap fractions figure
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Plots the mean adjusted R2 of the overlap models per continental group
#   as horizontal bars, split into human presence but not land use, shared,
#   land use but not human presence, and other explained variation, for both
#   scales and both proxy pairings. Draws one figure for
#   all estimable units and one for the units shared by the three main
#   proxies. Reads the store analyses_h1/human_proxy_overlap/summary.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

store_overlap_summary <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_overlap/summary"
  )

runner_overlap <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/00_run.R"

path_figures <-
  here::here("Outputs", "Figures", "H1", "Proxies", "Overlap")

#----------------------------------------------------------#
# 1. Load the summaries -----
#----------------------------------------------------------#

data_overlap_summary <-
  dplyr::bind_rows(
    spatial_h1 = load_target_store_value(
      store = store_overlap_summary,
      target_name = "table_h1_overlap_record_summary",
      runner = runner_overlap
    ),
    temporal_h1 = load_target_store_value(
      store = store_overlap_summary,
      target_name = "table_h1_overlap_slice_summary",
      runner = runner_overlap
    ),
    .id = "analysis"
  ) |>
  dplyr::mutate(
    pairing = .data[["profile_id"]] |>
      stringr::str_remove("^(within_dataset|time_slice)_") |>
      stringr::str_remove("_overlap_.*$")
  )

#----------------------------------------------------------#
# 2. Build and save the figures -----
#----------------------------------------------------------#

dir.create(path_figures, recursive = TRUE, showWarnings = FALSE)

data_record_sets <-
  tibble::tibble(
    record_set = c("all_estimable", "main_shared"),
    file_segment = c("all_records", "shared_records")
  )

purrr::pwalk(
  .l = data_record_sets,
  .f = ~ save_diagnostic_figure_formats(
    fig_object = plot_human_proxy_overlap_fractions(
      data_summary = data_overlap_summary,
      record_set = ..1
    ),
    fig_name = stringr::str_c(
      "human_proxy_overlap",
      "untruncated_commonality_fractions",
      ..2,
      sep = "__"
    ),
    path_figures = path_figures,
    width = image_width_vec[["2col"]],
    height = image_height_vec[["2row"]],
    units = image_units
  )
)
