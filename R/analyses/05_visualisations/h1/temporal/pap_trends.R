#----------------------------------------------------------#
#
#
#                   GlobalHumanImpact
#
#                       PAP trends
#                  PAP temporal trends
#
#                   V. Felde, O. Mottl
#                         2024
#
#----------------------------------------------------------#


#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(
  here::here(
    "R/00_Config_file.R"
  )
)

vec_all_paps <-
  c(
    "n0",
    "n1",
    "n2",
    "n1_minus_n2",
    "n2_divided_by_n1",
    "n1_divided_by_n0",
    "roc",
    "dcca_axis_1",
    "density_diversity",
    "density_turnover"
  )

# Select a subset here when preparing the final primary figure.
vec_primary_paps <-
  vec_all_paps[
    !vec_all_paps %in% c(
      "n2",
      "n1_minus_n2",
      "n2_divided_by_n1",
      "n1_divided_by_n0"
    )
  ]

path_temporal_models <-
  file.path(data_storage_path, "Temporal_models")

store_temporal_exports <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/exports"
  )

path_figure_dir <-
  here::here(
    "Outputs",
    "Figures",
    "H1",
    "Temporal",
    "PAP_trends"
  )

run_directory_setup(path_figure_dir)


#----------------------------------------------------------#
# 1. Load and validate data -----
#----------------------------------------------------------#

data_pap_observed <-
  RUtilpol::get_latest_file(
    file_name = "general_temporal_model_data",
    dir = path_temporal_models
  ) %>%
  dplyr::filter(analysis == "pap_temporal") %>%
  prepare_region_factor() %>%
  prepare_climatezone_factor() %>%
  dplyr::mutate(
    pap_label = resolve_temporal_variable_label(variable),
    pap_label = factor(
      pap_label,
      levels = resolve_temporal_variable_label(vec_all_paps)
    )
  )

# The validated PAP prediction table of the temporal-model exports stage
#   (also written to Outputs/Tables/H1/Temporal/PAP_trends/)
data_pap_predictions <-
  load_target_store_value(
    store = store_temporal_exports,
    target_name = "table_pap_temporal_predictions",
    runner = "R/analyses/03_temporal_models/00_run.R"
  ) %>%
  prepare_region_factor() %>%
  prepare_climatezone_factor() %>%
  dplyr::mutate(
    pap_label = resolve_temporal_variable_label(variable),
    pap_label = factor(
      pap_label,
      levels = resolve_temporal_variable_label(vec_all_paps)
    )
  )

assertthat::assert_that(
  setequal(unique(data_pap_predictions[["variable"]]), vec_all_paps),
  all(data_pap_predictions[["prediction_range"]] == "group_observed"),
  all(data_pap_predictions[["n_datasets_marginalised"]] > 0L),
  msg = "PAP predictions must cover all PAPs over observed dataset ranges."
)

data_prediction_strata <-
  data_pap_predictions %>%
  dplyr::distinct(variable, region, climatezone)
data_observed_strata <-
  data_pap_observed %>%
  dplyr::distinct(variable, region, climatezone)

assertthat::assert_that(
  nrow(data_prediction_strata) == length(vec_all_paps) * 31L,
  nrow(data_prediction_strata) == nrow(data_observed_strata),
  msg = "PAP predictions must cover all 31 observed strata per PAP."
)


#----------------------------------------------------------#
# 2. Build the primary figure -----
#----------------------------------------------------------#

plot_pap_primary <-
  save_pap_temporal_figure(
    data_observed = data_pap_observed,
    data_predictions = data_pap_predictions,
    pap_variables = vec_primary_paps,
    layout = "primary",
    output_dir = path_figure_dir,
    output_stem = "pap__temporal_trends__primary",
    width = 270,
    height = 70 + 28 * length(vec_primary_paps)
  )


#----------------------------------------------------------#
# 3. Build all supplementary figures -----
#----------------------------------------------------------#

purrr::walk(
  vec_all_paps,
  .f = ~ save_pap_temporal_figure(
    data_observed = data_pap_observed,
    data_predictions = data_pap_predictions,
    pap_variables = .x,
    layout = "strata",
    output_dir = path_figure_dir,
    output_stem = stringr::str_c("pap__temporal_trend__", .x),
    width = 270,
    height = 200
  )
)
