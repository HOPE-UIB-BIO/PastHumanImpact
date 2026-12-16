#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#     Temporal H1 composition across human proxies
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Draws the zero-truncated human, climate, and space composition of every
#   continental-group-by-age unit, one row per continental group with one
#   band per human proxy, in two
#   figures: the main window (common cohort, units shared by SPD, KK10 land
#   use, and HYDE 3.5 land use, SPD buffer) and the native windows (all
#   units of each run, with expert events and HYDE 3.5 population added as
#   supplementary proxies). Reads the store analyses_h1/human_proxy_outcomes,
#   h1_proxy_config of the store analyses_h1/human_proxy_inputs, and the
#   temporal run stores analyses_h1/<profile_id>; checks every
#   plotted value against the exported composition tables of the runs.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

runner_h1_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

store_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

path_figures <-
  here::here("Outputs", "Figures", "H1", "Proxies", "Temporal")

vec_main_proxy_labels <-
  c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  )

vec_supplementary_proxy_labels <-
  c(
    events = "Expert events",
    hyde_3_5_population = "Human presence (HYDE)"
  )

vec_continental_group_labels <-
  region_labeller

data_run_specs <-
  dplyr::bind_rows(
    tibble::tibble(
      age_window = "common_cohort",
      human_proxy = names(vec_main_proxy_labels)
    ),
    tibble::tibble(
      age_window = "native",
      human_proxy = c(
        names(vec_main_proxy_labels),
        names(vec_supplementary_proxy_labels)
      )
    )
  ) |>
  dplyr::mutate(
    # Expert events have no gridded support, so their profile has no
    #    support segment.
    support_segment = dplyr::if_else(
      .data[["human_proxy"]] == "events",
      "",
      "_spd_buffer"
    ),
    profile_id = stringr::str_c(
      "time_slice_", .data[["human_proxy"]], .data[["support_segment"]],
      "_", .data[["age_window"]], "_spatial_control"
    ),
    store = purrr::map_chr(
      .data[["profile_id"]],
      ~ resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = file.path("analyses_h1", .x)
      )
    )
  )

vec_fig_names <-
  c("common_cohort__shared_records", "native__all_records") |>
  rlang::set_names(c("common_cohort", "native")) |>
  purrr::map_chr(
    .f = ~ stringr::str_c(
      "human_proxies",
      "human_climate_space",
      "zero_truncated_hierarchical_composition",
      .x,
      sep = "__"
    )
  )


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

list_proxy_config <-
  load_target_store_value(
    store = store_inputs,
    target_name = "h1_proxy_config",
    runner = runner_h1_proxies
  )

text_common_window <-
  list_proxy_config |>
  purrr::chuck("common_window_bp") |>
  scales::label_number(accuracy = 0.1, scale = 0.001)() |>
  stringr::str_c(collapse = "\u2013")

data_shared_units <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "table_h1_proxy_comparison_units",
    runner = runner_h1_proxies
  ) |>
  dplyr::filter(
    .data[["analysis"]] == "temporal_h1",
    .data[["gridded_support"]] == "spd_buffer",
    .data[["age_window"]] == "common_cohort"
  ) |>
  dplyr::select(dplyr::all_of(c("region", "age")))

data_units_runs <-
  data_run_specs |>
  dplyr::select(dplyr::all_of(c("age_window", "human_proxy", "store"))) |>
  purrr::pmap(
    .f = ~ load_target_store_value(
      store = ..3,
      target_name = "data_h1_proxy_estimable_units",
      runner = runner_h1_proxies
    ) |>
      dplyr::mutate(
        age_window = ..1,
        human_proxy = ..2,
        .before = 1L
      )
  ) |>
  dplyr::bind_rows()


#----------------------------------------------------------#
# 2. Select the units of each figure -----
#----------------------------------------------------------#

# The main window shows the units shared by the three main proxies, the
#    units of its decision metric; the native figure shows each run's own.
data_stack_common <-
  data_units_runs |>
  dplyr::filter(.data[["age_window"]] == "common_cohort") |>
  dplyr::semi_join(
    data_shared_units,
    by = dplyr::join_by("region", "age")
  )

data_stack_native <-
  data_units_runs |>
  dplyr::filter(.data[["age_window"]] == "native")

n_shared_units <-
  nrow(data_shared_units)


#----------------------------------------------------------#
# 3. Build and save the figures -----
#----------------------------------------------------------#

plot_common <-
  plot_h1_temporal_composition_by_proxy(
    data_stack = data_stack_common,
    proxy_labels = vec_main_proxy_labels,
    continental_group_labels = vec_continental_group_labels
  ) +
  ggplot2::labs(
    title = stringr::str_c(
      "Common cohort, ", text_common_window, " ka (check): ",
      n_shared_units, " units shared by the three main proxies"
    )
  )

plot_native <-
  plot_h1_temporal_composition_by_proxy(
    data_stack = data_stack_native,
    proxy_labels = c(vec_main_proxy_labels, vec_supplementary_proxy_labels),
    supplementary_proxies = names(vec_supplementary_proxy_labels),
    # Each band is its own model with one human proxy, named on the right,
    #    so every human contribution takes the same human colour.
    event_proxies = character(),
    continental_group_labels = vec_continental_group_labels
  ) +
  ggplot2::labs(
    title = stringr::str_c(
      "Native window of each proxy (main): all estimable ",
      "continental-group-by-age units of each run"
    )
  )

dir.create(
  path = path_figures,
  recursive = TRUE,
  showWarnings = FALSE
)

save_diagnostic_figure_formats(
  fig_object = plot_common,
  fig_name = vec_fig_names[["common_cohort"]],
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["temporal_composition_3proxies"]],
  units = image_units
)

save_diagnostic_figure_formats(
  fig_object = plot_native,
  fig_name = vec_fig_names[["native"]],
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["temporal_composition_5proxies"]],
  units = image_units
)


#----------------------------------------------------------#
# 4. Check the plotted values against the exported tables -----
#----------------------------------------------------------#

# The compositions exported by each run are filtered with the rule the runs
#    use for estimable units; the shared units and every plotted share must
#    equal what the figures show.
data_exported_units <-
  data_run_specs |>
  dplyr::select(dplyr::all_of(c("age_window", "human_proxy", "profile_id"))) |>
  purrr::pmap(
    .f = ~ here::here(
      "Outputs", "Tables", "H1", "Proxies", ..3,
      "human_proxy__zero_truncated_composition__space_control.csv"
    ) |>
      readr::read_csv(show_col_types = FALSE, progress = FALSE) |>
      filter_estimable_spatial_compositions() |>
      dplyr::mutate(
        age_window = ..1,
        human_proxy = ..2,
        .before = 1L
      )
  ) |>
  dplyr::bind_rows()

data_exported_shared <-
  data_exported_units |>
  dplyr::filter(.data[["age_window"]] == "common_cohort") |>
  dplyr::distinct(
    .data[["human_proxy"]],
    .data[["region"]],
    .data[["age"]]
  ) |>
  dplyr::count(.data[["region"]], .data[["age"]], name = "n_proxies") |>
  dplyr::filter(.data[["n_proxies"]] == length(vec_main_proxy_labels))

n_shared_exported <-
  here::here(
    "Outputs", "Tables", "H1", "Proxies", "Outcomes",
    "human_proxies__comparison_units.csv"
  ) |>
  readr::read_csv(show_col_types = FALSE, progress = FALSE) |>
  dplyr::filter(
    .data[["analysis"]] == "temporal_h1",
    .data[["gridded_support"]] == "spd_buffer",
    .data[["age_window"]] == "common_cohort"
  ) |>
  dplyr::pull("n_units")

data_exported_plotted <-
  dplyr::bind_rows(
    data_exported_units |>
      dplyr::filter(.data[["age_window"]] == "common_cohort") |>
      dplyr::semi_join(
        data_exported_shared,
        by = dplyr::join_by("region", "age")
      ),
    data_exported_units |>
      dplyr::filter(.data[["age_window"]] == "native")
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "age_window", "human_proxy", "region", "age", "predictor",
      "allocation"
    ))
  ) |>
  dplyr::rename(allocation_exported = "allocation")

data_check <-
  dplyr::bind_rows(
    plot_common[["data"]] |>
      dplyr::mutate(age_window = "common_cohort"),
    plot_native[["data"]] |>
      dplyr::mutate(age_window = "native")
  ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::all_of(c("region", "predictor")),
      .fns = base::as.character
    )
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "age_window", "human_proxy", "region", "age", "predictor",
      "allocation"
    ))
  ) |>
  dplyr::full_join(
    data_exported_plotted,
    by = dplyr::join_by(
      "age_window", "human_proxy", "region", "age", "predictor"
    )
  )

n_shared_reconstructed <-
  nrow(data_exported_shared)

n_values_checked <-
  nrow(data_check)

if (
  n_shared_exported != n_shared_units ||
    n_shared_reconstructed != n_shared_units ||
    anyNA(data_check) ||
    any(
      abs(data_check[["allocation"]] - data_check[["allocation_exported"]]) >
        1e-9
    )
) {
  cli::cli_abort(
    c(
      "The temporal figures do not match the exported compositions.",
      "i" = "Shared units in the figure: {n_shared_units}.",
      "i" = "Shared units rebuilt from the tables: {n_shared_reconstructed}.",
      "i" = "Shared units reported: {n_shared_exported}."
    )
  )
}

cli::cli_inform(
  c(
    "v" = "All {n_values_checked} plotted shares match the tables."
  )
)
