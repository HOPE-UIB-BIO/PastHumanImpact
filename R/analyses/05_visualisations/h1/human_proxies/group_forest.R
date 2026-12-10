#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#   Human-proxy balance of each continental group, H1
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Draws the human-minus-climate balance of every human proxy in each
#   continental group, and separately overall, with the spatial and the
#   temporal scale side by side. Each comes in two figures: the main window
#   (common cohort, units shared by SPD, KK10 land use, and HYDE 3.5 land use,
#   SPD buffer) and the native windows (all units of each run, with expert
#   events and HYDE 3.5 population added). Spatial rows show ridgelines of
#   the record balances behind each estimate. Reads the store
#   analyses_h1/human_proxy_outcomes and the spatial run stores
#   analyses_h1/<profile_id>; checks every plotted estimate and interval
#   against the exported group-metric table and every ridgeline's record
#   count against the records behind its estimate.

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

path_figures <-
  here::here("Outputs", "Figures", "H1", "Proxies", "Outcomes")

path_table_group_metrics <-
  here::here(
    "Outputs", "Tables", "H1", "Proxies", "Outcomes",
    "human_proxies__group_metrics.csv"
  )

vec_main_proxy_labels <-
  c(
    spd = "SPD",
    kk10 = "KK10 land use",
    hyde_3_5_land_use = "HYDE 3.5 land use"
  )

vec_supplementary_proxy_labels <-
  c(
    events = "Expert events",
    hyde_3_5_population = "HYDE 3.5 population"
  )

# The longest continental-group name is split so the row labels stay narrow.
vec_continent_labels <-
  region_labeller |>
  purrr::modify_at(
    .at = "Latin America",
    .f = ~ "Central &\nSouth America"
  )

vec_overall_labels <-
  c(All = "Overall")

# A ridgeline needs as many records as a spatial interval (the minimum of
#    config_h1_proxy_group_metrics in the outcome pipeline).
n_min_ridge_records <- 10L

text_caption_intervals <-
  stringr::str_c(
    "Points and lines: estimate and 95 % bootstrap interval ",
    "(spatial: records resampled within continental group and\n",
    "climate zone; temporal: moving blocks of three ages)."
  )

# The continental groups are the paper's unit of report; the overall
#    estimates get figures of their own.
data_scope_specs <-
  tibble::tibble(
    scope = c("continental_groups", "overall"),
    scope_title = c("Continental groups", "Overall"),
    group_labels = list(vec_continent_labels, vec_overall_labels),
    caption = c(
      stringr::str_c(
        text_caption_intervals, "\n",
        "Colour: side of zero of the interval, descriptive and not ",
        "adjusted for multiple groups; the registered outcome class\n",
        "applies to the overall estimates only.\n",
        "Hollow points: too few records (spatial, fewer than ",
        n_min_ridge_records, ") or units (temporal, fewer than six) ",
        "for an interval.\n",
        "Grey ridgelines: unweighted balances of the records of each ",
        "group, drawn for at least ", n_min_ridge_records, " records."
      ),
      stringr::str_c(
        text_caption_intervals, "\n",
        "Grey ridgelines: unweighted balances of all records of each proxy."
      )
    )
  )

data_window_specs <-
  tibble::tibble(
    age_window = c("common_cohort", "native"),
    record_set = c("shared_records", "all_records"),
    proxy_labels = list(
      vec_main_proxy_labels,
      c(vec_main_proxy_labels, vec_supplementary_proxy_labels)
    ),
    window_title = c(
      stringr::str_c(
        "Common cohort, 2.0\u20138.0 ka: units shared by the three main ",
        "proxies"
      ),
      "Native window of each proxy: all estimable units of each run"
    )
  )

# Heights (mm) fit five facet rows (continental groups) or one (overall) of
#    three (common cohort) or five (native) proxies.
data_figure_heights <-
  tibble::tribble(
    ~scope, ~age_window, ~height,
    "continental_groups", "common_cohort", 145,
    "continental_groups", "native", 195,
    "overall", "common_cohort", 80,
    "overall", "native", 95
  )

data_figure_specs <-
  tidyr::expand_grid(data_scope_specs, data_window_specs) |>
  dplyr::left_join(
    data_figure_heights,
    by = dplyr::join_by("scope", "age_window")
  ) |>
  dplyr::mutate(
    title = stringr::str_c(
      .data[["scope_title"]], ". ", .data[["window_title"]]
    ),
    fig_name = stringr::str_c(
      "human_proxies",
      "human_climate_balance",
      "zero_truncated",
      .data[["scope"]],
      .data[["age_window"]],
      .data[["record_set"]],
      sep = "__"
    )
  )


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_group_metrics <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "table_h1_proxy_group_metrics",
    runner = runner_h1_proxies
  )

data_group_metric_runs <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "data_h1_proxy_group_metric_runs",
    runner = runner_h1_proxies
  )

data_comparison_units <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "data_h1_proxy_comparison_units",
    runner = runner_h1_proxies
  )

# The records of each spatial cell are chosen with the rule the outcome
#    pipeline used for the group metrics, so each ridgeline shows the records
#    behind its estimate.
data_record_balances <-
  data_group_metric_runs |>
  dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
  dplyr::select(
    dplyr::all_of(c(
      "profile_id", "human_proxy", "gridded_support", "age_window",
      "record_set"
    ))
  ) |>
  purrr::pmap(
    .f = ~ load_target_store_value(
      store = resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = file.path("analyses_h1", ..1)
      ),
      target_name = "data_h1_proxy_estimable_units",
      runner = runner_h1_proxies
    ) |>
      select_human_proxy_record_set_units(
        data_comparison_units = data_comparison_units,
        record_set = ..5,
        analysis = "spatial_h1",
        gridded_support = ..3,
        age_window = ..4
      ) |>
      dplyr::mutate(
        human_proxy = ..2,
        age_window = ..4,
        record_set = ..5
      ) |>
      dplyr::select(
        dplyr::all_of(c(
          "human_proxy", "age_window", "record_set", "dataset_id", "region",
          "zero_balance"
        ))
      )
  ) |>
  dplyr::bind_rows() |>
  dplyr::rename(
    continental_group = "region",
    balance = "zero_balance"
  )


#----------------------------------------------------------#
# 2. Build and save the figures -----
#----------------------------------------------------------#

list_figures <-
  data_figure_specs |>
  dplyr::select(
    dplyr::all_of(c(
      "scope", "age_window", "record_set", "proxy_labels", "group_labels",
      "title", "caption"
    ))
  ) |>
  purrr::pmap(
    .f = ~ {
      scope <- ..1
      age_window_i <- ..2
      record_set_i <- ..3
      proxy_labels <- ..4
      group_labels <- ..5
      title <- ..6
      caption <- ..7

      data_cell_metrics <-
        data_group_metrics |>
        dplyr::filter(
          .data[["age_window"]] == age_window_i,
          .data[["record_set"]] == record_set_i
        )

      plot_spatial <-
        plot_human_proxy_group_forest(
          data_group_metrics = data_cell_metrics |>
            dplyr::filter(.data[["analysis"]] == "spatial_h1"),
          data_record_balances = data_record_balances |>
            dplyr::filter(
              .data[["age_window"]] == age_window_i,
              .data[["record_set"]] == record_set_i
            ),
          proxy_labels = proxy_labels,
          group_labels = group_labels,
          min_ridge_records = n_min_ridge_records,
          x_label = stringr::str_c(
            "Adjusted mean record balance,\n",
            "human minus climate, zero-truncated"
          )
        ) +
        ggplot2::labs(title = "Spatial H1 (among records)") +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = text_size * 0.9),
          strip.text.y = ggplot2::element_blank(),
          # Keeps the last x label clear of the first one of the next panel.
          plot.margin = ggplot2::margin(t = 5.5, r = 14, b = 5.5, l = 5.5)
        )

      plot_temporal <-
        plot_human_proxy_group_forest(
          data_group_metrics = data_cell_metrics |>
            dplyr::filter(.data[["analysis"]] == "temporal_h1"),
          proxy_labels = proxy_labels,
          group_labels = group_labels,
          x_label = stringr::str_c(
            "Pooled difference across units,\n",
            "human minus climate, zero-truncated"
          )
        ) +
        ggplot2::labs(title = "Temporal H1 (through time)") +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = text_size * 0.9),
          axis.text.y = ggplot2::element_blank(),
          axis.ticks.y = ggplot2::element_blank()
        ) +
        # Both panels carry the same legend; one copy is enough.
        ggplot2::guides(colour = "none")

      # A single facet row needs no row label; the title names it.
      if (
        identical(scope, "overall")
      ) {
        plot_temporal <-
          plot_temporal +
          ggplot2::theme(strip.text.y = ggplot2::element_blank())
      }

      res <-
        patchwork::wrap_plots(plot_spatial, plot_temporal, ncol = 2) +
        patchwork::plot_layout(guides = "collect") +
        patchwork::plot_annotation(
          title = title,
          caption = caption,
          theme = ggplot2::theme(
            plot.title = ggplot2::element_text(size = text_size),
            plot.caption = ggplot2::element_text(
              size = text_size * 0.7,
              colour = common_gray,
              hjust = 0
            )
          )
        ) &
        ggplot2::theme(legend.position = "bottom")

      list(
        figure = res,
        age_window = age_window_i,
        spatial = plot_spatial,
        temporal = plot_temporal
      )
    }
  ) |>
  rlang::set_names(dplyr::pull(data_figure_specs, "fig_name"))

dir.create(
  path = path_figures,
  recursive = TRUE,
  showWarnings = FALSE
)

data_figure_specs |>
  dplyr::select(dplyr::all_of(c("fig_name", "height"))) |>
  purrr::pwalk(
    .f = ~ save_diagnostic_figure_formats(
      fig_object = purrr::chuck(list_figures, ..1, "figure"),
      fig_name = ..1,
      path_figures = path_figures,
      width = image_width_vec[["2col"]],
      height = ..2,
      units = image_units
    )
  )


#----------------------------------------------------------#
# 3. Check the plotted values against the exported table -----
#----------------------------------------------------------#

# Every drawn estimate and interval must equal the exported group-metric
#    table, and every ridgeline must hold as many records as the estimate it
#    sits under.
vec_check_keys <-
  c("analysis", "age_window", "human_proxy", "continental_group")

vec_check_values <-
  c("estimate", "lwr_95", "upr_95")

data_plotted <-
  list_figures |>
  purrr::map(
    .f = ~ dplyr::bind_rows(
      purrr::chuck(.x, "spatial", "data") |>
        dplyr::mutate(analysis = "spatial_h1"),
      purrr::chuck(.x, "temporal", "data") |>
        dplyr::mutate(analysis = "temporal_h1")
    ) |>
      dplyr::mutate(age_window = purrr::chuck(.x, "age_window"))
  ) |>
  dplyr::bind_rows() |>
  dplyr::select(
    dplyr::all_of(c(
      vec_check_keys, vec_check_values, "n_units", "interval_status"
    ))
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(vec_check_values),
    names_to = "value_name",
    values_to = "value"
  )

data_figure_proxies <-
  data_figure_specs |>
  dplyr::mutate(human_proxy = purrr::map(.data[["proxy_labels"]], names)) |>
  dplyr::select(dplyr::all_of(c("age_window", "record_set", "human_proxy"))) |>
  tidyr::unnest(cols = dplyr::all_of("human_proxy")) |>
  dplyr::distinct()

data_exported <-
  readr::read_csv(
    file = path_table_group_metrics,
    show_col_types = FALSE,
    progress = FALSE
  ) |>
  dplyr::inner_join(
    data_figure_proxies,
    by = dplyr::join_by("age_window", "record_set", "human_proxy")
  ) |>
  dplyr::filter(
    .data[["continental_group"]] %in%
      c(names(vec_continent_labels), names(vec_overall_labels))
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      vec_check_keys, vec_check_values, "n_units", "interval_status"
    ))
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(vec_check_values),
    names_to = "value_name",
    values_to = "value"
  ) |>
  dplyr::rename(
    value_exported = "value",
    n_units_exported = "n_units",
    interval_status_exported = "interval_status"
  )

# A missing interval matches only a missing interval.
data_check <-
  dplyr::full_join(
    data_plotted,
    data_exported,
    by = dplyr::join_by(
      "analysis", "age_window", "human_proxy", "continental_group",
      "value_name"
    )
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["value"]] - .data[["value_exported"]]) <= 1e-9,
      is.na(.data[["value"]]) & is.na(.data[["value_exported"]])
    ) &
      dplyr::coalesce(
        .data[["n_units"]] == .data[["n_units_exported"]],
        FALSE
      ) &
      dplyr::coalesce(
        .data[["interval_status"]] == .data[["interval_status_exported"]],
        FALSE
      )
  )

data_ridge_check <-
  dplyr::bind_rows(
    data_record_balances |>
      dplyr::mutate(continental_group = "All"),
    data_record_balances
  ) |>
  dplyr::count(
    .data[["age_window"]],
    .data[["human_proxy"]],
    .data[["continental_group"]],
    name = "n_records"
  ) |>
  dplyr::full_join(
    data_plotted |>
      dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
      dplyr::distinct(
        .data[["age_window"]],
        .data[["human_proxy"]],
        .data[["continental_group"]],
        .data[["n_units"]]
      ),
    by = dplyr::join_by("age_window", "human_proxy", "continental_group")
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      .data[["n_records"]] == .data[["n_units"]],
      FALSE
    )
  )

n_rows_checked <-
  nrow(data_check)

n_rows_differing <-
  sum(!dplyr::pull(data_check, "is_same"))

n_ridges_checked <-
  nrow(data_ridge_check)

n_ridges_differing <-
  sum(!dplyr::pull(data_ridge_check, "is_same"))

if (
  n_rows_differing > 0L ||
    n_ridges_differing > 0L
) {
  cli::cli_abort(
    c(
      "The group figures do not match the exported group metrics.",
      "i" = "Plotted values differing from the table: {n_rows_differing}.",
      "i" = "Record counts differing from the estimates: {n_ridges_differing}."
    )
  )
}

cli::cli_inform(
  c(
    "v" = "All {n_rows_checked} plotted values match the exported table.",
    "v" = "All {n_ridges_checked} record counts match their estimates."
  )
)
