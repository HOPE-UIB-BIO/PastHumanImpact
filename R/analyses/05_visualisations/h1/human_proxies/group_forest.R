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
#   events and HYDE 3.5 population added as supplementary proxies). Each
#   scale also gets a continental figure of the main proxies with the two
#   windows side by side. Spatial rows show ridgelines of the record
#   balances behind each estimate. Reads
#   the public targets table_h1_proxy_group_metrics and
#   table_h1_proxy_comparison_units of the store
#   analyses_h1/human_proxy_outcomes, h1_proxy_config of the store
#   analyses_h1/human_proxy_inputs, and data_h1_proxy_estimable_units of the
#   spatial run stores analyses_h1/<profile_id>. Checks every plotted
#   estimate and interval against the exported group-metric table, every
#   ridgeline's record count against its estimate, and every record balance
#   of a ridgeline against the record balances exported by its run.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

runner_h1_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

store_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

path_figures <-
  here::here("Outputs", "Figures", "H1", "Proxies", "Outcomes")

path_tables_proxies <-
  here::here("Outputs", "Tables", "H1", "Proxies")

path_table_group_metrics <-
  file.path(
    path_tables_proxies, "Outcomes", "human_proxies__group_metrics.csv"
  )

vec_main_proxy_labels <-
  c(
    spd = "SPD",
    kk10 = "KK10 land use",
    hyde_3_5_land_use = "HYDE 3.5 land use"
  )

vec_supplementary_proxy_labels <-
  c(
    events = "Expert events\n(supplementary)",
    hyde_3_5_population = "HYDE 3.5 population\n(supplementary)"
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


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_group_metrics <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "table_h1_proxy_group_metrics",
    runner = runner_h1_proxies
  )

list_proxy_config <-
  load_target_store_value(
    store = store_inputs,
    target_name = "h1_proxy_config",
    runner = runner_h1_proxies
  )

# The common-cohort window in the titles comes from the proxy
#    configuration, so the titles follow it.
text_common_window <-
  list_proxy_config |>
  purrr::chuck("common_window_bp") |>
  scales::label_number(accuracy = 0.1, scale = 0.001)() |>
  stringr::str_c(collapse = "\u2013")

# The published shared records are nested back into one row per comparison
#    set, the form the record-set rule of the outcome pipeline reads.
data_comparison_units <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "table_h1_proxy_comparison_units",
    runner = runner_h1_proxies
  ) |>
  dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
  dplyr::select(
    dplyr::all_of(c(
      "gridded_support", "age_window", "analysis", "dataset_id"
    ))
  ) |>
  tidyr::nest(units = dplyr::all_of("dataset_id"))

# The spatial runs behind the plotted estimates, one per proxy, window, and
#    record set.
data_spatial_runs <-
  data_group_metrics |>
  dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
  dplyr::distinct(
    .data[["profile_id"]],
    .data[["human_proxy"]],
    .data[["gridded_support"]],
    .data[["age_window"]],
    .data[["record_set"]]
  )

# The records of each spatial cell are chosen with the rule the outcome
#    pipeline used for the group metrics, so each ridgeline shows the records
#    behind its estimate.
data_record_balances <-
  data_spatial_runs |>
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

# The minimum units for an interval come from the exported table; the
#    spatial minimum also sets the minimum records for a ridgeline.
data_min_units <-
  data_group_metrics |>
  dplyr::distinct(.data[["analysis"]], .data[["min_units"]])

assertthat::assert_that(
  !anyDuplicated(dplyr::pull(data_min_units, "analysis")),
  all(
    c("spatial_h1", "temporal_h1") %in% dplyr::pull(data_min_units, "analysis")
  ),
  msg = "Each scale must have one minimum number of units for an interval."
)

n_min_records <-
  data_min_units |>
  dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
  dplyr::pull("min_units")

n_min_temporal_units <-
  data_min_units |>
  dplyr::filter(.data[["analysis"]] == "temporal_h1") |>
  dplyr::pull("min_units")

n_block_length <-
  purrr::chuck(list_proxy_config, "temporal_block_length")

text_caption_intervals <-
  stringr::str_c(
    "Points and lines: estimate and 95 % bootstrap interval ",
    "(spatial: records resampled within continental group and region;\n",
    "temporal: moving blocks of ", n_block_length, " ages)."
  )

# The continental groups are the paper's unit of report; the overall
#    estimates get figures of their own, with their intervals printed
#    because they are too narrow to read.
data_scope_specs <-
  tibble::tibble(
    scope = c("continental_groups", "overall"),
    scope_title = c("Continental groups", "Overall"),
    group_labels = list(vec_continent_labels, vec_overall_labels),
    label_intervals = c(FALSE, TRUE),
    height_scope = c("group_forest_continents", "group_forest_overall"),
    caption = c(
      stringr::str_c(
        text_caption_intervals, "\n",
        "Colour: side of zero of the interval, descriptive and not ",
        "adjusted for multiple groups; the registered outcome class\n",
        "applies to the overall estimates only.\n",
        "Hollow points: too few records (spatial, fewer than ",
        n_min_records, ") or units (temporal, fewer than ",
        n_min_temporal_units, ") for an interval.\n",
        "Grey ridgelines: unweighted balances of the records of each ",
        "group, drawn for at least ", n_min_records, " records."
      ),
      stringr::str_c(
        text_caption_intervals, "\n",
        "Numbers above the intervals: estimate (95 % interval).\n",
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
    height_proxies = c("3proxies", "5proxies"),
    window_title = c(
      stringr::str_c(
        "Common cohort, ", text_common_window, " ka: units shared by the ",
        "three main proxies"
      ),
      "Native window of each proxy: all estimable units of each run"
    )
  )

data_figure_specs <-
  tidyr::expand_grid(data_scope_specs, data_window_specs) |>
  dplyr::mutate(
    height = unname(
      image_height_vec[
        stringr::str_c(
          .data[["height_scope"]], "_", .data[["height_proxies"]]
        )
      ]
    ),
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

assertthat::assert_that(
  !anyNA(dplyr::pull(data_figure_specs, "height")),
  msg = "Every group forest figure needs its height in 'image_height_vec'."
)

list_figures <-
  data_figure_specs |>
  dplyr::select(
    dplyr::all_of(c(
      "scope", "age_window", "record_set", "proxy_labels", "group_labels",
      "label_intervals", "title", "caption"
    ))
  ) |>
  purrr::pmap(
    .f = ~ {
      scope <- ..1

      age_window_i <- ..2

      record_set_i <- ..3

      proxy_labels <- ..4

      group_labels <- ..5

      is_labelled <- ..6

      title <- ..7

      caption <- ..8

      data_cell_metrics <-
        data_group_metrics |>
        dplyr::filter(
          .data[["age_window"]] == age_window_i,
          .data[["record_set"]] == record_set_i
        )

      # A single facet row needs no row label; the title names it.
      theme_spatial_strip <-
        if (
          identical(scope, "overall")
        ) {
          ggplot2::theme(strip.text.y.left = ggplot2::element_blank())
        } else {
          NULL
        }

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
          min_ridge_records = n_min_records,
          label_intervals = is_labelled,
          x_label = stringr::str_c(
            "Adjusted mean record balance,\n",
            "human minus climate, zero-truncated"
          )
        ) +
        ggplot2::labs(title = "Spatial H1 (among records)") +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = text_size * 0.9),
          # The right panel carries the proxy labels for both.
          axis.text.y = ggplot2::element_blank(),
          axis.ticks.y = ggplot2::element_blank(),
          axis.line.y = ggplot2::element_blank(),
          # Keeps the last x label clear of the first one of the next panel.
          plot.margin = ggplot2::margin(t = 5.5, r = 14, b = 5.5, l = 5.5)
        ) +
        theme_spatial_strip

      plot_temporal <-
        plot_human_proxy_group_forest(
          data_group_metrics = data_cell_metrics |>
            dplyr::filter(.data[["analysis"]] == "temporal_h1"),
          proxy_labels = proxy_labels,
          group_labels = group_labels,
          label_intervals = is_labelled,
          x_label = stringr::str_c(
            "Pooled difference across units,\n",
            "human minus climate, zero-truncated"
          )
        ) +
        ggplot2::labs(title = "Temporal H1 (through time)") +
        # The left panel carries the group labels for both.
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = text_size * 0.9),
          strip.text.y.left = ggplot2::element_blank(),
          # Tight lines keep the two-line proxy labels within their rows.
          axis.text.y = ggplot2::element_text(lineheight = 0.85)
        ) +
        # Both panels carry the same legend; one copy is enough.
        ggplot2::guides(colour = "none")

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
# 3. Build and save the figures per scale -----
#----------------------------------------------------------#

# Each scale also gets its own continental figure with the two windows side
#    by side, so the main window and the extension of every main proxy are
#    read together. The supplementary proxies stay in the native-window
#    figure above.
data_panel_specs <-
  data_window_specs |>
  dplyr::select(dplyr::all_of(c("age_window", "record_set"))) |>
  dplyr::mutate(
    panel_title = c(
      stringr::str_c("Common cohort, ", text_common_window, " ka (main)"),
      "Native window of each proxy (extension)"
    )
  )

data_scale_specs <-
  tibble::tibble(
    analysis = c("spatial_h1", "temporal_h1"),
    scale_title = c(
      "Spatial H1 (among records), continental groups",
      "Temporal H1 (through time), continental groups"
    ),
    x_label = c(
      stringr::str_c(
        "Adjusted mean record balance,\n",
        "human minus climate, zero-truncated"
      ),
      stringr::str_c(
        "Pooled difference across units,\n",
        "human minus climate, zero-truncated"
      )
    ),
    caption = c(
      stringr::str_c(
        "Points and lines: estimate and 95 % bootstrap interval ",
        "(records resampled within continental group and region).\n",
        "Colour: side of zero of the interval, descriptive and not ",
        "adjusted for multiple groups.\n",
        "Hollow points: fewer than ", n_min_records,
        " records, too few for an interval.\n",
        "Grey ridgelines: unweighted balances of the records of each ",
        "group, drawn for at least ", n_min_records, " records.\n",
        "Common cohort: records shared by the three main proxies; native ",
        "window: all estimable records of each proxy."
      ),
      stringr::str_c(
        "Points and lines: estimate and 95 % bootstrap interval ",
        "(moving blocks of ", n_block_length, " ages).\n",
        "Colour: side of zero of the interval, descriptive and not ",
        "adjusted for multiple groups.\n",
        "Hollow points: fewer than ", n_min_temporal_units,
        " units, too few for an interval.\n",
        "Common cohort: units shared by the three main proxies; native ",
        "window: all estimable units of each proxy."
      )
    )
  ) |>
  dplyr::mutate(
    fig_name = stringr::str_c(
      "human_proxies",
      "human_climate_balance",
      "zero_truncated",
      "continental_groups",
      .data[["analysis"]],
      "by_window",
      sep = "__"
    )
  )

list_scale_figures <-
  data_scale_specs |>
  dplyr::select(
    dplyr::all_of(c("analysis", "scale_title", "x_label", "caption"))
  ) |>
  purrr::pmap(
    .f = ~ {
      analysis_i <- ..1

      scale_title <- ..2

      x_label_i <- ..3

      caption <- ..4

      # Ridgelines show record balances, which only the spatial scale has.
      data_balances_scale <-
        if (
          identical(analysis_i, "spatial_h1")
        ) {
          data_record_balances
        } else {
          NULL
        }

      list_panels <-
        data_panel_specs |>
        purrr::pmap(
          .f = ~ {
            age_window_j <- ..1

            record_set_j <- ..2

            panel_title <- ..3

            data_balances_panel <-
              if (
                is.null(data_balances_scale)
              ) {
                NULL
              } else {
                data_balances_scale |>
                  dplyr::filter(
                    .data[["age_window"]] == age_window_j,
                    .data[["record_set"]] == record_set_j
                  )
              }

            plot_human_proxy_group_forest(
              data_group_metrics = data_group_metrics |>
                dplyr::filter(
                  .data[["analysis"]] == analysis_i,
                  .data[["age_window"]] == age_window_j,
                  .data[["record_set"]] == record_set_j
                ),
              data_record_balances = data_balances_panel,
              proxy_labels = vec_main_proxy_labels,
              group_labels = vec_continent_labels,
              min_ridge_records = n_min_records,
              x_label = x_label_i
            ) +
              ggplot2::labs(title = panel_title) +
              ggplot2::theme(
                plot.title = ggplot2::element_text(size = text_size * 0.9)
              )
          }
        ) |>
        rlang::set_names(dplyr::pull(data_panel_specs, "age_window"))

      plot_common <-
        purrr::chuck(list_panels, "common_cohort") +
        # The right panel carries the proxy labels for both.
        ggplot2::theme(
          axis.text.y = ggplot2::element_blank(),
          axis.ticks.y = ggplot2::element_blank(),
          axis.line.y = ggplot2::element_blank(),
          plot.margin = ggplot2::margin(t = 5.5, r = 14, b = 5.5, l = 5.5)
        )

      plot_native <-
        purrr::chuck(list_panels, "native") +
        # The left panel carries the group labels for both.
        ggplot2::theme(
          strip.text.y.left = ggplot2::element_blank()
        ) +
        # Both panels carry the same legend; one copy is enough.
        ggplot2::guides(colour = "none")

      res <-
        patchwork::wrap_plots(plot_common, plot_native, ncol = 2) +
        patchwork::plot_layout(guides = "collect") +
        patchwork::plot_annotation(
          title = scale_title,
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
        panels = list_panels
      )
    }
  ) |>
  rlang::set_names(dplyr::pull(data_scale_specs, "fig_name"))

dplyr::pull(data_scale_specs, "fig_name") |>
  purrr::walk(
    .f = ~ save_diagnostic_figure_formats(
      fig_object = purrr::chuck(list_scale_figures, .x, "figure"),
      fig_name = .x,
      path_figures = path_figures,
      width = image_width_vec[["2col"]],
      height = image_height_vec[["group_forest_continents_3proxies"]],
      units = image_units
    )
  )

# The panels keep the metric columns, so their values enter the check below
#    together with those of the window figures.
data_plotted_by_scale <-
  list_scale_figures |>
  purrr::map(.f = ~ purrr::chuck(.x, "panels")) |>
  purrr::list_flatten() |>
  purrr::map(.f = ~ purrr::chuck(.x, "data")) |>
  dplyr::bind_rows()


#----------------------------------------------------------#
# 4. Check the plotted values against the exported tables -----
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
  dplyr::bind_rows(data_plotted_by_scale) |>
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

# A proxy missing from both the figures and the table would pass the
#    comparison above, so every labelled proxy must appear on both scales
#    with the overall estimate and every continental group.
data_expected <-
  data_figure_proxies |>
  tidyr::expand_grid(
    analysis = c("spatial_h1", "temporal_h1"),
    continental_group = c(
      names(vec_continent_labels),
      names(vec_overall_labels)
    ),
    value_name = vec_check_values
  )

data_missing <-
  dplyr::anti_join(
    data_expected,
    data_check,
    by = dplyr::join_by(
      "analysis", "age_window", "human_proxy", "continental_group",
      "value_name"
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

# The record balances exported by each spatial run are filtered with the
#    rule the runs use for estimable records. A shared record is estimable
#    in every run of its comparison set; the ridgelines must hold exactly
#    these records, with their exported balances and continental groups.
data_exported_balances <-
  data_spatial_runs |>
  purrr::pmap(
    .f = ~ file.path(
      path_tables_proxies, ..1,
      "human_proxy__record_balances__time_control.csv"
    ) |>
      readr::read_csv(
        col_types = readr::cols(
          dataset_id = readr::col_character(),
          .default = readr::col_guess()
        ),
        progress = FALSE
      ) |>
      filter_estimable_balance_records() |>
      dplyr::mutate(
        human_proxy = ..2,
        gridded_support = ..3,
        age_window = ..4,
        record_set = ..5
      )
  ) |>
  dplyr::bind_rows() |>
  dplyr::mutate(
    n_runs = dplyr::n_distinct(.data[["human_proxy"]]),
    .by = dplyr::all_of(c("gridded_support", "age_window", "record_set"))
  ) |>
  dplyr::mutate(
    n_runs_estimable = dplyr::n(),
    .by = dplyr::all_of(c(
      "gridded_support", "age_window", "record_set", "dataset_id"
    ))
  ) |>
  dplyr::filter(
    .data[["record_set"]] == "all_records" |
      .data[["n_runs_estimable"]] == .data[["n_runs"]]
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "human_proxy", "age_window", "record_set", "dataset_id", "region",
      "zero_balance"
    ))
  ) |>
  dplyr::rename(
    continental_group_exported = "region",
    balance_exported = "zero_balance"
  )

data_balance_check <-
  data_record_balances |>
  dplyr::mutate(dataset_id = as.character(.data[["dataset_id"]])) |>
  dplyr::full_join(
    data_exported_balances,
    by = dplyr::join_by(
      "human_proxy", "age_window", "record_set", "dataset_id"
    )
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["balance"]] - .data[["balance_exported"]]) <= 1e-9 &
        .data[["continental_group"]] ==
          .data[["continental_group_exported"]],
      FALSE
    )
  )

n_rows_checked <-
  nrow(data_check)

n_rows_differing <-
  sum(!dplyr::pull(data_check, "is_same"))

n_rows_expected <-
  nrow(data_expected)

n_rows_missing <-
  nrow(data_missing)

n_ridges_checked <-
  nrow(data_ridge_check)

n_ridges_differing <-
  sum(!dplyr::pull(data_ridge_check, "is_same"))

n_balances_checked <-
  nrow(data_balance_check)

n_balances_differing <-
  sum(!dplyr::pull(data_balance_check, "is_same"))

if (
  n_rows_differing > 0L ||
    n_rows_missing > 0L ||
    n_ridges_differing > 0L ||
    n_balances_differing > 0L
) {
  cli::cli_abort(
    c(
      "The group figures do not match the exported tables.",
      "i" = "Plotted values differing from the table: {n_rows_differing}.",
      "i" = stringr::str_c(
        "Expected values missing from both the figures and the table: ",
        "{n_rows_missing}."
      ),
      "i" = "Record counts differing from the estimates: {n_ridges_differing}.",
      "i" = stringr::str_c(
        "Record balances differing from the exported run tables: ",
        "{n_balances_differing}."
      )
    )
  )
}

cli::cli_inform(
  c(
    "v" = "All {n_rows_checked} plotted values match the exported table.",
    "v" = stringr::str_c(
      "All {n_rows_expected} expected values (labelled proxies, both ",
      "scales, overall and every group) are present."
    ),
    "v" = "All {n_ridges_checked} record counts match their estimates.",
    "v" = stringr::str_c(
      "All {n_balances_checked} record balances match the exported run ",
      "tables."
    )
  )
)
