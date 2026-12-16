#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#     Agreement of the main human proxies in spatial H1
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Maps every record of the main window (common cohort, records shared by
#   the three main proxies, SPD buffer), coloured by how many of SPD, KK10
#   land use, and HYDE 3.5 land use give the record a larger zero-truncated
#   human than climate share, and draws the same counts as one stacked bar
#   per continental group, because the map overlaps too much in Europe to
#   be read. Reads the stores analyses_h1/human_proxy_outcomes and
#   analyses_h1/human_proxy_inputs (for the common-cohort window of the
#   titles) and the spatial run stores
#   analyses_h1/<profile_id>; checks every plotted value against the
#   exported record-balance tables of the runs.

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

# Segments of the bars below this share of a bar carry no count.
min_label_share <- 0.06

path_figures <-
  here::here("Outputs", "Figures", "H1", "Proxies", "Spatial")

path_tables <-
  here::here("Outputs", "Tables", "H1", "Proxies", "Spatial")

vec_proxy_labels <-
  c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  )

data_run_specs <-
  tibble::tibble(human_proxy = names(vec_proxy_labels)) |>
  dplyr::mutate(
    profile_id = stringr::str_c(
      "within_dataset_", .data[["human_proxy"]],
      "_spd_buffer_common_cohort_time_control"
    ),
    store = purrr::map_chr(
      .data[["profile_id"]],
      ~ resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = file.path("analyses_h1", .x)
      )
    )
  )

fig_name <-
  stringr::str_c(
    "human_proxies",
    "human_dominant_record_agreement",
    "zero_truncated",
    "common_cohort",
    "shared_records",
    sep = "__"
  )

fig_name_bars <-
  stringr::str_c(
    "human_proxies",
    "human_dominant_record_agreement",
    "zero_truncated",
    "continental_groups",
    "common_cohort",
    "shared_records",
    sep = "__"
  )


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_shared_records <-
  load_target_store_value(
    store = store_outcomes,
    target_name = "table_h1_proxy_comparison_units",
    runner = runner_h1_proxies
  ) |>
  dplyr::filter(
    .data[["analysis"]] == "spatial_h1",
    .data[["gridded_support"]] == "spd_buffer",
    .data[["age_window"]] == "common_cohort"
  ) |>
  dplyr::select(dplyr::all_of("dataset_id"))

data_record_balances <-
  data_run_specs |>
  dplyr::select(dplyr::all_of(c("human_proxy", "store"))) |>
  purrr::pmap(
    .f = ~ load_target_store_value(
      store = ..2,
      target_name = "data_h1_proxy_estimable_units",
      runner = runner_h1_proxies
    ) |>
      dplyr::mutate(human_proxy = ..1, .before = 1L)
  ) |>
  dplyr::bind_rows() |>
  dplyr::semi_join(
    data_shared_records,
    by = dplyr::join_by("dataset_id")
  )

data_world <-
  ggplot2::map_data("world")

# The common-cohort window in the titles comes from the proxy
#    configuration, so the titles follow it.
text_common_window <-
  load_target_store_value(
    store = store_inputs,
    target_name = "h1_proxy_config",
    runner = runner_h1_proxies
  ) |>
  purrr::chuck("common_window_bp") |>
  scales::label_number(accuracy = 0.1, scale = 0.001)() |>
  stringr::str_c(collapse = "\u2013")


#----------------------------------------------------------#
# 2. Count the agreeing proxies -----
#----------------------------------------------------------#

data_agreement <-
  aggregate_human_proxy_record_agreement(
    data_record_balances = data_record_balances,
    proxies = names(vec_proxy_labels)
  )

# The summary uses the displayed continental-group names in the configured
#    order and keeps classes without records as zero counts.
vec_continental_group_levels <-
  c("All continental groups", base::unname(region_labeller))

table_agreement_summary <-
  dplyr::bind_rows(
    data_agreement |>
      dplyr::mutate(continental_group = "All continental groups"),
    data_agreement |>
      dplyr::mutate(
        continental_group = base::unname(region_labeller[.data[["region"]]])
      )
  ) |>
  dplyr::mutate(
    continental_group = factor(
      .data[["continental_group"]],
      levels = vec_continental_group_levels
    ),
    n_human_dominant = factor(
      .data[["n_human_dominant"]],
      levels = base::seq.int(
        from = 0L,
        to = length(vec_proxy_labels)
      )
    )
  ) |>
  dplyr::count(
    .data[["continental_group"]],
    .data[["n_human_dominant"]],
    name = "n_records",
    .drop = FALSE
  ) |>
  dplyr::filter(
    .data[["continental_group"]] %in% c(
      "All continental groups",
      region_labeller[unique(data_agreement[["region"]])]
    )
  ) |>
  dplyr::mutate(
    share_records = .data[["n_records"]] / sum(.data[["n_records"]]),
    .by = "continental_group"
  ) |>
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::all_of(c("continental_group", "n_human_dominant")),
      .fns = base::as.character
    )
  ) |>
  dplyr::mutate(
    n_human_dominant = base::as.integer(.data[["n_human_dominant"]]),
    n_proxies = length(vec_proxy_labels),
    .after = "n_human_dominant"
  )


#----------------------------------------------------------#
# 3. Build and save the map -----
#----------------------------------------------------------#

plot_agreement <-
  plot_human_proxy_agreement_map(
    data_agreement = data_agreement,
    world_map = data_world
  ) +
  ggplot2::labs(
    title = stringr::str_c(
      "Common cohort, ", text_common_window, " ka: ", nrow(data_agreement),
      " records shared by ",
      stringr::str_c(vec_proxy_labels, collapse = ", ")
    )
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      size = text_size,
      colour = common_gray
    )
  )

dir.create(
  path = path_figures,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  path = path_tables,
  recursive = TRUE,
  showWarnings = FALSE
)

save_diagnostic_figure_formats(
  fig_object = plot_agreement,
  fig_name = fig_name,
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["world_map_2col"]],
  units = image_units
)

# The exported table names the geographical levels as in the figures: the
#    legacy `region` column holds the continental group and `climatezone`
#    the region.
data_agreement_export <-
  data_agreement |>
  dplyr::rename(
    continental_group = "region",
    region = "climatezone"
  ) |>
  dplyr::mutate(
    continental_group = base::unname(
      region_labeller[.data[["continental_group"]]]
    )
  )

readr::write_csv(
  x = data_agreement_export,
  file = file.path(
    path_tables,
    "human_proxies__human_dominant_record_agreement__records.csv"
  )
)

readr::write_csv(
  x = table_agreement_summary,
  file = file.path(
    path_tables,
    "human_proxies__human_dominant_record_agreement__summary.csv"
  )
)


#----------------------------------------------------------#
# 4. Build and save the bars per continental group -----
#----------------------------------------------------------#

# The bars read the exported summary, so the figure shows the counts of the
#    table; the all-groups row is left out because the figure shows
#    continental groups only.
plot_agreement_bars <-
  plot_human_proxy_agreement_bars(
    data_agreement_summary = table_agreement_summary,
    min_label_share = min_label_share
  ) +
  ggplot2::labs(
    title = stringr::str_c(
      "Common cohort, ", text_common_window, " ka: ", nrow(data_agreement),
      " records shared by the three main proxies"
    ),
    caption = stringr::str_c(
      "Numbers in the bars: records per class; segments below ",
      scales::label_percent(accuracy = 1, suffix = " %")(min_label_share),
      " are not labelled."
    )
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      size = text_size,
      colour = common_gray
    ),
    plot.caption = ggplot2::element_text(
      size = text_size * 0.7,
      colour = common_gray,
      hjust = 0
    )
  )

save_diagnostic_figure_formats(
  fig_object = plot_agreement_bars,
  fig_name = fig_name_bars,
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["agreement_bars_2col"]],
  units = image_units
)


#----------------------------------------------------------#
# 5. Check the plotted values against the exported tables -----
#----------------------------------------------------------#

# The record balances exported by each run are filtered with the rule the
#    runs use for estimable records; the records shared by all three proxies
#    and their counts must equal what the map shows.
data_exported_balances <-
  data_run_specs |>
  dplyr::select(dplyr::all_of(c("human_proxy", "profile_id"))) |>
  purrr::pmap(
    .f = ~ here::here(
      "Outputs", "Tables", "H1", "Proxies", ..2,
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
      dplyr::mutate(human_proxy = ..1, .before = 1L)
  ) |>
  dplyr::bind_rows()

data_exported_shared <-
  data_exported_balances |>
  dplyr::count(.data[["dataset_id"]], name = "n_proxies_estimable") |>
  dplyr::filter(
    .data[["n_proxies_estimable"]] == length(vec_proxy_labels)
  )

n_shared_exported <-
  here::here(
    "Outputs", "Tables", "H1", "Proxies", "Outcomes",
    "human_proxies__comparison_units.csv"
  ) |>
  readr::read_csv(show_col_types = FALSE, progress = FALSE) |>
  dplyr::filter(
    .data[["analysis"]] == "spatial_h1",
    .data[["gridded_support"]] == "spd_buffer",
    .data[["age_window"]] == "common_cohort"
  ) |>
  dplyr::pull("n_units")

# The coordinates must agree between the proxies of a record, so the first
#    value of each record is compared with the mapped position.
data_exported_counts <-
  data_exported_balances |>
  dplyr::semi_join(
    data_exported_shared,
    by = dplyr::join_by("dataset_id")
  ) |>
  dplyr::summarise(
    n_human_dominant_exported = base::as.integer(
      sum(.data[["zero_balance"]] > 0)
    ),
    n_positions_exported = dplyr::n_distinct(
      .data[["long"]],
      .data[["lat"]]
    ),
    long_exported = dplyr::first(.data[["long"]]),
    lat_exported = dplyr::first(.data[["lat"]]),
    .by = "dataset_id"
  )

data_check <-
  plot_agreement[["data"]] |>
  dplyr::select(
    dplyr::all_of(c("dataset_id", "long", "lat", "n_human_dominant"))
  ) |>
  dplyr::full_join(
    data_exported_counts,
    by = dplyr::join_by("dataset_id")
  )

n_mapped <-
  nrow(data_agreement)

n_shared_reconstructed <-
  nrow(data_exported_shared)

if (
  n_shared_exported != n_mapped ||
    n_shared_reconstructed != n_mapped ||
    anyNA(data_check) ||
    any(
      data_check[["n_human_dominant"]] !=
        data_check[["n_human_dominant_exported"]]
    ) ||
    any(data_check[["n_positions_exported"]] != 1L) ||
    any(abs(data_check[["long"]] - data_check[["long_exported"]]) > 1e-9) ||
    any(abs(data_check[["lat"]] - data_check[["lat_exported"]]) > 1e-9)
) {
  cli::cli_abort(
    c(
      "The agreement map does not match the exported record balances.",
      "i" = "Mapped records: {n_mapped}.",
      "i" = "Shared records rebuilt from the tables: {n_shared_reconstructed}.",
      "i" = "Shared records reported: {n_shared_exported}."
    )
  )
}

# Every bar must hold the records of its continental group on the map,
#    class by class.
data_bar_check <-
  data_agreement |>
  dplyr::mutate(
    continental_group = base::unname(region_labeller[.data[["region"]]])
  ) |>
  dplyr::count(
    .data[["continental_group"]],
    .data[["n_human_dominant"]],
    name = "n_records_mapped"
  ) |>
  dplyr::full_join(
    plot_agreement_bars[["data"]] |>
      dplyr::filter(.data[["n_records"]] > 0L) |>
      dplyr::select(
        dplyr::all_of(c(
          "continental_group", "n_human_dominant", "n_records"
        ))
      ),
    by = dplyr::join_by("continental_group", "n_human_dominant")
  )

n_bar_records <-
  sum(dplyr::pull(plot_agreement_bars[["data"]], "n_records"))

if (
  anyNA(data_bar_check) ||
    any(
      data_bar_check[["n_records_mapped"]] != data_bar_check[["n_records"]]
    ) ||
    n_bar_records != n_mapped
) {
  cli::cli_abort(
    c(
      "The agreement bars do not match the mapped records.",
      "i" = "Records in the bars: {n_bar_records}; mapped: {n_mapped}."
    )
  )
}

cli::cli_inform(
  c(
    "v" = "Positions and counts of all {n_mapped} records match the tables.",
    "v" = "The bars hold the same {n_bar_records} records as the map."
  )
)
