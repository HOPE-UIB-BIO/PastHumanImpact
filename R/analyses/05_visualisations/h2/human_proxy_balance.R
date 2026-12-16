#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#        Human-proxy balance of PAP interrelationships, H2
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Draws the H2 human-minus-climate balance of every main human proxy (SPD,
#   KK10 land use, HYDE 3.5 land use) in one figure with two panels. Panel A
#   shows the pooled zero-truncated balance with its 95 % bootstrap interval
#   for the native window (main) and the common cohort (check), with the
#   stability flags of each outcome class. A supplementary figure repeats
#   panel A on all groups of each outcome cell and on the groups whose
#   temporal models converged without tolerance. Panel B shows the
#   zero-truncated balance of every H2 group (the records of one region within one continental group,
#   with one H2 model each) of the outcome cells, with the area of each point
#   proportional to the weight of the group in the pooled estimate;
#   continental groups hold too few groups for an interval. Writes the group
#   balances to a table, for the overview figure of every outcome cell.
#   Reads the public targets table_h2_proxy_metrics,
#   table_h2_proxy_group_contributions, and table_h2_proxy_outcome_summary
#   of the store analyses_h2/human_proxies. Checks every plotted estimate
#   against the exported metric table, every group against the exported
#   group contributions, and that the groups of each outcome cell give back
#   its pooled estimate and number of groups.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

runner_h2_proxies <-
  "R/analyses/04_h2_multidimensional_shifts/human_proxies/00_run.R"

store_h2_proxies <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h2/human_proxies"
  )

path_figures <-
  here::here("Outputs", "Figures", "H2", "Proxies")

path_tables <-
  here::here("Outputs", "Tables", "H2", "Proxies")

vec_proxy_labels <-
  c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  )

vec_window_labels <-
  c(
    native = "Native window (main)",
    common_cohort = "Common cohort (check)"
  )

# The outcome cells: the common cohort on the groups shared by all proxies
#    and the native window on all estimable groups of each proxy.
data_cell_specs <-
  tibble::tibble(
    age_window = c("common_cohort", "native"),
    group_set = c("common_groups", "all_estimable_groups")
  )

# Each outcome cell is also shown on its converged groups only.
vec_cell_labels <-
  c(
    native__all_estimable_groups = "Native window\n(main)",
    native__all_estimable_groups_converged =
      "Native window,\nconverged groups",
    common_cohort__common_groups = "Common cohort\n(check)",
    common_cohort__common_groups_converged =
      "Common cohort,\nconverged groups"
  )

fig_name <-
  stringr::str_c(
    "h2_human_proxies",
    "human_climate_balance",
    "zero_truncated",
    "pooled_and_groups",
    sep = "__"
  )

fig_name_converged <-
  stringr::str_c(
    "h2_human_proxies",
    "human_climate_balance",
    "zero_truncated",
    "pooled__converged_groups",
    sep = "__"
  )


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_metrics <-
  load_target_store_value(
    store = store_h2_proxies,
    target_name = "table_h2_proxy_metrics",
    runner = runner_h2_proxies
  ) |>
  dplyr::filter(
    .data[["profile"]] == "zero_truncated",
    .data[["human_proxy"]] %in% names(vec_proxy_labels)
  ) |>
  dplyr::mutate(
    cell_key = stringr::str_c(
      .data[["age_window"]],
      .data[["group_set"]],
      sep = "__"
    )
  ) |>
  dplyr::filter(.data[["cell_key"]] %in% names(vec_cell_labels))

data_outcome_summary <-
  load_target_store_value(
    store = store_h2_proxies,
    target_name = "table_h2_proxy_outcome_summary",
    runner = runner_h2_proxies
  ) |>
  dplyr::filter(.data[["human_proxy"]] %in% names(vec_proxy_labels)) |>
  dplyr::select(
    dplyr::all_of(c(
      "human_proxy", "age_window", "group_set", "outcome_class"
    ))
  )

# The outcome classes are flagged when they change under the other profiles
#    or on the converged groups only; H2 has no design or robustness runs.
data_h2_flags <-
  summarise_human_proxy_outcome_flags(
    data_cells = load_target_store_value(
      store = store_h2_proxies,
      target_name = "table_h2_proxy_outcome_summary",
      runner = runner_h2_proxies
    ) |>
      dplyr::filter(.data[["human_proxy"]] %in% names(vec_proxy_labels)) |>
      dplyr::mutate(analysis = "h2"),
    data_h2_metrics = load_target_store_value(
      store = store_h2_proxies,
      target_name = "table_h2_proxy_metrics",
      runner = runner_h2_proxies
    ) |>
      dplyr::mutate(analysis = "h2")
  ) |>
  dplyr::mutate(
    continental_group = stringr::str_c(
      .data[["age_window"]],
      .data[["group_set"]],
      sep = "__"
    )
  )

data_group_contributions <-
  load_target_store_value(
    store = store_h2_proxies,
    target_name = "table_h2_proxy_group_contributions",
    runner = runner_h2_proxies
  )

assertthat::assert_that(
  !anyDuplicated(
    dplyr::select(
      data_metrics,
      dplyr::all_of(c("human_proxy", "cell_key"))
    )
  ),
  nrow(data_metrics) ==
    length(vec_proxy_labels) * length(vec_cell_labels),
  msg = stringr::str_c(
    "Each main proxy needs one zero-truncated metric per window and ",
    "group set."
  )
)


#----------------------------------------------------------#
# 2. Prepare the pooled and the group balances -----
#----------------------------------------------------------#

# The outcome cells keep their registered class; the converged cells are
#    classed by the same interval rule, as a check of the outcome cells.
data_pooled <-
  data_metrics |>
  dplyr::left_join(
    data_outcome_summary,
    by = dplyr::join_by("human_proxy", "age_window", "group_set")
  ) |>
  dplyr::mutate(
    outcome_class = dplyr::coalesce(
      .data[["outcome_class"]],
      classify_human_climate_outcome(
        lwr = .data[["lwr_95"]],
        upr = .data[["upr_95"]]
      )
    ),
    continental_group = .data[["cell_key"]],
    aggregation_level = "overall",
    interval_status = "estimated"
  )

data_outcome_cells_classed <-
  data_pooled |>
  dplyr::semi_join(
    data_cell_specs,
    by = dplyr::join_by("age_window", "group_set")
  )

assertthat::assert_that(
  nrow(data_outcome_cells_classed) ==
    length(vec_proxy_labels) * nrow(data_cell_specs),
  !anyNA(dplyr::pull(data_pooled, "outcome_class")),
  msg = "Every outcome cell needs its registered outcome class."
)

# A group enters the pooled zero-truncated estimate with its human and
#    climate contributions set to at least zero, and only when they sum to
#    more than zero; that sum is its weight in the estimate.
data_group_balances <-
  data_group_contributions |>
  dplyr::inner_join(
    data_metrics |>
      dplyr::semi_join(
        data_cell_specs,
        by = dplyr::join_by("age_window", "group_set")
      ) |>
      dplyr::distinct(
        .data[["profile_id"]],
        .data[["group_set"]],
        .data[["human_proxy"]],
        .data[["age_window"]]
      ),
    by = dplyr::join_by("profile_id", "group_set")
  ) |>
  dplyr::mutate(
    human_truncated = pmax(.data[["human"]], 0),
    climate_truncated = pmax(.data[["climate"]], 0),
    weight = .data[["human_truncated"]] + .data[["climate_truncated"]]
  ) |>
  dplyr::filter(.data[["weight"]] > 0) |>
  dplyr::mutate(
    balance = (.data[["human_truncated"]] - .data[["climate_truncated"]]) /
      .data[["weight"]]
  ) |>
  dplyr::rename(continental_group = "region")

readr::write_csv(
  x = data_group_balances |>
    dplyr::select(
      dplyr::all_of(c(
        "human_proxy", "age_window", "group_set", "continental_group",
        "climatezone", "balance", "weight"
      ))
    ) |>
    dplyr::arrange(
      .data[["human_proxy"]], .data[["age_window"]],
      .data[["continental_group"]], .data[["climatezone"]]
    ),
  file = file.path(path_tables, "h2_human_proxies__group_balances.csv")
)


#----------------------------------------------------------#
# 3. Build and save the figure -----
#----------------------------------------------------------#

vec_outcome_cell_keys <-
  stringr::str_c(
    dplyr::pull(data_cell_specs, "age_window"),
    dplyr::pull(data_cell_specs, "group_set"),
    sep = "__"
  )

plot_pooled <-
  plot_human_proxy_group_forest(
    data_group_metrics = data_pooled |>
      dplyr::filter(.data[["cell_key"]] %in% vec_outcome_cell_keys),
    proxy_labels = vec_proxy_labels,
    group_labels = vec_cell_labels[
      names(vec_cell_labels) %in% vec_outcome_cell_keys
    ],
    label_intervals = TRUE,
    x_label = stringr::str_c(
      "Pooled balance across H2 groups,\n",
      "human minus climate, zero-truncated"
    ),
    data_flags = data_h2_flags
  ) +
  ggplot2::labs(
    title = "Pooled H2 balance over all H2 groups, with 95 % interval"
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(size = text_size * 0.9),
    axis.text.y = ggplot2::element_text(lineheight = 0.85)
  )

plot_groups <-
  plot_h2_human_proxy_group_balances(
    data_group_balances = data_group_balances,
    proxy_labels = vec_proxy_labels,
    window_labels = vec_window_labels,
    x_label = "Balance of one H2 group, human minus climate, zero-truncated"
  ) +
  ggplot2::labs(
    title = stringr::str_c(
      "Balance of each H2 group (the records of one region within one ",
      "continental group)"
    )
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(size = text_size * 0.9)
  )

# The converged groups are a check of the outcome cells, shown apart.
plot_pooled_converged <-
  plot_human_proxy_group_forest(
    data_group_metrics = data_pooled,
    proxy_labels = vec_proxy_labels,
    group_labels = vec_cell_labels,
    label_intervals = TRUE,
    x_label = stringr::str_c(
      "Pooled balance across H2 groups,\n",
      "human minus climate, zero-truncated"
    )
  ) +
  ggplot2::labs(
    title = "Pooled H2 balance on all and on converged H2 groups",
    caption = stringr::str_c(
      "Intervals from groups resampled within continental groups; ",
      "colour: outcome class, converged rows classed by the same rule.\n",
      "Converged groups: without the groups whose temporal models of the ",
      "human predictor needed tolerance for sampler warnings.\n",
      "Numbers above the intervals: estimate (95 % interval)."
    )
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(size = text_size * 0.9),
    plot.caption = ggplot2::element_text(
      size = text_size * 0.7,
      colour = common_gray,
      hjust = 0
    ),
    axis.text.y = ggplot2::element_text(lineheight = 0.85)
  )

plot_h2_balance <-
  patchwork::wrap_plots(plot_pooled, plot_groups, ncol = 1) +
  patchwork::plot_layout(heights = c(1, 1.9)) +
  patchwork::plot_annotation(
    tag_levels = "A",
    caption = stringr::str_c(
      "A: intervals from groups resampled within continental groups; ",
      "colour: outcome class; letters: flags (P, profile; NC, not ",
      "converged);\nbold outline: stable, no flag. ",
      "Numbers above the intervals: estimate (95 % interval).\n",
      "B: each point is one H2 group, the pollen records of one region ",
      "(K\u00f6ppen-derived climate class) within one continental group.\n",
      "H2 fits one model per group, relating change in PAP ",
      "interrelationships to the human and climate predictors; the\n",
      "group balance is the human minus the climate share of that model. ",
      "Fill: balance (teal: climate, gold: human); area: weight\n",
      "of the group in the pooled estimate (its zero-truncated human plus ",
      "climate contribution). Native window: all estimable\n",
      "groups of each proxy; common cohort: groups shared by the three ",
      "proxies. No interval per continental group: too few groups."
    ),
    theme = ggplot2::theme(
      plot.caption = ggplot2::element_text(
        size = text_size * 0.7,
        colour = common_gray,
        hjust = 0
      )
    )
  )

dir.create(
  path = path_figures,
  recursive = TRUE,
  showWarnings = FALSE
)

save_diagnostic_figure_formats(
  fig_object = plot_h2_balance,
  fig_name = fig_name,
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["h2_proxy_balance"]],
  units = image_units
)

save_diagnostic_figure_formats(
  fig_object = plot_pooled_converged,
  fig_name = fig_name_converged,
  path_figures = path_figures,
  width = image_width_vec[["2col"]],
  height = image_height_vec[["h2_proxy_balance_converged"]],
  units = image_units
)


#----------------------------------------------------------#
# 4. Check the plotted values against the exported tables -----
#----------------------------------------------------------#

vec_check_values <-
  c("estimate", "lwr_95", "upr_95")

data_metrics_exported <-
  readr::read_csv(
    file = file.path(path_tables, "h2_human_proxies__metrics.csv"),
    show_col_types = FALSE,
    progress = FALSE
  ) |>
  dplyr::filter(.data[["profile"]] == "zero_truncated") |>
  dplyr::mutate(
    continental_group = stringr::str_c(
      .data[["age_window"]],
      .data[["group_set"]],
      sep = "__"
    )
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "human_proxy", "continental_group", vec_check_values, "n_units"
    ))
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(vec_check_values),
    names_to = "value_name",
    values_to = "value_exported"
  ) |>
  dplyr::rename(n_units_exported = "n_units")

data_pooled_check <-
  plot_pooled_converged[["data"]] |>
  dplyr::select(
    dplyr::all_of(c(
      "human_proxy", "continental_group", vec_check_values, "n_units"
    ))
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(vec_check_values),
    names_to = "value_name",
    values_to = "value"
  ) |>
  dplyr::left_join(
    data_metrics_exported,
    by = dplyr::join_by("human_proxy", "continental_group", "value_name")
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["value"]] - .data[["value_exported"]]) <= 1e-9 &
        .data[["n_units"]] == .data[["n_units_exported"]],
      FALSE
    )
  )

# The groups of each outcome cell must give back its pooled estimate and
#    its number of groups.
data_recomputed <-
  data_group_balances |>
  dplyr::summarise(
    estimate_recomputed = sum(
      .data[["human_truncated"]] - .data[["climate_truncated"]]
    ) /
      sum(.data[["weight"]]),
    n_groups = dplyr::n(),
    .by = dplyr::all_of(c("human_proxy", "age_window", "group_set"))
  ) |>
  dplyr::full_join(
    data_outcome_cells_classed |>
      dplyr::select(
        dplyr::all_of(c(
          "human_proxy", "age_window", "group_set", "estimate", "n_units"
        ))
      ),
    by = dplyr::join_by("human_proxy", "age_window", "group_set")
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["estimate_recomputed"]] - .data[["estimate"]]) <= 1e-9 &
        .data[["n_groups"]] == .data[["n_units"]],
      FALSE
    )
  )

data_groups_exported <-
  readr::read_csv(
    file = file.path(
      path_tables,
      "h2_human_proxies__group_contributions.csv"
    ),
    show_col_types = FALSE,
    progress = FALSE
  ) |>
  dplyr::rename(
    human_exported = "human",
    climate_exported = "climate"
  )

data_groups_check <-
  plot_groups[["data"]] |>
  dplyr::select(
    dplyr::all_of(c(
      "profile_id", "group_set", "continental_group", "climatezone",
      "human", "climate"
    ))
  ) |>
  dplyr::left_join(
    data_groups_exported,
    by = dplyr::join_by(
      "profile_id", "group_set", "continental_group" == "region",
      "climatezone"
    )
  ) |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["human"]] - .data[["human_exported"]]) <= 1e-9 &
        abs(.data[["climate"]] - .data[["climate_exported"]]) <= 1e-9,
      FALSE
    )
  )

n_pooled_checked <-
  nrow(data_pooled_check)

n_pooled_differing <-
  sum(!dplyr::pull(data_pooled_check, "is_same"))

n_cells_checked <-
  nrow(data_recomputed)

n_cells_differing <-
  sum(!dplyr::pull(data_recomputed, "is_same"))

n_groups_checked <-
  nrow(data_groups_check)

n_groups_differing <-
  sum(!dplyr::pull(data_groups_check, "is_same"))

if (
  n_pooled_differing > 0L ||
    n_cells_differing > 0L ||
    n_groups_differing > 0L ||
    n_pooled_checked != length(vec_proxy_labels) *
      length(vec_cell_labels) * length(vec_check_values)
) {
  cli::cli_abort(
    c(
      "The H2 balance figure does not match the exported tables.",
      "i" = "Pooled values differing: {n_pooled_differing}.",
      "i" = stringr::str_c(
        "Outcome cells not given back by their groups: ",
        "{n_cells_differing}."
      ),
      "i" = "Group contributions differing: {n_groups_differing}."
    )
  )
}

cli::cli_inform(
  c(
    "v" = "All {n_pooled_checked} pooled values match the exported table.",
    "v" = stringr::str_c(
      "The groups give back the estimate and the number of groups of all ",
      "{n_cells_checked} outcome cells."
    ),
    "v" = "All {n_groups_checked} drawn groups match the exported table."
  )
)
