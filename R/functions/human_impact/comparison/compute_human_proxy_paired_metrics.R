#' @title Compute decision metrics of two runs on their shared units
#' @description
#' Recompute the spatial or temporal H1 decision metric of a robustness run
#' and of its baseline run on the records (spatial H1) or region-by-age
#' units (temporal H1) estimable in both, so the comparison is not affected
#' by a change in the record set.
#' @param data_variant_units
#' Estimable units of the robustness run: record balances (spatial H1) or
#' unit compositions in long form (temporal H1).
#' @param data_baseline_units
#' Estimable units of the baseline run, in the same form.
#' @param analysis
#' `"spatial_h1"` (units identified by `dataset_id`) or `"temporal_h1"`
#' (units identified by `region` and `age`).
#' @param config
#' Settings list in the contract of `h1_proxy_config`: `n_bootstrap`, `seed`,
#' `permutations`, `alpha`, `min_unique_locations`,
#' `min_spatial_residual_df`, `spatial_distances_km`, and
#' `temporal_block_length`.
#' @return
#' A tibble with the decision-metric rows of both runs on the shared units,
#' with `run_role` (`"variant"` or `"baseline"`) and `n_shared_units` first.
#' @details
#' Spatial metrics come from `fit_human_proxy_spatial_decision_metric()`,
#' temporal metrics from `summarise_human_proxy_temporal_decision_metric()`,
#' with the settings of the single-proxy H1 runs. The function stops with an
#' error when the runs share no unit.
#' @examples
#' \dontrun{
#' compute_human_proxy_paired_metrics(variant, baseline, "spatial_h1", cfg)
#' }
compute_human_proxy_paired_metrics <- function(
  data_variant_units,
  data_baseline_units,
  analysis = c("spatial_h1", "temporal_h1"),
  config
) {
  analysis <-
    match.arg(analysis)

  vec_unit_columns <-
    if (
      analysis == "spatial_h1"
    ) {
      "dataset_id"
    } else {
      c("region", "age")
    }

  assertthat::assert_that(
    is.data.frame(data_variant_units),
    all(vec_unit_columns %in% names(data_variant_units)),
    is.data.frame(data_baseline_units),
    all(vec_unit_columns %in% names(data_baseline_units)),
    is.list(config),
    all(c("n_bootstrap", "seed") %in% names(config)),
    msg = "Paired-metric inputs do not satisfy the contract."
  )

  data_shared <-
    dplyr::bind_rows(
      data_variant_units |>
        dplyr::distinct(dplyr::across(dplyr::all_of(vec_unit_columns))) |>
        dplyr::mutate(.run = "variant"),
      data_baseline_units |>
        dplyr::distinct(dplyr::across(dplyr::all_of(vec_unit_columns))) |>
        dplyr::mutate(.run = "baseline")
    ) |>
    select_shared_estimable_units(
      unit_columns = vec_unit_columns,
      required_groups = c("variant", "baseline"),
      group_column = ".run"
    )

  if (
    nrow(data_shared) == 0L
  ) {
    cli::cli_abort("The two runs share no estimable unit.")
  }

  list_units <-
    list(
      variant = data_variant_units,
      baseline = data_baseline_units
    )

  res <-
    list_units |>
    purrr::imap(
      .f = ~ {
        data_kept <-
          .x |>
          dplyr::semi_join(
            data_shared,
            by = dplyr::join_by(!!!rlang::syms(vec_unit_columns))
          )

        data_metric <-
          if (
            analysis == "spatial_h1"
          ) {
            fit_human_proxy_spatial_decision_metric(
              data_records = data_kept,
              n_bootstrap = config[["n_bootstrap"]],
              seed = config[["seed"]],
              permutations = config[["permutations"]],
              alpha = config[["alpha"]],
              min_unique_locations = config[["min_unique_locations"]],
              min_residual_df = config[["min_spatial_residual_df"]],
              distance_km = config[["spatial_distances_km"]]
            )[["metric"]]
          } else {
            summarise_human_proxy_temporal_decision_metric(
              data_composition = data_kept,
              block_length = config[["temporal_block_length"]],
              n_bootstrap = config[["n_bootstrap"]],
              seed = config[["seed"]]
            )[["metric"]]
          }

        data_metric |>
          dplyr::mutate(
            run_role = .y,
            n_shared_units = nrow(data_shared),
            .before = 1L
          )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
