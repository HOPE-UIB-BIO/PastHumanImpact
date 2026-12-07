#' @title Summarise the fit diagnostics of the human-proxy predictor models
#' @description
#' Keep the convergence and LOO diagnostics of every temporal predictor model
#' of a human proxy from the evaluated lifecycle table, and mark the models
#' accepted for prediction despite a failed evaluation.
#' @param data_config
#' Data frame, the evaluated temporal-model lifecycle table, with columns
#' `model_id`, `variable`, `region`, `climatezone`, and the diagnostic
#' columns listed in the return value.
#' @param proxy_predictors
#' Character vector of the temporal-model variables of the human proxies.
#' @param accepted_model_ids
#' Character vector of the model IDs accepted for prediction despite a failed
#' evaluation; may be empty.
#' @return
#' A tibble with `model_id`, `variable`, `region`, `climatezone`,
#' `family_key`, `formula_text`, `is_model_eligible`, `ineligibility_reason`,
#' `n_records`, `seed_attempt`, the `last_run_*` diagnostics, `need_to_run`,
#' `need_to_be_evaluated`, `prediction_written`, and the logical
#' `is_evaluation_failure_accepted`, one row per human-proxy model, sorted by
#' variable, region, climate zone, and model ID.
#' @examples
#' \dontrun{
#' summarise_human_proxy_fit_diagnostics(
#'   data_config = data_config,
#'   proxy_predictors = c("sqrt_spd", "kk10", "hyde_3_5_land_use"),
#'   accepted_model_ids = character(0)
#' )
#' }
summarise_human_proxy_fit_diagnostics <- function(
  data_config,
  proxy_predictors,
  accepted_model_ids
) {
  assertthat::assert_that(
    is.character(accepted_model_ids),
    !anyNA(accepted_model_ids),
    msg = "`accepted_model_ids` must be a character vector without NA."
  )

  assertthat::assert_that(
    is.character(proxy_predictors),
    length(proxy_predictors) > 0L,
    !anyNA(proxy_predictors),
    msg = "`proxy_predictors` must be a non-empty character vector."
  )

  vec_columns <-
    c(
      "model_id", "variable", "region", "climatezone", "family_key",
      "formula_text", "is_model_eligible", "ineligibility_reason",
      "n_records", "seed_attempt", "last_run_date", "last_run_seed",
      "last_run_time", "last_run_rhat_test_pass", "last_run_rhat_q90",
      "last_run_rhat_max", "last_run_neff_ratio_min",
      "last_run_divergent_transitions", "last_run_max_treedepth_transitions",
      "last_run_loo_test_pass", "last_run_loo_test_value", "need_to_run",
      "need_to_be_evaluated", "prediction_written"
    )

  assertthat::assert_that(
    is.data.frame(data_config),
    all(vec_columns %in% names(data_config)),
    msg = stringr::str_c(
      "`data_config` must contain the model keys and the diagnostic",
      "columns of the evaluated lifecycle table.",
      sep = " "
    )
  )

  res <-
    data_config |>
    dplyr::filter(.data[["variable"]] %in% proxy_predictors) |>
    dplyr::select(dplyr::all_of(vec_columns)) |>
    dplyr::mutate(
      is_evaluation_failure_accepted =
        .data[["model_id"]] %in% accepted_model_ids
    ) |>
    dplyr::arrange(
      .data[["variable"]], .data[["region"]], .data[["climatezone"]],
      .data[["model_id"]]
    ) |>
    tibble::as_tibble()

  return(res)
}
