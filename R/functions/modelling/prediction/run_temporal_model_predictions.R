#' @title Run temporal-model predictions
#' @description
#' Reuse valid cached temporal predictions and regenerate only predictions that
#' are missing or stale relative to evaluated fitted models.
#' @param data_source Temporal model input data.
#' @param config_dir Existing temporal-model configuration directory.
#' @param model_dir Existing fitted-model directory.
#' @param prediction_dir Existing or creatable prediction directory.
#' @param rewrite Logical scalar forcing prediction regeneration.
#' @param max_prediction_draws Positive integer maximum posterior draws.
#' @param prediction_range Prediction support policy.
#' @param accepted_model_ids Character vector of eligible model IDs whose
#' evaluation failed but which are predicted anyway, such as models that did
#' not pass after repeated refits but whose predicted trend was checked
#' separately. The default `character(0)` accepts none.
#' @param verbose Logical scalar controlling progress messages.
#' @return Combined prediction tibble for all eligible ready models, with a
#' logical column `is_evaluation_failure_accepted` that is `TRUE` for the rows
#' of accepted models.
#' @details
#' Every eligible model that is not accepted must have passed evaluation, or
#' the function stops. Accepted models must be eligible models whose
#' evaluation failed (`need_to_run` and not `need_to_be_evaluated`), so that a
#' mistyped ID, or a model that has since passed or awaits evaluation, cannot
#' pass unnoticed.
#' @examples
#' \dontrun{
#' predictions <- run_temporal_model_predictions(
#'   data_source = model_data,
#'   config_dir = "Data/Temporal_models",
#'   model_dir = "Data/Temporal_models/Mods",
#'   prediction_dir = "Data/Temporal_models/General_trends"
#' )
#' }
run_temporal_model_predictions <- function(
  data_source,
  config_dir,
  model_dir,
  prediction_dir,
  rewrite = FALSE,
  max_prediction_draws = 1000L,
  prediction_range = "group_observed",
  accepted_model_ids = character(0),
  verbose = TRUE
) {
  assertthat::assert_that(
    is.data.frame(data_source),
    dir.exists(config_dir),
    dir.exists(model_dir),
    is.logical(rewrite),
    length(rewrite) == 1L,
    msg = "Temporal-model prediction inputs are invalid."
  )

  assertthat::assert_that(
    is.character(accepted_model_ids),
    !anyNA(accepted_model_ids),
    !anyDuplicated(accepted_model_ids),
    msg = stringr::str_c(
      "`accepted_model_ids` must be a character vector of unique,",
      "non-missing model IDs.",
      sep = " "
    )
  )

  dir.create(
    path = prediction_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  data_config <-
    RUtilpol::get_latest_file(
      file_name = "general_model_config_table",
      dir = config_dir,
      verbose = FALSE
    )

  vec_eligible_ids <-
    data_config |>
    dplyr::filter(.data[["is_model_eligible"]]) |>
    dplyr::pull(.data[["model_id"]])

  vec_failed_ids <-
    data_config |>
    dplyr::filter(
      .data[["is_model_eligible"]],
      .data[["need_to_run"]],
      !.data[["need_to_be_evaluated"]]
    ) |>
    dplyr::pull(.data[["model_id"]])

  vec_not_failed_ids <-
    setdiff(accepted_model_ids, vec_failed_ids)

  if (
    length(vec_not_failed_ids) > 0L
  ) {
    cli::cli_abort(
      c(
        stringr::str_c(
          "`accepted_model_ids` must name eligible models that failed",
          " evaluation."
        ),
        "x" = "Not failed or not eligible: {.val {vec_not_failed_ids}}."
      )
    )
  }

  data_pending <-
    data_config |>
    dplyr::filter(
      .data[["is_model_eligible"]],
      .data[["need_to_run"]] | .data[["need_to_be_evaluated"]],
      !.data[["model_id"]] %in% accepted_model_ids
    )

  assertthat::assert_that(
    nrow(data_pending) == 0L,
    msg = "Eligible temporal models must pass evaluation before prediction."
  )

  list_predictions <-
    purrr::map(
      .x = vec_eligible_ids,
      .f = ~ predict_configured_temporal_model(
        model_id = .x,
        data_source = data_source,
        config_dir = config_dir,
        model_dir = model_dir,
        prediction_dir = prediction_dir,
        rewrite = rewrite,
        max_prediction_draws = max_prediction_draws,
        prediction_range = prediction_range,
        accept_failed_evaluation = .x %in% accepted_model_ids,
        verbose = verbose
      )
    )

  data_predictions <-
    list_predictions |>
    purrr::compact() |>
    dplyr::bind_rows()

  if (
    !"model_id" %in% names(data_predictions)
  ) {
    return(data_predictions)
  }

  res_predictions <-
    data_predictions |>
    dplyr::mutate(
      is_evaluation_failure_accepted =
        .data[["model_id"]] %in% accepted_model_ids
    )

  return(res_predictions)
}
