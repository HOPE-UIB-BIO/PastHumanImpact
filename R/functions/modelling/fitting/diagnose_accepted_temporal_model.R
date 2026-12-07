#' @title Diagnose a temporal model accepted despite a failed evaluation
#' @description
#' Combine, for one temporal predictor model, its evaluation diagnostics,
#' the zero structure of its records, the stability of its group trend
#' across chains and divergent draws, its agreement with the observed mean,
#' and its agreement with earlier fit attempts of the same model.
#' @param model_id Character scalar, the model to diagnose.
#' @param data_config
#' Data frame, the evaluated temporal-model lifecycle table, with columns
#' `model_id`, `model_file_name`, `variable`, `region`, `climatezone`,
#' `y_var`, `group_var`, `need_to_run`, `last_run_divergent_transitions`,
#' `last_run_rhat_q90`, and `last_run_loo_test_value`.
#' @param data_temporal_model
#' Data frame of temporal-model input records with columns `variable`,
#' `region`, `climatezone`, `age`, and the response and record columns.
#' @param model_dir Character scalar, the directory of the model files.
#' @param common_window Numeric vector of two ages, the common window.
#' @param native_window Numeric vector of two ages, the native window.
#' @param max_draws Integer, the largest number of draws used for the trend.
#' @return
#' A one-row tibble with `model_id`, `variable`, `region`, `climatezone`,
#' `is_evaluation_failed`, `last_run_divergent_transitions`,
#' `last_run_rhat_q90`, `last_run_loo_test_value`, `n_previous_attempts`,
#' `min_cor_previous_attempt`, `max_diff_previous_attempt_rel_range` (`NA`
#' without earlier attempts), the columns of
#' `summarise_temporal_model_record_zeros()`, and the columns of
#' `diagnose_temporal_trend_stability()`.
#' @details
#' Earlier attempts are the other files in `model_dir` whose names start
#' with `<model_id>__attempt__`. Their trends use all their draws.
#' @examples
#' \dontrun{
#' diagnose_accepted_temporal_model(
#'   model_id = "predictor_temporal__kk10__Europe__Polar",
#'   data_config = data_config,
#'   data_temporal_model = data_temporal_model,
#'   model_dir = "Data/Temporal_models/Mods",
#'   common_window = c(2000, 8000),
#'   native_window = c(500, 8000)
#' )
#' }
diagnose_accepted_temporal_model <- function(
  model_id,
  data_config,
  data_temporal_model,
  model_dir,
  common_window,
  native_window,
  max_draws = 4000L
) {
  assertthat::assert_that(
    assertthat::is.string(model_id),
    is.data.frame(data_config),
    "model_id" %in% names(data_config),
    sum(data_config[["model_id"]] == model_id) == 1L,
    msg = "`model_id` must name exactly one row of `data_config`."
  )

  assertthat::assert_that(
    is.data.frame(data_temporal_model),
    assertthat::is.string(model_dir),
    dir.exists(model_dir),
    is.numeric(max_draws),
    length(max_draws) == 1L,
    max_draws >= 1,
    msg = stringr::str_c(
      "`data_temporal_model` must be a data frame, `model_dir` an existing",
      "directory, and `max_draws` a positive number.",
      sep = " "
    )
  )

  row_config <-
    data_config |>
    dplyr::filter(.data[["model_id"]] == .env[["model_id"]])

  mod <-
    load_brms_model_file(
      model_dir = model_dir,
      model_file_name = row_config[["model_file_name"]],
      model_id = model_id
    )

  data_new <-
    prepare_model_prediction_data(
      data_source = data_temporal_model,
      model_config_row = row_config,
      prediction_range = "group_observed"
    )

  data_divergent <-
    brms::nuts_params(mod) |>
    dplyr::filter(.data[["Parameter"]] == "divergent__")

  n_draws <-
    nrow(data_divergent)

  vec_draw_ids <-
    seq(1, n_draws, length.out = min(n_draws, max_draws)) |>
    round() |>
    unique()

  mat_trend_draws <-
    compute_temporal_model_trend_draws(
      mod = mod,
      data_new = data_new,
      draw_ids = vec_draw_ids
    )

  vec_trend <-
    colMeans(mat_trend_draws)

  y_var <-
    row_config[["y_var"]]

  group_var <-
    row_config[["group_var"]]

  data_observed <-
    data_temporal_model |>
    dplyr::filter(
      .data[["variable"]] == row_config[["variable"]],
      .data[["region"]] == row_config[["region"]],
      .data[["climatezone"]] == row_config[["climatezone"]]
    )

  data_observed_mean <-
    data_observed |>
    dplyr::summarise(
      value_mean = mean(.data[[y_var]]),
      .by = "age"
    ) |>
    dplyr::mutate(age = as.character(.data[["age"]]))

  vec_observed_mean <-
    tibble::tibble(age = colnames(mat_trend_draws)) |>
    dplyr::left_join(data_observed_mean, by = dplyr::join_by("age")) |>
    dplyr::pull("value_mean")

  data_stability <-
    diagnose_temporal_trend_stability(
      mat_trend_draws = mat_trend_draws,
      vec_chain = data_divergent[["Chain"]][vec_draw_ids],
      vec_is_divergent = data_divergent[["Value"]][vec_draw_ids] > 0,
      vec_observed_mean = vec_observed_mean
    )

  data_zeros <-
    summarise_temporal_model_record_zeros(
      data_observed = data_observed,
      y_var = y_var,
      group_var = group_var,
      common_window = common_window,
      native_window = native_window
    )

  vec_previous_files <-
    list.files(
      path = model_dir,
      pattern = stringr::str_c("^", model_id, "__attempt__")
    ) |>
    setdiff(row_config[["model_file_name"]])

  data_previous <-
    vec_previous_files |>
    purrr::map(
      .f = ~ {
        mod_previous <-
          load_brms_model_file(
            model_dir = model_dir,
            model_file_name = .x,
            model_id = model_id
          )

        vec_trend_previous <-
          compute_temporal_model_trend_draws(
            mod = mod_previous,
            data_new = data_new,
            draw_ids = NULL
          ) |>
          colMeans()

        tibble::tibble(
          cor_previous = stats::cor(vec_trend_previous, vec_trend),
          diff_previous = max(abs(vec_trend_previous - vec_trend)) /
            diff(range(vec_trend))
        )
      }
    ) |>
    dplyr::bind_rows()

  is_previous <-
    nrow(data_previous) > 0L

  res <-
    tibble::tibble(
      model_id = model_id,
      variable = row_config[["variable"]],
      region = row_config[["region"]],
      climatezone = row_config[["climatezone"]],
      is_evaluation_failed = isTRUE(row_config[["need_to_run"]]),
      last_run_divergent_transitions =
        row_config[["last_run_divergent_transitions"]],
      last_run_rhat_q90 = row_config[["last_run_rhat_q90"]],
      last_run_loo_test_value = row_config[["last_run_loo_test_value"]],
      n_previous_attempts = length(vec_previous_files),
      min_cor_previous_attempt = if (is_previous) {
        min(data_previous[["cor_previous"]])
      } else {
        NA_real_
      },
      max_diff_previous_attempt_rel_range = if (is_previous) {
        max(data_previous[["diff_previous"]])
      } else {
        NA_real_
      }
    ) |>
    dplyr::bind_cols(data_zeros, data_stability)

  return(res)
}
