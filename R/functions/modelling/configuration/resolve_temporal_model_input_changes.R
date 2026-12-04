#' @title Resolve temporal-model input changes
#' @description
#' Compare the saved input hash of each temporal model with the hash of its
#' current input data, and flag eligible models whose data changed for
#' refitting while keeping their configured sampler settings.
#' @param data_config
#' Reconciled temporal-model configuration with `model_id`,
#' `input_data_hash`, `is_active_model`, `is_model_eligible`, `need_to_run`,
#' `need_to_be_evaluated`, `prediction_written`, and `model_columns`.
#' @param data_input_hashes
#' Per-model input hashes from `compute_temporal_model_input_hashes()`, with
#' `model_columns` and `input_data_hash`, one row per model.
#' @param legacy_input_hash
#' Character scalar. Hash of the whole current input file. A saved hash equal
#' to it is a legacy whole-file hash recorded when the model was configured
#' from the same file, so the model's data are unchanged.
#' @param model_columns
#' Character vector of the columns that identify one model in both inputs.
#' @param verbose
#' Logical. If `TRUE` (default), the numbers of changed and migrated models
#' are reported with `cli`.
#' @return
#' `data_config` with the same rows and columns. `input_data_hash` holds the
#' current per-model hash for every model found in `data_input_hashes`.
#' For models whose input changed, `need_to_run` equals `is_model_eligible`
#' and `need_to_be_evaluated` and `prediction_written` are `FALSE`.
#' @details
#' A model's input is unchanged when its saved hash equals its current hash,
#' or equals `legacy_input_hash` (migration from the whole-file hash). Any
#' other saved hash, including a missing one, counts as changed. Inactive
#' models without a row in `data_input_hashes` are returned unchanged; an
#' active model without a row stops with an error, because its input could
#' not be checked. Sampler settings, seeds, and run records are never
#' modified.
#' @examples
#' \dontrun{
#' data_config_resolved <- resolve_temporal_model_input_changes(
#'   data_config = data_config,
#'   data_input_hashes = data_input_hashes,
#'   legacy_input_hash = temporal_model_input_hash
#' )
#' }
resolve_temporal_model_input_changes <- function(
  data_config,
  data_input_hashes,
  legacy_input_hash,
  model_columns = c("analysis", "variable", "region", "climatezone"),
  verbose = TRUE
) {
  vec_config_columns <-
    c(
      "model_id",
      "input_data_hash",
      "is_active_model",
      "is_model_eligible",
      "need_to_run",
      "need_to_be_evaluated",
      "prediction_written",
      model_columns
    )

  assertthat::assert_that(
    is.data.frame(data_config),
    is.data.frame(data_input_hashes),
    msg = "`data_config` and `data_input_hashes` must be data frames."
  )

  assertthat::assert_that(
    all(vec_config_columns %in% names(data_config)),
    all(c(model_columns, "input_data_hash") %in% names(data_input_hashes)),
    msg = "Temporal-model input change inputs miss required columns."
  )

  assertthat::assert_that(
    !anyDuplicated(
      dplyr::select(data_input_hashes, dplyr::all_of(model_columns))
    ),
    msg = "`data_input_hashes` must have one row per model."
  )

  assertthat::assert_that(
    is.character(legacy_input_hash),
    length(legacy_input_hash) == 1L,
    !is.na(legacy_input_hash),
    nzchar(legacy_input_hash),
    msg = "`legacy_input_hash` must be a non-missing character scalar."
  )

  assertthat::assert_that(
    is.logical(verbose),
    length(verbose) == 1L,
    !is.na(verbose),
    msg = "`verbose` must be TRUE or FALSE."
  )

  data_joined <-
    data_config |>
    dplyr::left_join(
      data_input_hashes |>
        dplyr::select(dplyr::all_of(c(model_columns, "input_data_hash"))) |>
        dplyr::rename(current_input_hash = "input_data_hash"),
      by = dplyr::join_by(!!!rlang::syms(model_columns)),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      saved_input_hash = as.character(.data[["input_data_hash"]]),
      has_current_hash = !is.na(.data[["current_input_hash"]]),
      is_same_hash = dplyr::coalesce(
        .data[["saved_input_hash"]] == .data[["current_input_hash"]],
        FALSE
      ),
      is_legacy_match = .data[["has_current_hash"]] &
        dplyr::coalesce(
          .data[["saved_input_hash"]] == legacy_input_hash,
          FALSE
        ),
      is_input_changed = .data[["has_current_hash"]] &
        !.data[["is_same_hash"]] &
        !.data[["is_legacy_match"]]
    )

  vec_unchecked_models <-
    data_joined |>
    dplyr::filter(
      .data[["is_active_model"]] %in% TRUE,
      !.data[["has_current_hash"]]
    ) |>
    dplyr::pull(.data[["model_id"]])

  if (
    length(vec_unchecked_models) > 0L
  ) {
    cli::cli_abort(
      c(
        "Active temporal models have no current input hash.",
        "i" = "Check that the model columns match between configuration
          and input data.",
        "x" = "Models: {.val {utils::head(vec_unchecked_models, 5)}}."
      )
    )
  }

  # Changed or migrated models carry the current per-model hash; changed
  #   models are refitted (if eligible) with their configured settings kept.
  res_config <-
    data_joined |>
    dplyr::mutate(
      input_data_hash = dplyr::if_else(
        .data[["has_current_hash"]],
        .data[["current_input_hash"]],
        .data[["saved_input_hash"]]
      ),
      need_to_run = dplyr::if_else(
        .data[["is_input_changed"]],
        .data[["is_model_eligible"]] %in% TRUE,
        .data[["need_to_run"]]
      ),
      need_to_be_evaluated = dplyr::if_else(
        .data[["is_input_changed"]],
        FALSE,
        .data[["need_to_be_evaluated"]]
      ),
      prediction_written = dplyr::if_else(
        .data[["is_input_changed"]],
        FALSE,
        .data[["prediction_written"]]
      )
    ) |>
    dplyr::select(dplyr::all_of(names(data_config)))

  if (
    isTRUE(verbose)
  ) {
    n_changed <-
      sum(data_joined[["is_input_changed"]])

    n_flagged <-
      sum(
        data_joined[["is_input_changed"]] &
          data_joined[["is_model_eligible"]] %in% TRUE
      )

    n_migrated <-
      sum(data_joined[["is_legacy_match"]])

    cli::cli_inform(
      c(
        "i" = "Temporal-model inputs changed for {n_changed} model{?s}
          ({n_flagged} eligible flagged for refitting).",
        "i" = "Legacy whole-file input hashes migrated: {n_migrated}."
      )
    )
  }

  return(res_config)
}
