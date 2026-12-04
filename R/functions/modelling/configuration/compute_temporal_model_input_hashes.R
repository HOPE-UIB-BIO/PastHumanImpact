#' @title Compute temporal-model input hashes
#' @description
#' Hash the input data of each temporal model separately, so that a change in
#' one model's data can be detected without flagging models whose data are
#' unchanged.
#' @param data_model
#' Temporal-model data in long format, one row per dataset, age, and variable,
#' containing `model_columns` and `order_columns`.
#' @param model_columns
#' Character vector of the columns that identify one model. Defaults to
#' `analysis`, `variable`, `region`, and `climatezone`.
#' @param order_columns
#' Character vector of the columns that order the rows of one model before
#' hashing, so the hash does not depend on row order. Defaults to `dataset_id`
#' and `age`.
#' @return
#' Tibble with one row per model: the `model_columns` and `input_data_hash`
#' (character hash of all other columns of that model's rows).
#' @details
#' Rows are sorted by `order_columns` (then by all remaining columns) before
#' hashing with `rlang::hash()`. The hash covers every column except
#' `model_columns`, so a changed value, an added or removed row, or a changed
#' auxiliary column such as `n_records` changes the hash.
#' @examples
#' \dontrun{
#' data_hashes <- compute_temporal_model_input_hashes(
#'   data_model = data_temporal_model
#' )
#' }
compute_temporal_model_input_hashes <- function(
  data_model,
  model_columns = c("analysis", "variable", "region", "climatezone"),
  order_columns = c("dataset_id", "age")
) {
  assertthat::assert_that(
    is.data.frame(data_model),
    msg = "`data_model` must be a data frame."
  )

  assertthat::assert_that(
    is.character(model_columns),
    length(model_columns) > 0L,
    is.character(order_columns),
    msg = "`model_columns` must be a non-empty character vector."
  )

  assertthat::assert_that(
    all(c(model_columns, order_columns) %in% names(data_model)),
    msg = "`data_model` must contain all `model_columns` and `order_columns`."
  )

  vec_other_columns <-
    setdiff(names(data_model), c(model_columns, order_columns))

  res <-
    data_model |>
    tibble::as_tibble() |>
    dplyr::arrange(
      dplyr::across(
        dplyr::all_of(c(model_columns, order_columns, vec_other_columns))
      )
    ) |>
    tidyr::nest(data_rows = -dplyr::all_of(model_columns)) |>
    dplyr::mutate(
      input_data_hash = purrr::map_chr(
        .x = .data[["data_rows"]],
        .f = ~ rlang::hash(as.data.frame(.x))
      )
    ) |>
    dplyr::select(dplyr::all_of(c(model_columns, "input_data_hash")))

  return(res)
}
