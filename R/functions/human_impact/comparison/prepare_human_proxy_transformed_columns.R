#' @title Transform human-proxy columns of one analytical unit
#' @description
#' Replace human-proxy columns of one unit data frame by their ranks within
#' the unit or by log(x + offset), for transformation sensitivities of the
#' single-proxy runs.
#' @param data_source
#' Data frame of one analytical unit (a record history or a region-by-age
#' unit).
#' @param human_columns
#' Character vector of proxy columns to transform.
#' @param transformation
#' `"rank"` (rank within `data_source`, average ties, missing values kept)
#' or `"log_offset"` (natural log of the value plus the column's offset).
#' @param log_offsets
#' For `"log_offset"`: data frame with `column` and `offset`, one row per
#' column in `human_columns`, as returned by
#' `compute_human_proxy_log_offsets()`. Ignored for `"rank"`.
#' @return
#' `data_source` with the same columns, rows, and order; only the columns
#' in `human_columns` are replaced by numeric transformed values.
#' @details
#' Ranks are computed among the non-missing values, so dropping rows with a
#' missing proxy later does not change the ranks of the other rows. For
#' `"log_offset"`, a value whose sum with the offset is not positive is an
#' error.
#' @examples
#' \dontrun{
#' prepare_human_proxy_transformed_columns(
#'   data_source = data_record,
#'   human_columns = "kk10__spd_buffer",
#'   transformation = "rank"
#' )
#' }
prepare_human_proxy_transformed_columns <- function(
  data_source,
  human_columns,
  transformation,
  log_offsets = NULL
) {
  assertthat::assert_that(
    is.data.frame(data_source),
    is.character(human_columns),
    length(human_columns) > 0L,
    all(human_columns %in% names(data_source)),
    assertthat::is.string(transformation),
    transformation %in% c("rank", "log_offset"),
    transformation == "rank" || (
      is.data.frame(log_offsets) &&
        all(c("column", "offset") %in% names(log_offsets)) &&
        all(human_columns %in% log_offsets[["column"]]) &&
        !anyDuplicated(log_offsets[["column"]])
    ),
    msg = "Proxy-transformation inputs do not satisfy the contract."
  )

  vec_offsets <-
    if (
      identical(transformation, "log_offset")
    ) {
      log_offsets |>
        dplyr::select(dplyr::all_of(c("column", "offset"))) |>
        tibble::deframe()
    } else {
      NULL
    }

  if (
    identical(transformation, "log_offset")
  ) {
    vec_not_positive <-
      human_columns |>
      purrr::map_lgl(
        .f = ~ any(
          as.numeric(data_source[[.x]]) + vec_offsets[[.x]] <= 0,
          na.rm = TRUE
        )
      )

    if (
      any(vec_not_positive)
    ) {
      cli::cli_abort(
        c(
          "A value plus its offset is not positive.",
          "i" = "Columns: {.val {human_columns[vec_not_positive]}}."
        )
      )
    }
  }

  res <-
    data_source |>
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(human_columns),
        .fns = ~ if (
          identical(transformation, "rank")
        ) {
          base::rank(
            as.numeric(.x),
            na.last = "keep",
            ties.method = "average"
          )
        } else {
          log(as.numeric(.x) + vec_offsets[[dplyr::cur_column()]])
        }
      )
    )

  return(res)
}
