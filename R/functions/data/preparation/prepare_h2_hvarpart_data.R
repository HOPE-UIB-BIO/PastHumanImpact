#' @title Prepare predictor and m2 data for H2 hvar analysis
#' @description
#' Reshape predictor trends to one wide table per region and climate zone,
#' with the climate predictors and at most one human predictor, and align
#' them with the ages of the `m2` matrix of the same group.
#' @param data_predictors
#' Data frame with columns `region`, `climatezone`, `variable`, `age`, and
#' `value`.
#' @param data_m2 Data frame with columns `region`, `climatezone`, and `m2`.
#' @param human_predictor
#' Character scalar naming the human predictor variable (for example `"spd"`,
#' `"sqrt_spd"`, `"kk10"`, or `"hyde_3_5_land_use"`), or `NULL` for the
#' climate predictors only.
#' @param climate_predictors
#' Non-empty character vector of climate predictor variables.
#' @param age_from
#' Numeric lower age limit (inclusive).
#' @param age_to
#' Numeric upper age limit (inclusive).
#' @return Data frame with columns `region`, `climatezone`, `data_merge`, and
#' `m2`, one row per group present in both inputs. `data_merge` is a data
#' frame with `age` and the predictor columns (climate predictors in the
#' given order, then the human predictor), one row per age at which every
#' predictor has a value, the age lies in `m2` and in the window, sorted by
#' age. `m2` is the matrix of the group restricted to the ages of
#' `data_merge`, in the same order.
#' @details
#' A group in which a predictor has no value at any retained age gets an
#' empty `data_merge` and keeps its `m2` unchanged. Matrix columns are
#' matched to ages by name; rows are matched in the same way when the row
#' names are the same ages as the column names. In that case, missing entries
#' of a triangular `m2` (each distance stored once) are first filled from the
#' other triangle, so that ages stored out of order keep all their distances
#' after sorting; the lower triangle read by `stats::as.dist()` is unchanged
#' when the ages are already sorted. A matrix without age row names is kept
#' only when every one of its ages is retained in its stored order;
#' otherwise the function stops, because its rows cannot be matched to ages.
#' @examples
#' \dontrun{
#' prepare_h2_hvarpart_data(
#'   data_predictors = data_temporal_model_predictions,
#'   data_m2 = data_m2_filtered,
#'   human_predictor = "kk10",
#'   climate_predictors = c("temp_annual", "prec_summer"),
#'   age_from = 2000,
#'   age_to = 8000
#' )
#' }
prepare_h2_hvarpart_data <- function(
  data_predictors,
  data_m2,
  human_predictor = "spd",
  climate_predictors = c(
    "temp_annual", "temp_cold", "prec_summer", "prec_win"
  ),
  age_from = -Inf,
  age_to = Inf
) {
  assertthat::assert_that(
    is.data.frame(data_predictors),
    msg = "`data_predictors` must be a data frame."
  )

  assertthat::assert_that(
    is.data.frame(data_m2),
    msg = "`data_m2` must be a data frame."
  )

  assertthat::assert_that(
    all(c("region", "climatezone", "variable", "age", "value") %in%
      names(data_predictors)),
    msg = stringr::str_c(
      "`data_predictors` must contain `region`, `climatezone`, `variable`,",
      "`age`, and `value`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    all(c("region", "climatezone", "m2") %in% names(data_m2)),
    msg = "`data_m2` must contain `region`, `climatezone`, and `m2`."
  )

  assertthat::assert_that(
    is.null(human_predictor) ||
      (is.character(human_predictor) &&
        length(human_predictor) == 1L &&
        !is.na(human_predictor)),
    msg = "`human_predictor` must be NULL or a character scalar."
  )

  assertthat::assert_that(
    is.character(climate_predictors),
    length(climate_predictors) > 0L,
    !anyNA(climate_predictors),
    msg = "`climate_predictors` must be a non-empty character vector."
  )

  assertthat::assert_that(
    is.numeric(age_from),
    length(age_from) == 1L,
    is.numeric(age_to),
    length(age_to) == 1L,
    msg = "`age_from` and `age_to` must be numeric scalars."
  )

  assertthat::assert_that(
    age_from <= age_to,
    msg = "`age_from` must not exceed `age_to`."
  )

  vec_predictors <-
    c(climate_predictors, human_predictor)

  data_groups <-
    data_m2 |>
    dplyr::select(dplyr::all_of(c("region", "climatezone"))) |>
    dplyr::distinct()

  data_long <-
    data_predictors |>
    dplyr::filter(
      .data[["variable"]] %in% vec_predictors,
      .data[["age"]] >= age_from,
      .data[["age"]] <= age_to
    ) |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone", "variable", "age", "value"))
    )

  data_nested <-
    data_long |>
    tidyr::nest(data_values = -dplyr::all_of(c("region", "climatezone")))

  data_merged <-
    data_groups |>
    dplyr::inner_join(
      data_nested,
      by = dplyr::join_by("region", "climatezone")
    ) |>
    dplyr::mutate(
      data_merge = purrr::map(
        .x = .data[["data_values"]],
        .f = ~ {
          data_values <- .x

          if (
            !all(vec_predictors %in% data_values[["variable"]])
          ) {
            return(data.frame())
          }

          data_wide <-
            data_values |>
            tidyr::pivot_wider(
              names_from = "variable",
              values_from = "value"
            ) |>
            dplyr::select(dplyr::all_of(c("age", vec_predictors))) |>
            tidyr::drop_na() |>
            dplyr::arrange(.data[["age"]]) |>
            as.data.frame(stringsAsFactors = FALSE)

          return(data_wide)
        }
      )
    ) |>
    dplyr::select(-dplyr::all_of("data_values"))

  res_data <-
    data_merged |>
    dplyr::inner_join(
      data_m2,
      by = dplyr::join_by("region", "climatezone")
    ) |>
    dplyr::mutate(
      data_merge = purrr::map2(
        .x = .data[["data_merge"]],
        .y = .data[["m2"]],
        .f = ~ {
          if (
            "age" %in% names(.x)
          ) {
            .x |>
              dplyr::filter(
                as.character(.data[["age"]]) %in% colnames(.y)
              )
          } else {
            data.frame()
          }
        }
      ),
      m2 = purrr::map2(
        .x = .data[["m2"]],
        .y = .data[["data_merge"]],
        .f = ~ {
          if (
            !"age" %in% names(.y) || nrow(.y) == 0L
          ) {
            return(.x)
          }

          vec_ages <-
            as.character(dplyr::pull(.y, "age"))

          is_age_rows <-
            !is.null(rownames(.x)) &&
            setequal(rownames(.x), colnames(.x))

          if (
            !is_age_rows
          ) {
            if (
              !identical(vec_ages, colnames(.x))
            ) {
              cli::cli_abort(
                c(
                  stringr::str_c(
                    "`m2` without age row names cannot be restricted to",
                    " a subset of its ages."
                  ),
                  "i" = "Give the rows the same age names as the columns."
                )
              )
            }

            return(.x)
          }

          # A triangular m2 stores each distance once; fill the other
          #   triangle so that reordering the ages keeps every distance.
          mat_square <-
            as.matrix(.x)[colnames(.x), , drop = FALSE]

          mat_transposed <-
            t(mat_square)

          is_fill <-
            is.na(mat_square) & !is.na(mat_transposed)

          mat_filled <-
            base::ifelse(is_fill, mat_transposed, mat_square)

          mat_res <-
            mat_filled[vec_ages, vec_ages, drop = FALSE]

          return(mat_res)
        }
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone", "data_merge", "m2"))
    )

  return(res_data)
}
