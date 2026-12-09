#' @title Build bootstrap row indices within strata
#' @description
#' Draw bootstrap replicates of the rows of a table, resampling rows within
#' strata either independently or in moving blocks of consecutive rows.
#' @param data_source
#' Data frame whose rows are resampled.
#' @param n_bootstrap
#' Number of replicates.
#' @param seed
#' Integer random seed; the global random state is left unchanged.
#' @param strata_columns
#' Character vector of columns defining strata, or `NULL` for one stratum.
#' @param order_column
#' Column that orders rows within a stratum for moving-block resampling, or
#' `NULL` for independent resampling.
#' @param block_length
#' Number of consecutive rows in each block when `order_column` is given.
#' @return
#' A list of `n_bootstrap` integer vectors, each of length
#' `nrow(data_source)`, holding row indices of `data_source`.
#' @details
#' Every replicate keeps the size of each stratum. Without `order_column`,
#' rows are drawn with replacement within each stratum. With
#' `order_column`, rows of a stratum of size `n` are ordered by that column,
#' block starts are drawn uniformly from the `n - L + 1` possible starts,
#' where `L` is `block_length` (or `n` when smaller), and blocks are
#' concatenated and truncated to `n` rows, as in
#' `compute_temporal_allocation_bootstrap()`. A stratum of one row
#' contributes that row to every replicate.
#' @examples
#' \dontrun{
#' build_bootstrap_row_indices(
#'   data_source = units,
#'   n_bootstrap = 1999L,
#'   strata_columns = "region",
#'   order_column = "age",
#'   block_length = 3L
#' )
#' }
build_bootstrap_row_indices <- function(
  data_source,
  n_bootstrap = 1999L,
  seed = 1234L,
  strata_columns = NULL,
  order_column = NULL,
  block_length = 1L
) {
  assertthat::assert_that(
    is.data.frame(data_source),
    nrow(data_source) > 0L,
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    n_bootstrap >= 1,
    is.numeric(seed),
    length(seed) == 1L,
    is.null(strata_columns) ||
      (is.character(strata_columns) &&
        all(strata_columns %in% names(data_source))),
    is.null(order_column) ||
      (assertthat::is.string(order_column) &&
        order_column %in% names(data_source)),
    is.numeric(block_length),
    length(block_length) == 1L,
    block_length >= 1,
    msg = "Bootstrap index inputs do not satisfy the contract."
  )

  vec_stratum <-
    if (
      is.null(strata_columns)
    ) {
      rep(1L, nrow(data_source))
    } else {
      data_source |>
        dplyr::group_by(dplyr::across(dplyr::all_of(strata_columns))) |>
        dplyr::group_indices()
    }

  list_strata_rows <-
    split(seq_len(nrow(data_source)), vec_stratum) |>
    purrr::map(
      .f = ~ {
        vec_rows <- .x

        if (
          is.null(order_column)
        ) {
          vec_rows
        } else {
          vec_rows[order(data_source[[order_column]][vec_rows])]
        }
      }
    )

  res <-
    withr::with_seed(
      seed = seed,
      code = purrr::map(
        .x = seq_len(n_bootstrap),
        .f = ~ list_strata_rows |>
          purrr::map(
            .f = ~ {
              vec_rows <-
                .x

              n_rows <-
                length(vec_rows)

              if (
                is.null(order_column)
              ) {
                vec_rows[sample.int(n = n_rows, size = n_rows, replace = TRUE)]
              } else {
                block_size <-
                  min(as.integer(block_length), n_rows)

                n_blocks <-
                  ceiling(n_rows / block_size)

                vec_starts <-
                  sample.int(
                    n = n_rows - block_size + 1L,
                    size = n_blocks,
                    replace = TRUE
                  )

                vec_positions <-
                  vec_starts |>
                  purrr::map(
                    .f = ~ seq.int(from = .x, length.out = block_size)
                  ) |>
                  unlist(use.names = FALSE)

                vec_rows[vec_positions[seq_len(n_rows)]]
              }
            }
          ) |>
          unlist(use.names = FALSE) |>
          as.integer()
      )
    )

  return(res)
}
