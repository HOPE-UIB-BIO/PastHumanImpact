#' @title Summarise residual Moran's I tests across HVarPart models
#' @description
#' Count, per group, how many residual Moran's I tests of the fitted
#' HVarPart models show positive autocorrelation, and summarise the observed
#' statistics. Report the number of permutations and the smallest attainable
#' p-value, and withhold the positive counts where no test could reach the
#' significance level.
#' @param data_moran
#' Residual Moran rows with columns `moran_i`, `positive_autocorrelation`,
#' `permutations`, and `p_greater` and the columns named in `group_vars`.
#' @param group_vars
#' Grouping columns, for example `profile_id`, `stage`, and `distance_km`.
#' @param alpha
#' Significance level of the one-sided tests. Default is 0.05.
#' @return
#' A tibble with one row per group: `n_tests`, `n_positive`,
#' `share_positive`, `positive_reporting`, `min_permutations`,
#' `max_permutations`, `min_attainable_p`, `min_p_greater`,
#' `median_moran_i`, `min_moran_i`, and `max_moran_i`.
#' @details
#' Tests without a finite statistic are dropped. A group with no finite test
#' is dropped. The smallest attainable p-value of a test is
#' `1 / (permutations + 1)`. Tests with a finite `distance_years` are
#' ordered-series tests: their mirror permutation always reproduces the
#' observed statistic (the weights are symmetric), so one permuted statistic
#' always ties and the smallest attainable p-value is
#' `2 / (permutations + 1)`. The smallest attainable p-value of a group is
#' the smallest value of its tests (the best case). Where it is
#' above `alpha`, no test of the group can be positive: `n_positive` and
#' `share_positive` are `NA` and `positive_reporting` is
#' `"attainable_p_above_alpha"`; otherwise it is `"reported"`.
#' `min_p_greater` is the smallest observed p-value of the group.
#' @examples
#' \dontrun{
#' summarise_residual_moran_tests(residual_moran, c("profile_id", "stage"))
#' }
summarise_residual_moran_tests <- function(
  data_moran,
  group_vars,
  alpha = 0.05
) {
  assertthat::assert_that(
    is.data.frame(data_moran),
    is.character(group_vars),
    all(
      c(
        group_vars, "moran_i", "positive_autocorrelation", "permutations",
        "p_greater"
      ) %in% names(data_moran)
    ),
    is.numeric(alpha),
    length(alpha) == 1L,
    alpha > 0,
    alpha < 1,
    msg = "Residual Moran inputs do not satisfy the contract."
  )

  vec_series_ages <-
    if (
      "distance_years" %in% names(data_moran)
    ) {
      data_moran[["distance_years"]]
    } else {
      rep(NA_real_, nrow(data_moran))
    }

  data_tests <-
    data_moran |>
    dplyr::mutate(flag_series = is.finite(vec_series_ages))

  res <-
    data_tests |>
    dplyr::filter(is.finite(.data[["moran_i"]])) |>
    dplyr::mutate(
      attainable_p = dplyr::if_else(
        .data[["flag_series"]],
        2,
        1
      ) / (.data[["permutations"]] + 1)
    ) |>
    dplyr::summarise(
      min_attainable_p = min(.data[["attainable_p"]], na.rm = TRUE),
      n_tests = dplyr::n(),
      n_positive = sum(.data[["positive_autocorrelation"]] %in% TRUE),
      min_permutations = min(.data[["permutations"]], na.rm = TRUE),
      max_permutations = max(.data[["permutations"]], na.rm = TRUE),
      min_p_greater = min(.data[["p_greater"]], na.rm = TRUE),
      median_moran_i = stats::median(.data[["moran_i"]]),
      min_moran_i = min(.data[["moran_i"]]),
      max_moran_i = max(.data[["moran_i"]]),
      .by = dplyr::all_of(group_vars)
    ) |>
    dplyr::mutate(
      flag_powered = .data[["min_attainable_p"]] <= alpha,
      positive_reporting = dplyr::if_else(
        .data[["flag_powered"]],
        "reported",
        "attainable_p_above_alpha"
      ),
      n_positive = dplyr::if_else(
        .data[["flag_powered"]],
        .data[["n_positive"]],
        NA_integer_
      ),
      share_positive = .data[["n_positive"]] / .data[["n_tests"]]
    ) |>
    dplyr::select(
      dplyr::all_of(group_vars),
      "n_tests", "n_positive", "share_positive", "positive_reporting",
      "min_permutations", "max_permutations", "min_attainable_p",
      "min_p_greater", "median_moran_i", "min_moran_i", "max_moran_i"
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(group_vars)))

  return(res)
}
