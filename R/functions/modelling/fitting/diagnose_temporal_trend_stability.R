#' @title Diagnose how stable a temporal model's group trend is
#' @description
#' Summarise whether the group trend of a temporal model depends on the
#' chain or on divergent draws, and how closely it follows the observed
#' equal-weighted dataset mean.
#' @param mat_trend_draws
#' Numeric matrix of trend draws, one row per draw and one column per age,
#' as returned by `compute_temporal_model_trend_draws()`.
#' @param vec_chain
#' Vector with the chain of each draw.
#' @param vec_is_divergent
#' Logical vector, `TRUE` for draws after a divergent transition.
#' @param vec_observed_mean
#' Numeric vector with the observed equal-weighted dataset mean at each age
#' of `mat_trend_draws`; `NA` where an age has no observation.
#' @return
#' A one-row tibble: `trend_range` (range of the posterior-mean trend),
#' `median_ci95_width` (median width of the 95 % interval across ages),
#' `chain_spread_rel_range` and `chain_spread_rel_ci` (largest spread of the
#' chain-mean trends relative to the trend range and to the interval width),
#' `min_cor_chain_vs_full` (lowest correlation of a chain-mean trend with
#' the posterior-mean trend), `nondiv_vs_full_rel_range` (largest difference
#' between the trend of the non-divergent draws and the posterior-mean trend,
#' relative to the trend range; `NA` without divergent draws),
#' `cor_trend_vs_raw`, and `rmse_trend_vs_raw_rel_range` (agreement with the
#' observed mean, root mean square difference relative to the trend range).
#' @examples
#' \dontrun{
#' diagnose_temporal_trend_stability(
#'   mat_trend_draws = mat_trend_draws,
#'   vec_chain = vec_chain,
#'   vec_is_divergent = vec_is_divergent,
#'   vec_observed_mean = vec_observed_mean
#' )
#' }
diagnose_temporal_trend_stability <- function(
  mat_trend_draws,
  vec_chain,
  vec_is_divergent,
  vec_observed_mean
) {
  assertthat::assert_that(
    is.matrix(mat_trend_draws),
    is.numeric(mat_trend_draws),
    nrow(mat_trend_draws) > 1L,
    ncol(mat_trend_draws) > 1L,
    msg = "`mat_trend_draws` must be a numeric matrix of draws by ages."
  )

  assertthat::assert_that(
    length(vec_chain) == nrow(mat_trend_draws),
    length(vec_is_divergent) == nrow(mat_trend_draws),
    is.logical(vec_is_divergent),
    !anyNA(vec_is_divergent),
    msg = stringr::str_c(
      "`vec_chain` and `vec_is_divergent` must give one value per draw",
      "(row of `mat_trend_draws`).",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.numeric(vec_observed_mean),
    length(vec_observed_mean) == ncol(mat_trend_draws),
    msg = stringr::str_c(
      "`vec_observed_mean` must give one value per age",
      "(column of `mat_trend_draws`).",
      sep = " "
    )
  )

  vec_trend <-
    colMeans(mat_trend_draws)

  value_trend_range <-
    diff(range(vec_trend))

  vec_ci_width <-
    seq_len(ncol(mat_trend_draws)) |>
    purrr::map_dbl(
      .f = ~ diff(
        stats::quantile(mat_trend_draws[, .x], probs = c(0.025, 0.975))
      )
    )

  value_ci_width <-
    stats::median(vec_ci_width)

  mat_chain_trends <-
    unique(vec_chain) |>
    purrr::map(
      .f = ~ colMeans(mat_trend_draws[vec_chain == .x, , drop = FALSE])
    ) |>
    purrr::reduce(rbind) |>
    matrix(ncol = ncol(mat_trend_draws))

  value_chain_spread <-
    seq_len(ncol(mat_chain_trends)) |>
    purrr::map_dbl(
      .f = ~ diff(range(mat_chain_trends[, .x]))
    ) |>
    max()

  vec_chain_cor <-
    seq_len(nrow(mat_chain_trends)) |>
    purrr::map_dbl(
      .f = ~ stats::cor(mat_chain_trends[.x, ], vec_trend)
    )

  value_nondiv_difference <-
    if (
      any(vec_is_divergent)
    ) {
      max(
        abs(
          colMeans(mat_trend_draws[!vec_is_divergent, , drop = FALSE]) -
            vec_trend
        )
      ) / value_trend_range
    } else {
      NA_real_
    }

  is_observed <-
    !is.na(vec_observed_mean)

  res <-
    tibble::tibble(
      trend_range = value_trend_range,
      median_ci95_width = value_ci_width,
      chain_spread_rel_range = value_chain_spread / value_trend_range,
      chain_spread_rel_ci = value_chain_spread / value_ci_width,
      min_cor_chain_vs_full = min(vec_chain_cor),
      nondiv_vs_full_rel_range = value_nondiv_difference,
      cor_trend_vs_raw = stats::cor(
        vec_trend[is_observed],
        vec_observed_mean[is_observed]
      ),
      rmse_trend_vs_raw_rel_range = sqrt(
        mean((vec_trend[is_observed] - vec_observed_mean[is_observed])^2)
      ) / value_trend_range
    )

  return(res)
}
