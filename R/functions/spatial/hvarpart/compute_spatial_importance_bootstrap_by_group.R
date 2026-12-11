#' @title Bootstrap the dbMEM-adjusted balance overall and per group
#' @description
#' Compute percentile bootstrap intervals for the overall and the
#' per-continental-group dbMEM-adjusted balance of a fitted spatial
#' importance aggregation, from one set of replicates that resample records
#' within continental-group-by-region strata.
#' @param data_records
#' The records passed to `fit_spatial_importance()`, in the same order, with
#' columns `region` (continental group), `climatezone` (region), and the
#' response and weight columns of `profile`.
#' @param result_spatial_importance
#' Output of `fit_spatial_importance()` for `data_records`.
#' @param profile
#' `"zero_truncated"` (response `zero_balance`, weight `zero_weight`) or
#' `"signed"` (response `signed_difference`, weight `signed_weight`).
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed; the global random state is left unchanged.
#' @param tolerance
#' Largest allowed absolute difference between the refitted and the stored
#' estimates.
#' @return
#' A tibble with one row for all records (`aggregation_level = "overall"`,
#' `region = "All"`) followed by one row per continental group
#' (`aggregation_level = "region"`), sorted by group, and columns
#' `profile`, `aggregation_level`, `region`, `adjusted_balance` (the
#' observed estimate), `lwr_95` and `upr_95` (2.5th and 97.5th percentiles
#' of the replicates), `n_records`, `n_strata`, `n_bootstrap`, and
#' `n_failed_replicates` (replicates without a finite estimate).
#' @details
#' The aggregation model, the strata, and the resampling are those of
#' `compute_spatial_importance_bootstrap()`, and the random numbers are
#' drawn in the same order, so with the same seed the overall row equals
#' its result. Each replicate refits the model once with the dbMEMs
#' selected in the observed fit and evaluates it overall and per group with
#' `compute_adjusted_balance_by_group()`; the intervals are therefore
#' conditional on the dbMEM selection. Resampling within strata keeps every
#' group in every replicate. The function stops with an error unless the
#' observed overall and group estimates match the estimates stored in
#' `result_spatial_importance` within `tolerance`.
#' @examples
#' \dontrun{
#' res_fit <- fit_spatial_importance(records)
#' compute_spatial_importance_bootstrap_by_group(
#'   data_records = records,
#'   result_spatial_importance = res_fit,
#'   profile = "zero_truncated"
#' )
#' }
compute_spatial_importance_bootstrap_by_group <- function(
  data_records,
  result_spatial_importance,
  profile = "zero_truncated",
  n_bootstrap = 1999L,
  seed = 1234L,
  tolerance = 1e-8
) {
  assertthat::assert_that(
    assertthat::is.string(profile),
    profile %in% c("zero_truncated", "signed"),
    msg = "'profile' must be \"zero_truncated\" or \"signed\"."
  )

  vec_profile_columns <-
    switch(
      profile,
      zero_truncated = c(response = "zero_balance", weight = "zero_weight"),
      signed = c(response = "signed_difference", weight = "signed_weight")
    )

  assertthat::assert_that(
    is.data.frame(data_records),
    nrow(data_records) > 0L,
    all(c("region", "climatezone", vec_profile_columns) %in%
      names(data_records)),
    msg = stringr::str_c(
      "'data_records' must be a data frame with rows and the columns ",
      "region, climatezone, ",
      stringr::str_c(vec_profile_columns, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    n_bootstrap >= 1,
    msg = "'n_bootstrap' must be one number of at least 1."
  )

  assertthat::assert_that(
    is.numeric(seed),
    length(seed) == 1L,
    msg = "'seed' must be one number."
  )

  assertthat::assert_that(
    is.numeric(tolerance),
    length(tolerance) == 1L,
    tolerance >= 0,
    msg = "'tolerance' must be one non-negative number."
  )

  assertthat::assert_that(
    is.list(result_spatial_importance),
    all(c("dbmem", "selection", "estimates") %in%
      names(result_spatial_importance)),
    msg = stringr::str_c(
      "'result_spatial_importance' must be an output of ",
      "fit_spatial_importance()."
    )
  )

  data_basis <-
    result_spatial_importance[["dbmem"]][["basis"]]

  vec_selected <-
    result_spatial_importance[["selection"]][["selected_names"]]

  assertthat::assert_that(
    nrow(data_basis) == nrow(data_records),
    all(vec_selected %in% names(data_basis)),
    msg = stringr::str_c(
      "'result_spatial_importance' must hold one dbMEM row per record and ",
      "every selected dbMEM."
    )
  )

  vec_stratum <-
    interaction(
      data_records[["region"]],
      data_records[["climatezone"]],
      drop = TRUE,
      lex.order = TRUE
    )

  vec_group <-
    as.character(data_records[["region"]])

  vec_group_levels <-
    base::sort(base::unique(vec_group))

  mat_strata <-
    stats::model.matrix(~ 0 + vec_stratum)

  mat_mem <-
    as.matrix(data_basis[vec_selected])

  mat_design <-
    cbind(mat_strata, mat_mem)

  # Predictions with every dbMEM set to zero use only the stratum columns.
  mat_design_adjusted <-
    cbind(mat_strata, mat_mem * 0)

  vec_response <-
    data_records[[vec_profile_columns[["response"]]]]

  vec_weight <-
    data_records[[vec_profile_columns[["weight"]]]]

  vec_observed <-
    compute_adjusted_balance_by_group(
      mat_design = mat_design,
      mat_design_adjusted = mat_design_adjusted,
      vec_response = vec_response,
      vec_weight = vec_weight,
      vec_group = vec_group,
      group_levels = vec_group_levels
    )

  data_stored <-
    result_spatial_importance[["estimates"]] |>
    dplyr::filter(
      .data[["profile"]] == .env[["profile"]],
      .data[["aggregation_level"]] %in% c("overall", "region")
    ) |>
    dplyr::mutate(
      level = dplyr::if_else(
        condition = .data[["aggregation_level"]] == "overall",
        true = "All",
        false = as.character(.data[["region"]])
      )
    )

  vec_stored <-
    names(vec_observed) |>
    purrr::map_dbl(
      .f = ~ {
        vec_value <-
          data_stored |>
          dplyr::filter(.data[["level"]] == .x) |>
          dplyr::pull("adjusted_balance")

        if (
          length(vec_value) == 1L
        ) {
          vec_value
        } else {
          NA_real_
        }
      }
    )

  vec_difference <-
    abs(vec_stored - vec_observed)

  if (
    !all(is.finite(vec_difference) & vec_difference <= tolerance)
  ) {
    vec_off <-
      names(vec_observed)[
        !(is.finite(vec_difference) & vec_difference <= tolerance)
      ]

    cli::cli_abort(
      c(
        "The refitted aggregation does not reproduce the stored estimates.",
        "x" = "Levels that differ or are missing: {vec_off}."
      )
    )
  }

  # Resample exactly as compute_spatial_importance_bootstrap() does, so the
  #   overall interval equals its result for the same seed.
  list_strata_rows <-
    split(seq_len(nrow(data_records)), vec_stratum)

  mat_replicates <-
    withr::with_seed(
      seed = seed,
      code = purrr::map(
        seq_len(n_bootstrap),
        .f = ~ {
          vec_rows <-
            list_strata_rows |>
            purrr::map(
              .f = ~ .x[
                sample.int(
                  n = length(.x),
                  size = length(.x),
                  replace = TRUE
                )
              ]
            ) |>
            unlist(use.names = FALSE)

          compute_adjusted_balance_by_group(
            mat_design = mat_design[vec_rows, , drop = FALSE],
            mat_design_adjusted = mat_design_adjusted[vec_rows, , drop = FALSE],
            vec_response = vec_response[vec_rows],
            vec_weight = vec_weight[vec_rows],
            vec_group = vec_group[vec_rows],
            group_levels = vec_group_levels
          )
        }
      )
    ) |>
    unlist(use.names = FALSE) |>
    matrix(
      ncol = length(vec_observed),
      byrow = TRUE
    )

  data_intervals <-
    seq_along(vec_observed) |>
    purrr::map(
      .f = ~ {
        vec_values <-
          mat_replicates[, .x]

        vec_finite <-
          vec_values[is.finite(vec_values)]

        vec_interval <-
          if (
            length(vec_finite) == 0L
          ) {
            c(NA_real_, NA_real_)
          } else {
            stats::quantile(
              vec_finite,
              probs = c(0.025, 0.975),
              names = FALSE
            )
          }

        tibble::tibble(
          lwr_95 = vec_interval[1],
          upr_95 = vec_interval[2],
          n_failed_replicates = as.integer(sum(!is.finite(vec_values)))
        )
      }
    ) |>
    dplyr::bind_rows()

  vec_n_records <-
    c(
      length(vec_group),
      purrr::map_int(
        vec_group_levels,
        .f = ~ sum(vec_group == .x)
      )
    )

  vec_n_strata <-
    c(
      nlevels(vec_stratum),
      purrr::map_int(
        vec_group_levels,
        .f = ~ length(unique(vec_stratum[vec_group == .x]))
      )
    )

  res <-
    tibble::tibble(
      profile = profile,
      aggregation_level = c(
        "overall",
        base::rep(
          x = "region",
          times = length(vec_group_levels)
        )
      ),
      region = names(vec_observed),
      adjusted_balance = unname(vec_observed),
      lwr_95 = dplyr::pull(data_intervals, "lwr_95"),
      upr_95 = dplyr::pull(data_intervals, "upr_95"),
      n_records = vec_n_records,
      n_strata = vec_n_strata,
      n_bootstrap = as.integer(n_bootstrap),
      n_failed_replicates = dplyr::pull(data_intervals, "n_failed_replicates")
    )

  return(res)
}
