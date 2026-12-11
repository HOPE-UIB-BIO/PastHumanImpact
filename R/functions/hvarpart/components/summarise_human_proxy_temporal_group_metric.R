#' @title Summarise the temporal H1 balance per continental group
#' @description
#' Convert estimable continental-group-by-age HVarPart compositions of one
#' human-proxy run into unit-level contributions and report the pooled
#' zero-truncated human-minus-climate allocation with a 95 % block-bootstrap
#' interval over all units and within each continental group.
#' @param data_composition
#' Estimable compositions in long form, with columns `region` (continental
#' group), `age`, `predictor` (`human`, `climate`, `space`), and
#' `individual`.
#' @param block_length
#' Number of consecutive ages per bootstrap block within a group.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed; the global random state is left unchanged.
#' @return
#' A tibble with one row for all units (`aggregation_level = "overall"`,
#' `region = "All"`) followed by one row per continental group
#' (`aggregation_level = "region"`), sorted by group, and columns `profile`
#' (`"zero_truncated"`), `aggregation_level`, `region`, `pooled_difference`,
#' `lwr_95`, `upr_95`, `mean_difference`, `n_units`, `n_human_greater`,
#' `n_bootstrap`, and `n_failed_replicates`.
#' @details
#' Estimates come from `compute_pooled_human_climate_allocation()` and
#' intervals from `compute_temporal_allocation_bootstrap()`, applied to all
#' units and to the units of each group separately. The overall row
#' therefore equals the zero-truncated row of
#' `summarise_human_proxy_temporal_decision_metric()` with the same seed.
#' A group with fewer units than `block_length` is resampled as one block,
#' so every replicate repeats its observed value and the interval has zero
#' width. The function stops with an error when a unit lacks one of the
#' three predictors or has one twice.
#' @examples
#' \dontrun{
#' summarise_human_proxy_temporal_group_metric(
#'   data_composition = compositions
#' )
#' }
summarise_human_proxy_temporal_group_metric <- function(
  data_composition,
  block_length = 3L,
  n_bootstrap = 1999L,
  seed = 1234L
) {
  assertthat::assert_that(
    is.data.frame(data_composition),
    nrow(data_composition) > 0L,
    all(c("region", "age", "predictor", "individual") %in%
      names(data_composition)),
    msg = stringr::str_c(
      "'data_composition' must be a data frame with rows and the columns ",
      "region, age, predictor, and individual."
    )
  )

  assertthat::assert_that(
    is.numeric(block_length),
    length(block_length) == 1L,
    block_length >= 1,
    msg = "'block_length' must be one number of at least 1."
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

  data_unit_checks <-
    data_composition |>
    dplyr::count(.data[["region"]], .data[["age"]], .data[["predictor"]]) |>
    dplyr::summarise(
      is_complete = setequal(
        .data[["predictor"]],
        c("human", "climate", "space")
      ) &&
        all(.data[["n"]] == 1L),
      .by = c("region", "age")
    )

  if (
    !all(dplyr::pull(data_unit_checks, "is_complete"))
  ) {
    cli::cli_abort(
      "Every unit needs exactly one human, climate, and space contribution."
    )
  }

  data_units <-
    data_composition |>
    dplyr::select(
      dplyr::all_of(c("region", "age", "predictor", "individual"))
    ) |>
    tidyr::pivot_wider(
      names_from = "predictor",
      values_from = "individual"
    ) |>
    dplyr::select(
      dplyr::all_of(c("region", "age", "human", "climate", "space"))
    ) |>
    dplyr::arrange(.data[["region"]], .data[["age"]])

  vec_group_levels <-
    base::sort(base::unique(dplyr::pull(data_units, "region")))

  list_level_units <-
    c(
      list(All = data_units),
      vec_group_levels |>
        rlang::set_names() |>
        purrr::map(
          .f = ~ dplyr::filter(data_units, .data[["region"]] == .x)
        )
    )

  data_levels <-
    list_level_units |>
    purrr::map(
      .f = ~ {
        data_estimate <-
          compute_pooled_human_climate_allocation(
            data_units = .x,
            profile = "zero_truncated"
          )

        data_interval <-
          compute_temporal_allocation_bootstrap(
            data_units = .x,
            profile = "zero_truncated",
            block_length = block_length,
            n_bootstrap = n_bootstrap,
            seed = seed
          )

        dplyr::left_join(
          data_estimate,
          data_interval,
          by = dplyr::join_by("profile")
        )
      }
    ) |>
    dplyr::bind_rows(.id = "region")

  res <-
    data_levels |>
    dplyr::mutate(
      aggregation_level = dplyr::if_else(
        condition = .data[["region"]] == "All",
        true = "overall",
        false = "region"
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile", "aggregation_level", "region", "pooled_difference",
        "lwr_95", "upr_95", "mean_difference", "n_units", "n_human_greater",
        "n_bootstrap", "n_failed_replicates"
      ))
    )

  return(res)
}
