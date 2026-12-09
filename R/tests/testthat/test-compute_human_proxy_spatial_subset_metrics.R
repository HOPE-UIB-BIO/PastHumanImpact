testthat::test_that(
  "compute_human_proxy_spatial_subset_metrics() matches the full metric",
  {
    base::set.seed(900723)

    n_records <- 40L

    data_records <-
      tibble::tibble(
        model_id = stringr::str_c("model_", base::seq_len(n_records)),
        long = base::seq(0, 3.9, by = 0.1),
        lat = 45,
        region = base::rep(base::c("A", "B"), each = 20),
        climatezone = base::rep(base::c("cold", "warm"), times = 20),
        human = stats::runif(n_records, min = -0.05, max = 0.2),
        climate = stats::runif(n_records, min = -0.05, max = 0.3),
        time = stats::runif(n_records, min = -0.05, max = 0.2)
      ) |>
      dplyr::mutate(
        signed_difference = .data[["human"]] - .data[["climate"]],
        signed_weight = base::abs(
          .data[["human"]] + .data[["climate"]] + .data[["time"]]
        ),
        zero_weight =
          base::pmax(.data[["human"]], 0) + base::pmax(.data[["climate"]], 0),
        zero_balance = (
          base::pmax(.data[["human"]], 0) - base::pmax(.data[["climate"]], 0)
        ) / .data[["zero_weight"]]
      ) |>
      dplyr::filter(
        .data[["zero_weight"]] > 0,
        .data[["signed_weight"]] > 0
      )

    data_subsets <-
      dplyr::bind_rows(
        tibble::tibble(
          subset_id = "all_records",
          model_id = dplyr::pull(data_records, "model_id")
        ),
        tibble::tibble(
          subset_id = "leave_region_out__A",
          model_id = dplyr::pull(
            dplyr::filter(data_records, .data[["region"]] == "B"),
            "model_id"
          )
        )
      )

    list_settings <-
      base::list(
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50
      )

    res <-
      base::do.call(
        compute_human_proxy_spatial_subset_metrics,
        base::c(
          base::list(
            data_records = data_records,
            data_subsets = data_subsets,
            n_bootstrap = 99L,
            seed = 900723L
          ),
          list_settings
        )
      )

    res_reference <-
      base::do.call(
        fit_human_proxy_spatial_decision_metric,
        base::c(
          base::list(
            data_records = data_records,
            n_bootstrap = 99L,
            seed = 900723L
          ),
          list_settings
        )
      )

    testthat::expect_named(
      res,
      base::c("metric", "full_estimates", "moran_diagnostics")
    )

    data_all <-
      res[["metric"]] |>
      dplyr::filter(.data[["subset_id"]] == "all_records") |>
      dplyr::arrange(.data[["profile"]])

    data_reference <-
      res_reference[["metric"]] |>
      dplyr::arrange(.data[["profile"]])

    testthat::expect_equal(
      dplyr::pull(data_all, "adjusted_balance"),
      dplyr::pull(data_reference, "adjusted_balance"),
      tolerance = 1e-8
    )
    testthat::expect_equal(
      dplyr::pull(data_all, "lwr_95"),
      dplyr::pull(data_reference, "lwr_95"),
      tolerance = 1e-8
    )
    testthat::expect_equal(
      dplyr::pull(data_all, "n_human_dominant"),
      dplyr::pull(data_reference, "n_human_dominant")
    )
    testthat::expect_equal(base::nrow(res[["metric"]]), 6L)
    testthat::expect_setequal(
      dplyr::pull(res[["full_estimates"]], "profile"),
      base::c("zero_truncated", "signed", "exclude_negative")
    )
  }
)

testthat::test_that(
  "compute_human_proxy_spatial_subset_metrics() validates inputs",
  {
    testthat::expect_error(
      compute_human_proxy_spatial_subset_metrics(
        data_records = tibble::tibble(model_id = "m1"),
        data_subsets = tibble::tibble(subset_id = "a", model_id = "m1")
      ),
      regexp = "contract"
    )
  }
)
