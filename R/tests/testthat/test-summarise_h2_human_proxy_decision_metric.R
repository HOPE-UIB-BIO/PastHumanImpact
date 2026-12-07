testthat::test_that("summarise_h2_human_proxy_decision_metric() pools groups", {
  data_importance <-
    tibble::tibble(
      region = base::rep(c("Europe", "Europe", "Asia"), each = 2),
      climatezone = base::rep(c("Polar", "Arid", "Arid"), each = 2),
      predictor = base::rep(c("human", "climate"), times = 3),
      individual = c(0.1, 0.3, 0.2, 0.2, -0.05, 0.4)
    )

  res <-
    summarise_h2_human_proxy_decision_metric(
      data_importance = data_importance,
      n_bootstrap = 99L,
      seed = 900723L
    )

  data_metric <-
    res[["metric"]]

  value_signed <-
    data_metric |>
    dplyr::filter(.data[["profile"]] == "signed") |>
    dplyr::pull("pooled_difference")

  value_truncated <-
    data_metric |>
    dplyr::filter(.data[["profile"]] == "zero_truncated") |>
    dplyr::pull("pooled_difference")

  value_exclude <-
    data_metric |>
    dplyr::filter(.data[["profile"]] == "exclude_negative") |>
    dplyr::pull("n_units")

  testthat::expect_named(res, c("metric", "units"))
  testthat::expect_identical(
    dplyr::pull(data_metric, "profile"),
    c("zero_truncated", "signed", "exclude_negative")
  )
  testthat::expect_named(
    data_metric,
    c(
      "profile", "pooled_difference", "lwr_95", "upr_95",
      "mean_difference", "n_units", "n_human_greater", "n_bootstrap",
      "n_failed_replicates"
    )
  )
  testthat::expect_equal(
    value_signed,
    (0.1 - 0.3 + 0.2 - 0.2 - 0.05 - 0.4) / (0.4 + 0.4 + 0.35),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    value_truncated,
    (0.1 - 0.3 + 0.2 - 0.2 - 0.4) / (0.4 + 0.4 + 0.4),
    tolerance = 1e-8
  )
  testthat::expect_identical(value_exclude, 2L)
  testthat::expect_named(
    res[["units"]],
    c("region", "climatezone", "human", "climate")
  )
})

testthat::test_that("summarise_h2_human_proxy_decision_metric() checks input", {
  testthat::expect_error(
    summarise_h2_human_proxy_decision_metric(
      data_importance = tibble::tibble(
        region = "Europe", climatezone = "Polar",
        predictor = "human", individual = 0.1
      ),
      n_bootstrap = 9L
    ),
    regexp = "human and one climate"
  )
  testthat::expect_error(
    summarise_h2_human_proxy_decision_metric(
      data_importance = tibble::tibble(region = "Europe")
    ),
    regexp = "decision-metric"
  )
})

testthat::test_that("summarise_h2_human_proxy_decision_metric() empty input", {
  res <-
    summarise_h2_human_proxy_decision_metric(
      data_importance = tibble::tibble(
        region = character(0), climatezone = character(0),
        predictor = character(0), individual = numeric(0)
      ),
      n_bootstrap = 9L
    )

  testthat::expect_true(base::all(base::is.na(
    dplyr::pull(res[["metric"]], "lwr_95")
  )))
  testthat::expect_identical(base::nrow(res[["units"]]), 0L)
})
