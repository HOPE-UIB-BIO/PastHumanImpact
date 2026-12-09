testthat::test_that("summarise_human_proxy_sensitivity_changes() pairs", {
  data_reference <-
    tibble::tibble(
      human_proxy = c("spd", "kk10"),
      estimate = c(-0.3, 0.05),
      lwr_95 = c(-0.4, 0.01),
      upr_95 = c(-0.2, 0.09),
      n_units = c(100L, 200L),
      n_human_greater = c(20L, 120L)
    )

  data_sensitivity <-
    tibble::tibble(
      human_proxy = c("kk10", "spd", "hyde"),
      estimate = c(0.01, -0.25, 0.2),
      lwr_95 = c(-0.02, -0.35, 0.1),
      upr_95 = c(0.04, -0.15, 0.3),
      n_units = c(190L, 100L, 50L),
      n_human_greater = c(95L, 30L, 40L)
    )

  res <-
    summarise_human_proxy_sensitivity_changes(
      data_sensitivity = data_sensitivity,
      data_reference = data_reference,
      key_columns = "human_proxy"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(base::nrow(res), 3L)
  testthat::expect_equal(
    dplyr::pull(res, "human_proxy"),
    c("kk10", "spd", "hyde")
  )
  testthat::expect_equal(
    dplyr::pull(res, "reference_outcome_class"),
    c("human", "climate", NA)
  )
  testthat::expect_equal(
    dplyr::pull(res, "sensitivity_outcome_class"),
    c("no_clear_dominance", "climate", "human")
  )
  testthat::expect_equal(
    dplyr::pull(res, "class_changes"),
    c(TRUE, FALSE, NA)
  )
  testthat::expect_equal(
    dplyr::pull(res, "change_estimate"),
    c(-0.04, 0.05, NA),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    dplyr::pull(res, "change_share_human_greater"),
    c(95 / 190 - 0.6, 0.1, NA),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    dplyr::pull(res, "change_n_human_greater"),
    c(-25L, 10L, NA)
  )
})

testthat::test_that("summarise_human_proxy_sensitivity_changes() columns", {
  data_metric <-
    tibble::tibble(
      analysis = "temporal_h1",
      estimate = -0.5,
      lwr_95 = -0.6,
      upr_95 = -0.4,
      n_units = 0L,
      n_human_greater = 0L
    )

  res <-
    summarise_human_proxy_sensitivity_changes(
      data_sensitivity = data_metric,
      data_reference = data_metric,
      key_columns = "analysis"
    )

  vec_fields <-
    c(
      "estimate", "lwr_95", "upr_95", "n_units", "n_human_greater",
      "share_human_greater", "outcome_class"
    )

  testthat::expect_named(
    res,
    c(
      "analysis",
      stringr::str_c("reference_", vec_fields),
      stringr::str_c("sensitivity_", vec_fields),
      "change_estimate",
      "change_share_human_greater",
      "change_n_human_greater",
      "class_changes"
    )
  )
  testthat::expect_true(
    base::is.na(dplyr::pull(res, "sensitivity_share_human_greater"))
  )
  testthat::expect_false(dplyr::pull(res, "class_changes"))
})

testthat::test_that("summarise_human_proxy_sensitivity_changes() checks", {
  data_metric <-
    tibble::tibble(
      analysis = c("a", "a"),
      estimate = 0,
      lwr_95 = -1,
      upr_95 = 1,
      n_units = 1L,
      n_human_greater = 0L
    )

  testthat::expect_error(
    summarise_human_proxy_sensitivity_changes(
      data_metric, data_metric[1, ], "analysis"
    ),
    regexp = "Duplicated"
  )

  testthat::expect_error(
    summarise_human_proxy_sensitivity_changes(
      data_metric[1, ], data_metric[1, ], "missing"
    ),
    regexp = "Sensitivity-change inputs"
  )

  testthat::expect_error(
    summarise_human_proxy_sensitivity_changes(
      dplyr::select(data_metric[1, ], -"estimate"),
      data_metric[1, ],
      "analysis"
    ),
    regexp = "Sensitivity-change inputs"
  )
})
