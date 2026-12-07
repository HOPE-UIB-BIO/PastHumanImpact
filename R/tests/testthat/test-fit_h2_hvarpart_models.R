testthat::test_that("fit_h2_hvarpart_models() fits estimable groups only", {
  set.seed(900723)

  vec_ages <-
    base::seq(2000, 8000, by = 500)

  data_merge <-
    base::data.frame(
      age = vec_ages,
      temp_annual = stats::rnorm(base::length(vec_ages)),
      temp_cold = stats::rnorm(base::length(vec_ages)),
      kk10 = stats::runif(base::length(vec_ages))
    )

  mat_m2 <-
    base::as.matrix(
      stats::dist(
        base::cbind(data_merge[["temp_annual"]], data_merge[["kk10"]])
      )
    )

  base::dimnames(mat_m2) <-
    base::list(base::as.character(vec_ages), base::as.character(vec_ages))

  data_run <-
    tibble::tibble(
      region = "Europe",
      climatezone = c("Polar", "Arid"),
      data_merge = base::list(data_merge, data_merge),
      m2 = base::list(mat_m2, mat_m2),
      climate_predictors = base::list(
        c("temp_annual", "temp_cold"),
        "temp_annual"
      ),
      is_estimable_design = c(TRUE, FALSE)
    )

  res <-
    fit_h2_hvarpart_models(
      data_source = data_run,
      human_predictor = "kk10"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_true(
    base::all(c("varhp", "fit_error") %in% base::names(res))
  )
  testthat::expect_type(dplyr::pull(res, "varhp"), "list")
  testthat::expect_true(
    "varhp_output" %in% base::names(purrr::pluck(res, "varhp", 1))
  )
  testthat::expect_null(purrr::pluck(res, "varhp", 2))
  testthat::expect_identical(
    dplyr::pull(res, "fit_error"),
    c(NA_character_, NA_character_)
  )
})

testthat::test_that("fit_h2_hvarpart_models() records fit errors", {
  data_run <-
    tibble::tibble(
      region = "Europe",
      climatezone = "Polar",
      data_merge = base::list(
        base::data.frame(age = c(1, 2), temp_annual = c(1, 2), kk10 = c(1, 2))
      ),
      m2 = base::list("not a matrix"),
      climate_predictors = base::list("temp_annual"),
      is_estimable_design = TRUE
    )

  # The malformed m2 also raises coercion warnings before the fit fails.
  res <-
    base::suppressWarnings(
      fit_h2_hvarpart_models(
        data_source = data_run,
        human_predictor = "kk10"
      )
    )

  testthat::expect_null(purrr::pluck(res, "varhp", 1))
  testthat::expect_false(base::is.na(dplyr::pull(res, "fit_error")))
})

testthat::test_that("fit_h2_hvarpart_models() validates inputs", {
  testthat::expect_error(
    fit_h2_hvarpart_models(
      data_source = tibble::tibble(region = "Europe"),
      human_predictor = "kk10"
    ),
    regexp = "data_source"
  )
  testthat::expect_error(
    fit_h2_hvarpart_models(
      data_source = tibble::tibble(
        data_merge = base::list(), m2 = base::list(),
        climate_predictors = base::list(), is_estimable_design = logical(0)
      ),
      human_predictor = c("a", "b")
    ),
    regexp = "human_predictor"
  )
})
