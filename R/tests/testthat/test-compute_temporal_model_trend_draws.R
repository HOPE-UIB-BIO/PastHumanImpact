testthat::test_that("compute_temporal_model_trend_draws() averages records", {
  data_new <-
    tibble::tibble(
      dataset_id = c("a", "b", "a", "b"),
      age = c(1000, 1000, 500, 500)
    )

  mat_epred <-
    base::matrix(
      data = c(
        1, 3, 10, 30,
        2, 4, 20, 40
      ),
      nrow = 2,
      byrow = TRUE
    )

  testthat::local_mocked_bindings(
    posterior_epred = function(...) mat_epred,
    .package = "brms"
  )

  res <-
    compute_temporal_model_trend_draws(
      mod = base::structure(base::list(), class = "brmsfit"),
      data_new = data_new,
      draw_ids = 1:2
    )

  testthat::expect_true(base::is.matrix(res))
  testthat::expect_identical(base::colnames(res), c("500", "1000"))
  testthat::expect_equal(
    base::unname(res),
    base::matrix(c(20, 30, 2, 3), nrow = 2)
  )
})

testthat::test_that("compute_temporal_model_trend_draws() validates input", {
  testthat::expect_error(
    compute_temporal_model_trend_draws(
      mod = base::list(),
      data_new = tibble::tibble(age = 1),
      draw_ids = 1L
    ),
    regexp = "brmsfit"
  )

  testthat::expect_error(
    compute_temporal_model_trend_draws(
      mod = base::structure(base::list(), class = "brmsfit"),
      data_new = tibble::tibble(dataset_id = "a"),
      draw_ids = 1L
    ),
    regexp = "age"
  )
})
