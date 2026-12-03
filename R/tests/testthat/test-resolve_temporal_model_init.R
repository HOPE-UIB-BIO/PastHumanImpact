testthat::test_that("resolve_temporal_model_init() adds a missing column", {
  data_config <-
    tibble::tibble(model_id = c("model_a", "model_b"))

  result <-
    resolve_temporal_model_init(data_config = data_config)

  testthat::expect_identical(
    dplyr::pull(result, init),
    c("random", "random")
  )
  testthat::expect_identical(
    dplyr::pull(result, model_id),
    c("model_a", "model_b")
  )
})

testthat::test_that("resolve_temporal_model_init() keeps existing values", {
  data_config <-
    tibble::tibble(
      model_id = c("model_a", "model_b", "model_c"),
      init = c("zero", NA_character_, "")
    )

  result <-
    resolve_temporal_model_init(data_config = data_config)

  testthat::expect_identical(
    dplyr::pull(result, init),
    c("zero", "random", "random")
  )
})

testthat::test_that("resolve_temporal_model_init() uses the fallback value", {
  data_config <-
    tibble::tibble(model_id = "model_a")

  result <-
    resolve_temporal_model_init(
      data_config = data_config,
      default_init = "zero"
    )

  testthat::expect_identical(dplyr::pull(result, init), "zero")
})

testthat::test_that("resolve_temporal_model_init() handles empty input", {
  data_config <-
    tibble::tibble(model_id = character())

  result <-
    resolve_temporal_model_init(data_config = data_config)

  testthat::expect_identical(base::nrow(result), 0L)
  testthat::expect_type(dplyr::pull(result, init), "character")
})

testthat::test_that("resolve_temporal_model_init() validates inputs", {
  testthat::expect_error(
    resolve_temporal_model_init(data_config = list(model_id = "a")),
    regexp = "data frame"
  )
  testthat::expect_error(
    resolve_temporal_model_init(
      data_config = tibble::tibble(init = "random")
    ),
    regexp = "model_id"
  )
  testthat::expect_error(
    resolve_temporal_model_init(
      data_config = tibble::tibble(model_id = "a"),
      default_init = "0"
    ),
    regexp = "default_init"
  )
  testthat::expect_error(
    resolve_temporal_model_init(
      data_config = tibble::tibble(model_id = "a", init = "0")
    ),
    regexp = "random"
  )
})
