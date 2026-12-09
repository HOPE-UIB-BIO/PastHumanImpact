testthat::test_that("resolve_pipeline_profile_store() returns the store", {
  contracts <-
    tibble::tibble(
      pipeline_id = c("pollen", "pollen_strict", "paps"),
      script = c("R/a/pipeline.R", "R/a/pipeline.R", "R/b/pipeline.R"),
      store_relative_path = c("prep/pollen", "prep/pollen_strict", "prep/paps"),
      script_profile = c("baseline", "strict", "baseline")
    )

  res <-
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/a/pipeline.R",
      script_profile = "strict"
    )

  testthat::expect_type(res, "character")

  testthat::expect_length(res, 1L)

  testthat::expect_equal(res, "prep/pollen_strict")

  testthat::expect_equal(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/a/pipeline.R",
      script_profile = "baseline"
    ),
    "prep/pollen"
  )
})

testthat::test_that("resolve_pipeline_profile_store() validates inputs", {
  contracts <-
    tibble::tibble(
      script = "R/a/pipeline.R",
      store_relative_path = "prep/pollen",
      script_profile = "baseline"
    )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = dplyr::select(contracts, -"script_profile"),
      script = "R/a/pipeline.R",
      script_profile = "baseline"
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = c("R/a/pipeline.R", "R/b/pipeline.R"),
      script_profile = "baseline"
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/a/pipeline.R",
      script_profile = NA_character_
    ),
    regexp = "contract"
  )
})

testthat::test_that("resolve_pipeline_profile_store() needs one match", {
  contracts <-
    tibble::tibble(
      script = c("R/a/pipeline.R", "R/a/pipeline.R", "R/a/pipeline.R"),
      store_relative_path = c("prep/one", "prep/two", "prep/three"),
      script_profile = c("baseline", "strict", "strict")
    )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/a/pipeline.R",
      script_profile = "missing"
    ),
    regexp = "missing"
  )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/a/pipeline.R",
      script_profile = "strict"
    ),
    regexp = "2 contract rows"
  )

  testthat::expect_error(
    resolve_pipeline_profile_store(
      data_contracts = contracts,
      script = "R/b/pipeline.R",
      script_profile = "baseline"
    ),
    regexp = "0 contract rows"
  )
})
