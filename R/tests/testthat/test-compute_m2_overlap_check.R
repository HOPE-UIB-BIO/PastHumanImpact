testthat::test_that("compute_m2_overlap_check() compares shared ages", {
  mat_native <-
    base::matrix(
      data = c(
        NA, NA, NA,
        0.1, NA, NA,
        0.2, 0.3, NA
      ),
      nrow = 3,
      byrow = TRUE,
      dimnames = base::list(
        c("500", "1000", "1500"),
        c("500", "1000", "1500")
      )
    )

  mat_reference <-
    mat_native[c("1000", "1500"), c("1000", "1500")]

  mat_changed <-
    mat_reference

  mat_changed["1500", "1000"] <- 0.5

  data_m2_native <-
    tibble::tibble(
      region = "Europe",
      climatezone = c("Polar", "Arid"),
      m2 = base::list(mat_native, mat_native)
    )

  data_m2_reference <-
    tibble::tibble(
      region = "Europe",
      climatezone = c("Polar", "Arid"),
      m2 = base::list(mat_reference, mat_changed)
    )

  res <-
    compute_m2_overlap_check(
      data_m2_native = data_m2_native,
      data_m2_reference = data_m2_reference,
      tolerance = 1e-8
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "region", "climatezone", "n_ages_shared", "is_same_missing_pattern",
      "max_abs_difference", "is_equal"
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "climatezone"),
    c("Arid", "Polar")
  )
  testthat::expect_identical(dplyr::pull(res, "n_ages_shared"), c(2L, 2L))
  testthat::expect_identical(dplyr::pull(res, "is_equal"), c(FALSE, TRUE))
  testthat::expect_equal(
    dplyr::pull(res, "max_abs_difference"),
    c(0.2, 0)
  )
})

testthat::test_that("compute_m2_overlap_check() handles no shared value", {
  mat_single <-
    base::matrix(
      data = NA_real_,
      nrow = 1,
      dimnames = base::list("500", "500")
    )

  res <-
    compute_m2_overlap_check(
      data_m2_native = tibble::tibble(
        region = "Europe",
        climatezone = "Polar",
        m2 = base::list(mat_single)
      ),
      data_m2_reference = tibble::tibble(
        region = "Europe",
        climatezone = "Polar",
        m2 = base::list(mat_single)
      ),
      tolerance = 1e-8
    )

  testthat::expect_true(base::is.na(dplyr::pull(res, "max_abs_difference")))
  testthat::expect_true(base::is.na(dplyr::pull(res, "is_equal")))
})

testthat::test_that("compute_m2_overlap_check() validates input", {
  testthat::expect_error(
    compute_m2_overlap_check(
      data_m2_native = tibble::tibble(region = "Europe"),
      data_m2_reference = tibble::tibble(region = "Europe"),
      tolerance = 1e-8
    ),
    regexp = "m2"
  )

  testthat::expect_error(
    compute_m2_overlap_check(
      data_m2_native = tibble::tibble(
        region = "Europe",
        climatezone = "Polar",
        m2 = base::list(base::matrix(1))
      ),
      data_m2_reference = tibble::tibble(
        region = "Europe",
        climatezone = "Polar",
        m2 = base::list(base::matrix(1))
      ),
      tolerance = -1
    ),
    regexp = "tolerance"
  )
})
