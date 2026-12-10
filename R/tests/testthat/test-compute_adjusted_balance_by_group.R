testthat::test_that(
  "compute_adjusted_balance_by_group() matches hand-computed means",
  {
    # Without dbMEMs each stratum predicts its weighted mean response:
    #    s1 = 2, s2 = (2 + 4 + 2 * 6) / 4 = 4.5, and s3 = -1.
    mat_design <-
      base::cbind(
        s1 = c(1, 1, 0, 0, 0, 0),
        s2 = c(0, 0, 1, 1, 1, 0),
        s3 = c(0, 0, 0, 0, 0, 1)
      )

    res <-
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 2, 4, 6, -1),
        vec_weight = c(1, 1, 1, 1, 2, 2),
        vec_group = c("A", "A", "B", "B", "B", "B")
      )

    testthat::expect_type(res, "double")

    testthat::expect_named(res, c("All", "A", "B"))

    testthat::expect_equal(
      base::unname(res),
      c(20 / 8, 2, 16 / 6),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "compute_adjusted_balance_by_group() reproduces the overall helper",
  {
    set.seed(900723)

    n_rows <- 30L

    mat_strata <-
      stats::model.matrix(
        ~ 0 + stratum,
        data = base::data.frame(
          stratum = base::rep(
            x = c("a", "b", "c"),
            each = 10L
          )
        )
      )

    mat_mem <-
      base::cbind(
        mem_1 = stats::rnorm(n_rows),
        mem_2 = stats::rnorm(n_rows)
      )

    mat_design <-
      base::cbind(mat_strata, mat_mem)

    mat_design_adjusted <-
      base::cbind(mat_strata, mat_mem * 0)

    vec_response <-
      stats::runif(
        n = n_rows,
        min = -1,
        max = 1
      )

    vec_weight <-
      stats::runif(
        n = n_rows,
        min = 0.1,
        max = 0.9
      )

    res <-
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design_adjusted,
        vec_response = vec_response,
        vec_weight = vec_weight,
        vec_group = base::rep(
          x = c("A", "B"),
          times = c(10L, 20L)
        )
      )

    value_overall <-
      compute_adjusted_balance_estimate(
        mat_design = mat_design,
        mat_design_adjusted = mat_design_adjusted,
        vec_response = vec_response,
        vec_weight = vec_weight
      )

    testthat::expect_identical(res[["All"]], value_overall)

    # Group A is stratum a alone, so its value is the coefficient of a.
    vec_coefficients <-
      stats::lm.wfit(
        x = mat_design,
        y = vec_response,
        w = vec_weight
      )[["coefficients"]]

    testthat::expect_equal(
      res[["A"]],
      base::unname(vec_coefficients[["stratuma"]]),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "compute_adjusted_balance_by_group() handles levels and weights",
  {
    mat_design <-
      base::cbind(
        s1 = c(1, 1, 0, 0),
        s2 = c(0, 0, 1, 1)
      )

    res_levels <-
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5, 7),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c("A", "A", "B", "B"),
        group_levels = c("B", "A", "C")
      )

    testthat::expect_named(res_levels, c("All", "B", "A", "C"))

    testthat::expect_equal(
      base::unname(res_levels[c("All", "B", "A")]),
      c(4, 6, 2),
      tolerance = 1e-10
    )

    testthat::expect_true(base::is.na(res_levels[["C"]]))

    # A zero weight removes the row from both the fit and the means.
    res_weight <-
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5, 7),
        vec_weight = c(1, 0, 1, 1),
        vec_group = c("A", "A", "B", "B")
      )

    testthat::expect_equal(
      base::unname(res_weight),
      c(13 / 3, 1, 6),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "compute_adjusted_balance_by_group() returns NA when the fit fails",
  {
    mat_design <-
      base::cbind(
        s1 = c(1, 1, 0, 0),
        s2 = c(0, 0, 1, 1)
      )

    res <-
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, NA, 5, 7),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c("A", "A", "B", "B")
      )

    testthat::expect_named(res, c("All", "A", "B"))

    testthat::expect_true(base::all(base::is.na(res)))
  }
)

testthat::test_that(
  "compute_adjusted_balance_by_group() validates its inputs",
  {
    mat_design <-
      base::cbind(
        s1 = c(1, 1, 0, 0),
        s2 = c(0, 0, 1, 1)
      )

    testthat::expect_error(
      compute_adjusted_balance_by_group(
        mat_design = base::as.data.frame(mat_design),
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5, 7),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c("A", "A", "B", "B")
      ),
      regexp = "matrices"
    )

    testthat::expect_error(
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c("A", "A", "B", "B")
      ),
      regexp = "vec_response"
    )

    testthat::expect_error(
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5, 7),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c(1, 1, 2, 2)
      ),
      regexp = "vec_group"
    )

    testthat::expect_error(
      compute_adjusted_balance_by_group(
        mat_design = mat_design,
        mat_design_adjusted = mat_design,
        vec_response = c(1, 3, 5, 7),
        vec_weight = c(1, 1, 1, 1),
        vec_group = c("A", "A", "B", "B"),
        group_levels = c("A", "A")
      ),
      regexp = "group_levels"
    )
  }
)
