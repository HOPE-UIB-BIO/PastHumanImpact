testthat::test_that(
  "build_human_proxy_agreement_colours() names one colour per class",
  {
    res <-
      build_human_proxy_agreement_colours(n_proxies = 3L)

    testthat::expect_type(res, "character")

    testthat::expect_named(
      res,
      c("0 of 3", "1 of 3", "2 of 3", "3 of 3")
    )

    testthat::expect_equal(
      base::toupper(res[["0 of 3"]]),
      base::toupper(palette_predictors[["climate"]])
    )

    testthat::expect_equal(
      base::toupper(res[["3 of 3"]]),
      base::toupper(palette_predictors[["human"]])
    )

    testthat::expect_equal(
      base::length(base::unique(base::toupper(res))),
      4L
    )
  }
)

testthat::test_that(
  "build_human_proxy_agreement_colours() handles one proxy",
  {
    res <-
      build_human_proxy_agreement_colours(n_proxies = 1L)

    testthat::expect_named(res, c("0 of 1", "1 of 1"))

    testthat::expect_equal(
      base::toupper(base::unname(res)),
      base::toupper(
        c(palette_predictors[["climate"]], palette_predictors[["human"]])
      )
    )
  }
)

testthat::test_that(
  "build_human_proxy_agreement_colours() validates input",
  {
    testthat::expect_error(
      build_human_proxy_agreement_colours(n_proxies = 0L),
      "positive whole number"
    )

    testthat::expect_error(
      build_human_proxy_agreement_colours(n_proxies = 2.5),
      "positive whole number"
    )

    testthat::expect_error(
      build_human_proxy_agreement_colours(n_proxies = c(2L, 3L)),
      "positive whole number"
    )

    testthat::expect_error(
      build_human_proxy_agreement_colours(n_proxies = "3"),
      "positive whole number"
    )
  }
)
