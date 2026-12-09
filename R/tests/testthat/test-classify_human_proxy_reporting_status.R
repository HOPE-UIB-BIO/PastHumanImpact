testthat::test_that("classify_human_proxy_reporting_status() flags rules", {
  data_rows <-
    tibble::tibble(
      analysis = c(
        "spatial_h1", "temporal_h1", "spatial_h1", "temporal_h1",
        "spatial_h1"
      ),
      design_variant = c(
        "proxy_rank_within_unit", "proxy_rank_within_unit",
        "proxy_log_half_min_positive", "proxy_log_half_min_positive",
        "climate_principal_components"
      ),
      human_proxy = c("spd", "spd", "hyde", "kk10", "hyde")
    )

  data_rules <-
    tibble::tribble(
      ~analysis, ~design_variant, ~human_proxy, ~not_reported_reason,
      "spatial_h1", "proxy_rank_within_unit", NA, "not identifiable",
      NA, "proxy_log_half_min_positive", "hyde", "superseded"
    )

  res <-
    classify_human_proxy_reporting_status(
      data_rows = data_rows,
      data_rules = data_rules
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(base::nrow(res), 5L)
  testthat::expect_equal(
    dplyr::pull(res, "is_reported"),
    c(FALSE, TRUE, FALSE, TRUE, TRUE)
  )
  testthat::expect_equal(
    dplyr::pull(res, "not_reported_reason"),
    c("not identifiable", NA, "superseded", NA, NA)
  )
  testthat::expect_equal(
    base::names(res),
    c(base::names(data_rows), "is_reported", "not_reported_reason")
  )
})

testthat::test_that("classify_human_proxy_reporting_status() edge cases", {
  data_rows <-
    tibble::tibble(
      analysis = c("spatial_h1", NA),
      design_variant = c("a", "a"),
      human_proxy = c("spd", "spd")
    )

  data_rules_none <-
    tibble::tibble(
      analysis = character(),
      design_variant = character(),
      human_proxy = character(),
      not_reported_reason = character()
    )

  res_none <-
    classify_human_proxy_reporting_status(
      data_rows = data_rows,
      data_rules = data_rules_none
    )

  testthat::expect_true(base::all(dplyr::pull(res_none, "is_reported")))

  data_rules <-
    tibble::tribble(
      ~analysis, ~design_variant, ~human_proxy, ~not_reported_reason,
      "spatial_h1", "a", NA, "first",
      NA, "a", "spd", "second"
    )

  res <-
    classify_human_proxy_reporting_status(
      data_rows = data_rows,
      data_rules = data_rules
    )

  # The first matching rule wins; a missing key never matches a value.
  testthat::expect_equal(
    dplyr::pull(res, "not_reported_reason"),
    c("first", "second")
  )
})

testthat::test_that("classify_human_proxy_reporting_status() rejects", {
  data_rows <-
    tibble::tibble(
      analysis = "spatial_h1",
      design_variant = "a",
      human_proxy = "spd"
    )

  testthat::expect_error(
    classify_human_proxy_reporting_status(
      data_rows = data_rows,
      data_rules = tibble::tibble(analysis = "spatial_h1")
    ),
    "contract"
  )
  testthat::expect_error(
    classify_human_proxy_reporting_status(
      data_rows = tibble::tibble(analysis = "spatial_h1"),
      data_rules = tibble::tibble(
        analysis = "spatial_h1",
        design_variant = "a",
        human_proxy = "spd",
        not_reported_reason = "x"
      )
    ),
    "contract"
  )
  testthat::expect_error(
    classify_human_proxy_reporting_status(
      data_rows = data_rows |>
        dplyr::mutate(is_reported = TRUE),
      data_rules = tibble::tibble(
        analysis = "spatial_h1",
        design_variant = "a",
        human_proxy = "spd",
        not_reported_reason = "x"
      )
    ),
    "contract"
  )
})
