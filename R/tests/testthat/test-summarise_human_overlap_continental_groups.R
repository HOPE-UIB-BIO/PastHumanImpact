testthat::test_that("summarise_human_overlap_continental_groups() adds all", {
  data_categories <-
    build_overlap_category_fixture()

  res <-
    summarise_human_overlap_continental_groups(
      data_categories = data_categories,
      strata_columns = "climatezone",
      n_bootstrap = 50L,
      seed = 900723L
    )

  testthat::expect_identical(
    base::unique(dplyr::pull(res, "region")),
    c("a", "b", "all")
  )

  testthat::expect_named(
    res,
    c(
      "profile_id", "record_set", "region", "quantity", "n_units",
      "n_defined", "mean", "lwr_95", "upr_95", "median", "lwr_50", "upr_50",
      "n_negative", "n_bootstrap"
    )
  )

  data_all_total <-
    res |>
    dplyr::filter(
      .data[["region"]] == "all",
      .data[["quantity"]] == "total_fraction"
    )

  testthat::expect_identical(dplyr::pull(data_all_total, "n_units"), 5L)

  testthat::expect_equal(
    dplyr::pull(data_all_total, "mean"),
    base::mean(dplyr::pull(data_categories, "total_fraction"))
  )
})

testthat::test_that("summarise_human_overlap_continental_groups() matches", {
  data_categories <-
    build_overlap_category_fixture()

  res <-
    summarise_human_overlap_continental_groups(
      data_categories = data_categories,
      strata_columns = "climatezone",
      n_bootstrap = 50L,
      seed = 900723L
    )

  res_expected <-
    dplyr::bind_rows(
      summarise_human_overlap_fractions(
        data_categories = data_categories,
        group_columns = c("profile_id", "record_set", "region"),
        strata_columns = "climatezone",
        n_bootstrap = 50L,
        seed = 900723L
      ),
      summarise_human_overlap_fractions(
        data_categories = data_categories |>
          dplyr::mutate(stratum = .data[["region"]], region = "all"),
        group_columns = c("profile_id", "record_set", "region"),
        strata_columns = c("stratum", "climatezone"),
        n_bootstrap = 50L,
        seed = 900723L
      )
    )

  testthat::expect_identical(res, res_expected)
})

testthat::test_that("summarise_human_overlap_continental_groups() checks", {
  data_categories <-
    build_overlap_category_fixture() |>
    dplyr::mutate(stratum = 1L)

  testthat::expect_error(
    summarise_human_overlap_continental_groups(
      data_categories = data_categories,
      strata_columns = "climatezone"
    ),
    "continental-group summary inputs"
  )

  testthat::expect_error(
    summarise_human_overlap_continental_groups(
      data_categories = build_overlap_category_fixture(),
      strata_columns = "climatezone",
      continental_group_column = "continent"
    ),
    "continental-group summary inputs"
  )
})
