testthat::test_that(
  "summarise_residual_moran_tests() counts positive tests",
  {
    data_moran <-
      tibble::tibble(
        profile_id = base::c("a", "a", "a", "b"),
        moran_i = base::c(0.1, -0.2, NA, 0.3),
        positive_autocorrelation = base::c(TRUE, FALSE, NA, TRUE),
        permutations = base::c(99L, 99L, 99L, 999L),
        p_greater = base::c(0.02, 0.6, NA, 0.01)
      )

    res <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = "profile_id"
      )

    testthat::expect_equal(
      dplyr::pull(res, "n_tests"),
      base::c(2L, 1L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "n_positive"),
      base::c(1L, 1L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "share_positive"),
      base::c(0.5, 1)
    )
    testthat::expect_equal(
      dplyr::pull(res, "median_moran_i"),
      base::c(-0.05, 0.3)
    )
    testthat::expect_equal(
      dplyr::pull(res, "positive_reporting"),
      base::c("reported", "reported")
    )
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() reports permutations and attainable p",
  {
    data_moran <-
      tibble::tibble(
        profile_id = base::c("a", "a", "b"),
        moran_i = base::c(0.1, 0.2, 0.3),
        positive_autocorrelation = base::c(FALSE, FALSE, FALSE),
        permutations = base::c(19L, 24L, 999L),
        p_greater = base::c(0.3, 0.12, 0.2)
      )

    res <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = "profile_id"
      )

    testthat::expect_equal(
      dplyr::pull(res, "min_permutations"),
      base::c(19L, 999L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "max_permutations"),
      base::c(24L, 999L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "min_attainable_p"),
      base::c(1 / 25, 1 / 1000)
    )
    testthat::expect_equal(
      dplyr::pull(res, "min_p_greater"),
      base::c(0.12, 0.2)
    )
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() drops positive counts without power",
  {
    data_moran <-
      tibble::tibble(
        profile_id = base::c("low_power", "low_power", "ok"),
        moran_i = base::c(0.1, 0.2, 0.3),
        positive_autocorrelation = base::c(FALSE, FALSE, TRUE),
        permutations = base::c(9L, 9L, 99L),
        p_greater = base::c(0.5, 0.2, 0.01)
      )

    res <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = "profile_id"
      )

    res_low <-
      dplyr::filter(res, .data[["profile_id"]] == "low_power")
    res_ok <-
      dplyr::filter(res, .data[["profile_id"]] == "ok")

    testthat::expect_true(base::is.na(res_low[["n_positive"]]))
    testthat::expect_true(base::is.na(res_low[["share_positive"]]))
    testthat::expect_equal(res_low[["n_tests"]], 2L)
    testthat::expect_equal(res_low[["median_moran_i"]], 0.15)
    testthat::expect_equal(
      res_low[["positive_reporting"]],
      "attainable_p_above_alpha"
    )
    testthat::expect_equal(res_ok[["n_positive"]], 1L)
    testthat::expect_equal(res_ok[["positive_reporting"]], "reported")
  }
)

testthat::test_that(
  "series permutations always tie with the observed Moran's I",
  {
    ages <- base::seq(0, 6000, by = 500)
    vec_noise <-
      base::rep_len(base::c(0.3, -0.2), base::length(ages))
    values <-
      base::seq_along(ages) + vec_noise
    mat_permutations <-
      build_series_permutation_matrix(
        n_values = base::length(ages),
        permutations = 99L
      )

    res <-
      compute_temporal_moran_scale(
        values = values,
        distance_matrix = compute_temporal_distance_matrix(ages),
        distance_years = 1000,
        permutation_matrix = mat_permutations
      )

    testthat::expect_gte(
      dplyr::pull(res, "p_greater"),
      2 / (dplyr::pull(res, "permutations") + 1) - 1e-12
    )
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() uses 2 / (n + 1) for series tests",
  {
    data_moran <-
      tibble::tibble(
        profile_id = base::c("series", "series", "spatial"),
        distance_years = base::c(500, 500, NA),
        moran_i = base::c(0.1, 0.2, 0.3),
        positive_autocorrelation = base::c(FALSE, FALSE, FALSE),
        permutations = base::c(25L, 25L, 25L),
        p_greater = base::c(0.5, 0.0769, 0.2)
      )

    res <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = base::c("profile_id", "distance_years")
      )

    res_series <-
      dplyr::filter(res, .data[["profile_id"]] == "series")
    res_spatial <-
      dplyr::filter(res, .data[["profile_id"]] == "spatial")

    testthat::expect_equal(res_series[["min_attainable_p"]], 2 / 26)
    testthat::expect_equal(
      res_series[["positive_reporting"]],
      "attainable_p_above_alpha"
    )
    testthat::expect_true(base::is.na(res_series[["n_positive"]]))
    testthat::expect_equal(res_spatial[["min_attainable_p"]], 1 / 26)
    testthat::expect_equal(res_spatial[["positive_reporting"]], "reported")
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() uses the alpha argument",
  {
    data_moran <-
      tibble::tibble(
        profile_id = "a",
        moran_i = 0.1,
        positive_autocorrelation = FALSE,
        permutations = 19L,
        p_greater = 0.3
      )

    res_strict <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = "profile_id",
        alpha = 0.01
      )

    testthat::expect_equal(
      dplyr::pull(res_strict, "positive_reporting"),
      "attainable_p_above_alpha"
    )
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() validates inputs",
  {
    testthat::expect_error(
      summarise_residual_moran_tests(
        data_moran = tibble::tibble(moran_i = 0.1),
        group_vars = "profile_id"
      ),
      regexp = "contract"
    )
  }
)
