testthat::test_that("prepare_h2_hvarpart_data merges and filters to m2 ages", {
  data_predictors <-
    data.frame(
      region = rep("Europe", 10),
      climatezone = rep("Temperate", 10),
      variable = c(
        "temp_annual", "temp_annual",
        "temp_cold", "temp_cold",
        "prec_summer", "prec_summer",
        "prec_win", "prec_win",
        "spd", "spd"
      ),
      age = c(1, 2, 1, 2, 1, 2, 1, 2, 1, 2),
      value = c(10, 20, 3, 4, 100, 200, 50, 60, 5, 6),
      stringsAsFactors = FALSE
    )

  data_m2 <-
    data.frame(
      region = "Europe",
      climatezone = "Temperate",
      m2 = I(list(matrix(
        c(1, 2, 3, 4),
        nrow = 2,
        dimnames = list(c("a", "b"), c("1", "2"))
      ))),
      stringsAsFactors = FALSE
    )

  result <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2
    )

  expected <-
    data.frame(
      age = c(1, 2),
      temp_annual = c(10, 20),
      temp_cold = c(3, 4),
      prec_summer = c(100, 200),
      prec_win = c(50, 60),
      spd = c(5, 6)
    )

  vec_region <-
    result[["region"]]

  vec_climatezone <-
    result[["climatezone"]]

  data_data_merge <-
    purrr::pluck(result, "data_merge", 1)

  mat_m2 <-
    purrr::pluck(result, "m2", 1)

  vec_m2_colnames <-
    colnames(mat_m2)

  testthat::expect_identical(vec_region, "Europe")
  testthat::expect_identical(vec_climatezone, "Temperate")
  testthat::expect_identical(data_data_merge, expected)
  testthat::expect_identical(vec_m2_colnames, c("1", "2"))
})

testthat::test_that("prepare_h2_hvarpart_data() returns empty data when a predictor is missing", {
  data_predictors <-
    data.frame(
      region = rep("Europe", 8),
      climatezone = rep("Temperate", 8),
      variable = c(
        "temp_annual", "temp_annual",
        "temp_cold", "temp_cold",
        "prec_summer", "prec_summer",
        "prec_win", "prec_win"
      ),
      age = c(1, 2, 1, 2, 1, 2, 1, 2),
      value = c(10, 20, 3, 4, 100, 200, 50, 60),
      stringsAsFactors = FALSE
    )

  data_m2 <-
    data.frame(
      region = "Europe",
      climatezone = "Temperate",
      m2 = I(list(matrix(c(1, 2, 3, 4), nrow = 2, dimnames = list(c("a", "b"), c("1", "2"))))),
      stringsAsFactors = FALSE
    )

  result <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2
    )

  data_data_merge <-
    dplyr::pull(result, data_merge)[[1]]

  testthat::expect_equal(nrow(data_data_merge), 0L)
})

testthat::test_that("prepare_h2_hvarpart_data() keeps only ages present in m2 colnames", {
  data_predictors <-
    data.frame(
      region = rep("Europe", 15),
      climatezone = rep("Temperate", 15),
      variable = rep(c("temp_annual", "temp_cold", "prec_summer", "prec_win", "spd"), each = 3),
      age = rep(c(1, 2, 3), times = 5),
      value = c(10, 20, 30, 3, 4, 5, 100, 200, 300, 50, 60, 70, 5, 6, 7),
      stringsAsFactors = FALSE
    )

  data_m2 <-
    data.frame(
      region = "Europe",
      climatezone = "Temperate",
      m2 = I(list(matrix(c(1, 2, 3, 4), nrow = 2, dimnames = list(c("a", "b"), c("2", "3"))))),
      stringsAsFactors = FALSE
    )

  result <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2
    )

  data_data_merge <-
    dplyr::pull(result, data_merge)[[1]]

  testthat::expect_identical(dplyr::pull(data_data_merge, age), c(2, 3))
})

testthat::test_that("prepare_h2_hvarpart_data() validates predictor columns", {
  data_predictors <-
    data.frame(
      region = "Europe",
      climatezone = "Temperate",
      variable = "temp_annual",
      age = 1,
      stringsAsFactors = FALSE
    )

  data_m2 <-
    data.frame(
      region = "Europe",
      climatezone = "Temperate",
      m2 = I(list(matrix(1, nrow = 1, ncol = 1, dimnames = list("a", "1")))),
      stringsAsFactors = FALSE
    )

  testthat::expect_error(
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2
    ),
    regexp = "data_predictors"
  )
})

testthat::test_that("prepare_h2_hvarpart_data() uses one human proxy per run", {
  vec_proxies <-
    c("sqrt_spd", "kk10", "hyde_3_5_land_use")

  vec_climate <-
    c("temp_annual", "temp_cold", "prec_summer", "prec_win")

  data_predictors <-
    tidyr::expand_grid(
      region = "Europe",
      climatezone = "Temperate",
      variable = c(vec_climate, "spd", vec_proxies),
      age = c(2000, 2500, 3000)
    ) |>
    dplyr::mutate(
      value = base::seq_len(dplyr::n()) / 10
    )

  ages <-
    c("2000", "2500", "3000")

  data_m2 <-
    tibble::tibble(
      region = "Europe",
      climatezone = "Temperate",
      m2 = base::list(
        base::matrix(
          base::seq_len(9),
          nrow = 3,
          dimnames = base::list(ages, ages)
        )
      )
    )

  purrr::walk(
    .x = vec_proxies,
    .f = ~ {
      sel_proxy <- .x

      res <-
        prepare_h2_hvarpart_data(
          data_predictors = data_predictors,
          data_m2 = data_m2,
          human_predictor = sel_proxy
        )

      data_merge <-
        purrr::pluck(res, "data_merge", 1)

      vec_expected <-
        data_predictors |>
        dplyr::filter(.data[["variable"]] == sel_proxy) |>
        dplyr::arrange(.data[["age"]]) |>
        dplyr::pull("value")

      testthat::expect_named(data_merge, c("age", vec_climate, sel_proxy))
      testthat::expect_equal(
        dplyr::pull(data_merge, sel_proxy),
        vec_expected
      )
      testthat::expect_identical(
        base::colnames(purrr::pluck(res, "m2", 1)),
        ages
      )
    }
  )
})

testthat::test_that("prepare_h2_hvarpart_data() restricts ages to a window", {
  vec_climate <-
    c("temp_annual", "temp_cold", "prec_summer", "prec_win")

  data_predictors <-
    tidyr::expand_grid(
      region = "Asia",
      climatezone = "Arid",
      variable = c(vec_climate, "kk10"),
      age = c(500, 1000, 1500, 2000)
    ) |>
    dplyr::mutate(
      value = base::seq_len(dplyr::n())
    ) |>
    dplyr::filter(
      !(.data[["variable"]] == "kk10" & .data[["age"]] == 2000)
    )

  ages <-
    c("2000", "500", "1000", "1500")

  mat_m2 <-
    base::matrix(
      base::seq_len(16),
      nrow = 4,
      dimnames = base::list(ages, ages)
    )

  data_m2 <-
    tibble::tibble(
      region = "Asia",
      climatezone = "Arid",
      m2 = base::list(mat_m2)
    )

  res <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      human_predictor = "kk10",
      age_from = 1000,
      age_to = 2000
    )

  data_merge <-
    purrr::pluck(res, "data_merge", 1)

  mat_res <-
    purrr::pluck(res, "m2", 1)

  testthat::expect_identical(dplyr::pull(data_merge, "age"), c(1000, 1500))
  testthat::expect_identical(base::colnames(mat_res), c("1000", "1500"))
  testthat::expect_identical(base::rownames(mat_res), c("1000", "1500"))
  testthat::expect_identical(
    mat_res,
    mat_m2[c("1000", "1500"), c("1000", "1500")]
  )
})

testthat::test_that("prepare_h2_hvarpart_data() prepares climate-only units", {
  vec_climate <-
    c("temp_annual", "temp_cold")

  data_predictors <-
    tidyr::expand_grid(
      region = "Asia",
      climatezone = "Arid",
      variable = c(vec_climate, "spd"),
      age = c(1, 2)
    ) |>
    dplyr::mutate(value = base::seq_len(dplyr::n()))

  data_m2 <-
    tibble::tibble(
      region = "Asia",
      climatezone = "Arid",
      m2 = base::list(
        base::matrix(
          1:4,
          nrow = 2,
          dimnames = base::list(c("1", "2"), c("1", "2"))
        )
      )
    )

  res <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      human_predictor = NULL,
      climate_predictors = vec_climate
    )

  testthat::expect_named(
    purrr::pluck(res, "data_merge", 1),
    c("age", vec_climate)
  )
  testthat::expect_named(res, c("region", "climatezone", "data_merge", "m2"))
})

testthat::test_that("prepare_h2_hvarpart_data() validates the run settings", {
  data_predictors <-
    base::data.frame(
      region = "Europe",
      climatezone = "Temperate",
      variable = "temp_annual",
      age = 1,
      value = 1,
      stringsAsFactors = FALSE
    )

  data_m2 <-
    base::data.frame(
      region = "Europe",
      climatezone = "Temperate",
      m2 = base::I(base::list(base::matrix(
        1,
        nrow = 1,
        ncol = 1,
        dimnames = base::list("1", "1")
      ))),
      stringsAsFactors = FALSE
    )

  testthat::expect_error(
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      human_predictor = c("kk10", "spd")
    ),
    regexp = "human_predictor. must"
  )
  testthat::expect_error(
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      climate_predictors = character(0)
    ),
    regexp = "climate_predictors. must"
  )
  testthat::expect_error(
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      age_from = 3000,
      age_to = 2000
    ),
    regexp = "age_from. must"
  )
})

testthat::test_that("prepare_h2_hvarpart_data() reorders triangular m2", {
  data_predictors <-
    tidyr::expand_grid(
      variable = c("temp_annual", "kk10"),
      age = c(500, 1000, 1500)
    ) |>
    dplyr::mutate(
      region = "Asia",
      climatezone = "Arid",
      value = base::seq_len(dplyr::n())
    )

  # Lower triangle with NA above the diagonal; the youngest age is stored last.

  vec_ages_stored <-
    c("1000", "1500", "500")

  mat_stored <-
    base::matrix(
      c(
        0, NA, NA,
        0.1, 0, NA,
        0.2, 0.3, 0
      ),
      nrow = 3,
      byrow = TRUE,
      dimnames = base::list(vec_ages_stored, vec_ages_stored)
    )

  data_m2 <-
    tibble::tibble(
      region = "Asia",
      climatezone = "Arid",
      m2 = base::list(mat_stored)
    )

  result <-
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      human_predictor = "kk10",
      climate_predictors = "temp_annual"
    )

  mat_m2 <-
    purrr::pluck(result, "m2", 1)

  testthat::expect_identical(base::colnames(mat_m2), c("500", "1000", "1500"))
  testthat::expect_identical(base::rownames(mat_m2), c("500", "1000", "1500"))
  testthat::expect_false(base::anyNA(mat_m2[base::lower.tri(mat_m2)]))
  testthat::expect_equal(
    base::as.numeric(stats::as.dist(mat_m2)),
    c(0.2, 0.3, 0.1)
  )
})

testthat::test_that("prepare_h2_hvarpart_data() stops on unnamed m2 subsets", {
  data_predictors <-
    tidyr::expand_grid(
      variable = c("temp_annual", "kk10"),
      age = c(500, 1000)
    ) |>
    dplyr::mutate(
      region = "Asia",
      climatezone = "Arid",
      value = base::seq_len(4)
    )

  mat_unnamed_rows <-
    base::matrix(
      data = c(0, 0.1, 0.2, 0.1, 0, 0.3, 0.2, 0.3, 0),
      nrow = 3,
      dimnames = base::list(NULL, c("500", "1000", "1500"))
    )

  testthat::expect_error(
    prepare_h2_hvarpart_data(
      data_predictors = data_predictors,
      data_m2 = tibble::tibble(
        region = "Asia",
        climatezone = "Arid",
        m2 = base::list(mat_unnamed_rows)
      ),
      human_predictor = "kk10",
      climate_predictors = "temp_annual"
    ),
    regexp = "age row names"
  )
})
