testthat::test_that(
  "aggregate_human_proxy_record_agreement() counts dominant proxies",
  {
    data_balances <-
      build_record_agreement_fixture()

    res <-
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = c("spd", "kk10", "hyde_3_5_land_use")
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "dataset_id", "region", "climatezone", "long", "lat", "n_proxies",
        "n_human_dominant", "human_dominant_proxies"
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "dataset_id"),
      c("rec_a", "rec_b", "rec_c")
    )

    testthat::expect_identical(
      dplyr::pull(res, "n_human_dominant"),
      c(2L, 0L, 2L)
    )

    testthat::expect_identical(
      dplyr::pull(res, "n_proxies"),
      base::rep(3L, 3L)
    )

    testthat::expect_identical(
      dplyr::pull(res, "human_dominant_proxies"),
      c("spd, hyde_3_5_land_use", "", "kk10, hyde_3_5_land_use")
    )

    testthat::expect_equal(
      dplyr::pull(res, "long"),
      c(10.25, -100, 80.5)
    )

    testthat::expect_equal(
      dplyr::pull(res, "region"),
      c("Europe", "North America", "Asia")
    )
  }
)

testthat::test_that(
  "aggregate_human_proxy_record_agreement() ignores unselected proxies",
  {
    data_balances <-
      build_record_agreement_fixture()

    res_with_events <-
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = c("spd", "events")
      )

    testthat::expect_identical(
      dplyr::pull(res_with_events, "n_human_dominant"),
      c(2L, 1L, 1L)
    )

    testthat::expect_identical(
      dplyr::pull(res_with_events, "human_dominant_proxies"),
      c("spd, events", "events", "events")
    )

    res_single <-
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = "kk10"
      )

    testthat::expect_identical(
      dplyr::pull(res_single, "n_human_dominant"),
      c(0L, 0L, 1L)
    )

    testthat::expect_identical(
      dplyr::pull(res_single, "n_proxies"),
      base::rep(1L, 3L)
    )
  }
)

testthat::test_that(
  "aggregate_human_proxy_record_agreement() keeps a single record",
  {
    data_balances <-
      build_record_agreement_fixture() |>
      dplyr::filter(.data[["dataset_id"]] == "rec_b")

    res <-
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = c("spd", "kk10", "hyde_3_5_land_use")
      )

    testthat::expect_equal(base::nrow(res), 1L)

    testthat::expect_identical(dplyr::pull(res, "n_human_dominant"), 0L)
  }
)

testthat::test_that(
  "aggregate_human_proxy_record_agreement() validates its arguments",
  {
    data_balances <-
      build_record_agreement_fixture()

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = base::as.list(data_balances),
        proxies = "spd"
      ),
      regexp = "data frame"
    )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = dplyr::select(data_balances, -"lat"),
        proxies = "spd"
      ),
      regexp = "columns"
    )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = 1
      ),
      regexp = "proxies"
    )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = base::character(0)
      ),
      regexp = "proxies"
    )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = c("spd", "spd")
      ),
      regexp = "proxies"
    )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_balances,
        proxies = c("spd", "hyde_3_5_population")
      ),
      regexp = "hyde_3_5_population"
    )
  }
)

testthat::test_that(
  "aggregate_human_proxy_record_agreement() aborts on incomplete records",
  {
    data_balances <-
      build_record_agreement_fixture()

    data_missing <-
      data_balances |>
      dplyr::filter(
        !(.data[["dataset_id"]] == "rec_a" &
          .data[["human_proxy"]] == "kk10")
      )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_missing,
        proxies = c("spd", "kk10")
      ),
      regexp = "rec_a"
    )

    data_duplicated <-
      dplyr::bind_rows(
        data_balances,
        dplyr::slice(data_balances, 1L)
      )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_duplicated,
        proxies = c("spd", "kk10")
      ),
      regexp = "rec_c"
    )
  }
)

testthat::test_that(
  "aggregate_human_proxy_record_agreement() aborts on invalid values",
  {
    data_balances <-
      build_record_agreement_fixture()

    data_non_finite <-
      data_balances |>
      dplyr::mutate(
        zero_balance = dplyr::if_else(
          .data[["dataset_id"]] == "rec_b" &
            .data[["human_proxy"]] == "spd",
          NA_real_,
          .data[["zero_balance"]]
        )
      )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_non_finite,
        proxies = c("spd", "kk10")
      ),
      regexp = "finite"
    )

    data_moved <-
      data_balances |>
      dplyr::mutate(
        lat = dplyr::if_else(
          .data[["dataset_id"]] == "rec_c" &
            .data[["human_proxy"]] == "kk10",
          41,
          .data[["lat"]]
        )
      )

    testthat::expect_error(
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_moved,
        proxies = c("spd", "kk10")
      ),
      regexp = "rec_c"
    )

    # A differing value of an unselected proxy does not matter.
    res_unselected <-
      aggregate_human_proxy_record_agreement(
        data_record_balances = data_moved,
        proxies = c("spd", "hyde_3_5_land_use")
      )

    testthat::expect_identical(
      dplyr::pull(res_unselected, "n_human_dominant"),
      c(2L, 0L, 1L)
    )

    testthat::expect_equal(dplyr::pull(res_unselected, "lat"), c(50.5, 45, 40))
  }
)
