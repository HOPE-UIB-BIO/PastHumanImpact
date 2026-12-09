testthat::test_that(
  "summarise_pollen_count_retention() counts sequences and samples by region",
  {
    list_fixture <-
      build_pollen_retention_fixture()

    res <-
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        window_ages = c(2000, 3000, 4000, 5000, 6000, 7000, 8000),
        min_window_ages = 3L,
        period_length = 1000
      )

    testthat::expect_named(res, c("total", "regions", "periods"))

    data_regions <-
      purrr::chuck(res, "regions")

    testthat::expect_equal(
      base::colnames(data_regions),
      c(
        "region", "n_sequences", "n_samples", "n_percentage_only",
        "n_window_sequences"
      )
    )

    testthat::expect_equal(
      dplyr::pull(data_regions, "region"),
      c("Asia", "Europe", "unassigned")
    )

    testthat::expect_equal(
      dplyr::pull(data_regions, "n_sequences"),
      c(1L, 2L, 1L)
    )

    testthat::expect_equal(
      dplyr::pull(data_regions, "n_samples"),
      c(4L, 5L, 1L)
    )

    testthat::expect_equal(
      dplyr::pull(data_regions, "n_percentage_only"),
      c(0L, 1L, 0L)
    )

    # Record 1 spans 1500-8200 (7 window ages), record 2 spans 3100-4900
    #   (one age), record 3 spans -50-2100 (one age), record 4 one age.
    testthat::expect_equal(
      dplyr::pull(data_regions, "n_window_sequences"),
      c(0L, 1L, 0L)
    )

    data_total <-
      purrr::chuck(res, "total")

    testthat::expect_equal(base::nrow(data_total), 1L)

    testthat::expect_equal(dplyr::pull(data_total, "n_sequences"), 4L)

    testthat::expect_equal(dplyr::pull(data_total, "n_samples"), 10L)

    testthat::expect_equal(dplyr::pull(data_total, "n_percentage_only"), 1L)

    testthat::expect_equal(dplyr::pull(data_total, "n_window_sequences"), 1L)
  }
)

testthat::test_that(
  "summarise_pollen_count_retention() counts samples by region and period",
  {
    list_fixture <-
      build_pollen_retention_fixture()

    res <-
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        window_ages = c(2000, 3000),
        min_window_ages = 1L,
        period_length = 1000
      )

    data_periods <-
      purrr::chuck(res, "periods")

    testthat::expect_equal(
      base::colnames(data_periods),
      c("region", "period_start", "n_sequences", "n_samples")
    )

    testthat::expect_equal(
      base::sum(dplyr::pull(data_periods, "n_samples")),
      10L
    )

    data_asia <-
      data_periods |>
      dplyr::filter(.data[["region"]] == "Asia")

    testthat::expect_equal(
      dplyr::pull(data_asia, "period_start"),
      c(-1000, 0, 1000, 2000)
    )

    testthat::expect_equal(
      dplyr::pull(data_asia, "n_samples"),
      c(1L, 1L, 1L, 1L)
    )

    data_europe_8000 <-
      data_periods |>
      dplyr::filter(
        .data[["region"]] == "Europe",
        .data[["period_start"]] == 8000
      )

    testthat::expect_equal(dplyr::pull(data_europe_8000, "n_samples"), 1L)

    testthat::expect_equal(dplyr::pull(data_europe_8000, "n_sequences"), 1L)

    testthat::expect_equal(
      dplyr::pull(purrr::chuck(res, "total"), "n_window_sequences"),
      2L
    )
  }
)

testthat::test_that(
  "summarise_pollen_count_retention() stops on sequences without metadata",
  {
    list_fixture <-
      build_pollen_retention_fixture()

    testthat::expect_error(
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta") |>
          dplyr::slice(2:5),
        window_ages = c(2000, 3000),
        min_window_ages = 1L,
        period_length = 1000
      ),
      regexp = "metadata"
    )
  }
)

testthat::test_that(
  "summarise_pollen_count_retention() validates its inputs",
  {
    list_fixture <-
      build_pollen_retention_fixture()

    testthat::expect_error(
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen") |>
          dplyr::select(-"levels"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        window_ages = c(2000, 3000),
        min_window_ages = 1L,
        period_length = 1000
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta") |>
          dplyr::select(-"region"),
        window_ages = c(2000, 3000),
        min_window_ages = 1L,
        period_length = 1000
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        window_ages = c(2000, 3000),
        min_window_ages = 3L,
        period_length = 1000
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      summarise_pollen_count_retention(
        data_pollen = purrr::chuck(list_fixture, "data_pollen"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        window_ages = c(2000, 3000),
        min_window_ages = 1L,
        period_length = 0
      ),
      regexp = "contract"
    )
  }
)
