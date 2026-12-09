testthat::test_that(
  "summarise_human_proxy_temporal_leave_region_out() omits each region",
  {
    data_units <-
      tidyr::expand_grid(
        region = base::c("A", "B", "C"),
        age = base::c(2000, 2500, 3000, 3500)
      ) |>
      dplyr::mutate(
        human = base::rep(base::c(0.1, 0.4, 0.2), each = 4),
        climate = base::rep(base::c(0.3, 0.1, 0.2), each = 4),
        space = 0.05
      )

    data_composition <-
      data_units |>
      tidyr::pivot_longer(
        cols = base::c("human", "climate", "space"),
        names_to = "predictor",
        values_to = "individual"
      )

    res <-
      summarise_human_proxy_temporal_leave_region_out(
        data_composition = data_composition,
        n_bootstrap = 19L,
        seed = 900723L
      )

    testthat::expect_equal(
      base::sort(base::unique(dplyr::pull(res, "omitted_group"))),
      base::c("A", "B", "C")
    )
    testthat::expect_equal(base::nrow(res), 9L)

    res_reference <-
      summarise_human_proxy_temporal_decision_metric(
        data_composition = dplyr::filter(
          data_composition,
          .data[["region"]] != "A"
        ),
        n_bootstrap = 19L,
        seed = 900723L
      )

    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["omitted_group"]] == "A"),
        "pooled_difference"
      ),
      dplyr::pull(res_reference[["metric"]], "pooled_difference")
    )
    testthat::expect_true(
      base::all(
        dplyr::pull(
          dplyr::filter(res, .data[["omitted_group"]] == "A"),
          "n_units"
        ) == 8L
      )
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_temporal_leave_region_out() validates inputs",
  {
    testthat::expect_error(
      summarise_human_proxy_temporal_leave_region_out(
        data_composition = tibble::tibble(
          region = "A",
          age = 2000,
          predictor = "human",
          individual = 0.1
        )
      ),
      regexp = "contract"
    )
  }
)
