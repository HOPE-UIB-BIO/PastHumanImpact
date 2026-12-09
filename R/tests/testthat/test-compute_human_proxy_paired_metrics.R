testthat::test_that(
  "compute_human_proxy_paired_metrics() uses shared temporal units",
  {
    data_variant <-
      tidyr::expand_grid(
        region = base::c("A", "B"),
        age = base::c(2000, 2500, 3000, 3500)
      ) |>
      dplyr::mutate(human = 0.2, climate = 0.1, space = 0.05) |>
      tidyr::pivot_longer(
        cols = base::c("human", "climate", "space"),
        names_to = "predictor",
        values_to = "individual"
      )

    data_baseline <-
      data_variant |>
      dplyr::filter(.data[["age"]] != 3500) |>
      dplyr::mutate(
        individual = dplyr::if_else(
          .data[["predictor"]] == "human",
          0.05,
          .data[["individual"]]
        )
      )

    list_config <-
      base::list(n_bootstrap = 19L, seed = 900723L, temporal_block_length = 3L)

    res <-
      compute_human_proxy_paired_metrics(
        data_variant_units = data_variant,
        data_baseline_units = data_baseline,
        analysis = "temporal_h1",
        config = list_config
      )

    testthat::expect_equal(
      base::unique(dplyr::pull(res, "run_role")),
      base::c("variant", "baseline")
    )
    testthat::expect_true(base::all(dplyr::pull(res, "n_shared_units") == 6L))
    testthat::expect_true(base::all(dplyr::pull(res, "n_units") == 6L))

    res_reference <-
      summarise_human_proxy_temporal_decision_metric(
        data_composition = dplyr::filter(data_variant, .data[["age"]] != 3500),
        block_length = 3L,
        n_bootstrap = 19L,
        seed = 900723L
      )

    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["run_role"]] == "variant"),
        "pooled_difference"
      ),
      dplyr::pull(res_reference[["metric"]], "pooled_difference")
    )
  }
)

testthat::test_that(
  "compute_human_proxy_paired_metrics() validates inputs",
  {
    data_units <-
      tibble::tibble(region = "A", age = 2000)

    testthat::expect_error(
      compute_human_proxy_paired_metrics(
        data_variant_units = data_units,
        data_baseline_units = data_units,
        analysis = "spatial_h1",
        config = base::list(n_bootstrap = 1L, seed = 1L)
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      compute_human_proxy_paired_metrics(
        data_variant_units = data_units,
        data_baseline_units = dplyr::mutate(data_units, region = "B"),
        analysis = "temporal_h1",
        config = base::list(n_bootstrap = 1L, seed = 1L)
      ),
      regexp = "contract|share no"
    )
  }
)
