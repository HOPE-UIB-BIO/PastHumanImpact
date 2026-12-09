testthat::test_that(
  "compute_spatial_importance_subset_balance() matches a weighted lm",
  {
    base::set.seed(900723)

    data_records <-
      tibble::tibble(
        model_id = stringr::str_c("m", base::seq_len(24)),
        region = base::rep(base::c("A", "B"), each = 12),
        climatezone = base::rep(base::c("cold", "warm"), times = 12),
        zero_balance = stats::runif(24, min = -1, max = 1),
        zero_weight = stats::runif(24, min = 0.1, max = 1),
        signed_difference = stats::runif(24, min = -0.2, max = 0.2),
        signed_weight = stats::runif(24, min = 0.1, max = 1)
      )

    vec_mem <-
      base::c(stats::rnorm(12), base::rep(0, 12))

    data_full <-
      dplyr::mutate(data_records, mem = vec_mem)

    value_full <-
      compute_weighted_stratum_balance(data_full)

    list_fit <-
      base::list(
        dbmem = base::list(basis = tibble::tibble(MEM1 = vec_mem)),
        selection = base::list(selected_names = "MEM1"),
        estimates = tibble::tibble(
          aggregation_level = "overall",
          profile = "zero_truncated",
          adjusted_balance = value_full
        )
      )

    data_subsets <-
      dplyr::bind_rows(
        tibble::tibble(
          subset_id = "all",
          model_id = dplyr::pull(data_records, "model_id")
        ),
        tibble::tibble(
          subset_id = "without_a",
          model_id = stringr::str_c("m", 13:24)
        ),
        tibble::tibble(
          subset_id = "thinned",
          model_id = stringr::str_c("m", base::c(1:8, 13:20))
        )
      )

    res <-
      compute_spatial_importance_subset_balance(
        data_records = data_records,
        result_spatial_importance = list_fit,
        data_subsets = data_subsets,
        profile = "zero_truncated",
        n_bootstrap = 0L
      )

    testthat::expect_named(
      res,
      base::c(
        "subset_id", "profile", "adjusted_balance", "lwr_95", "upr_95",
        "n_records", "n_human_dominant", "n_bootstrap",
        "n_failed_replicates"
      )
    )
    testthat::expect_equal(
      dplyr::pull(res, "subset_id"),
      base::c("all", "without_a", "thinned")
    )
    testthat::expect_equal(
      dplyr::pull(res, "adjusted_balance"),
      base::c(
        value_full,
        compute_weighted_stratum_balance(
          dplyr::filter(data_full, .data[["region"]] == "B")
        ),
        compute_weighted_stratum_balance(
          dplyr::filter(
            data_full,
            .data[["model_id"]] %in% stringr::str_c("m", base::c(1:8, 13:20))
          )
        )
      ),
      tolerance = 1e-8
    )
    testthat::expect_equal(
      dplyr::pull(res, "n_records"),
      base::c(24L, 12L, 16L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "n_human_dominant")[1],
      base::sum(dplyr::pull(data_records, "zero_balance") > 0)
    )
    testthat::expect_true(
      base::all(base::is.na(dplyr::pull(res, "lwr_95")))
    )
  }
)

testthat::test_that(
  "compute_spatial_importance_subset_balance() bootstraps like the full",
  {
    base::set.seed(900723)

    data_records <-
      tibble::tibble(
        model_id = stringr::str_c("m", base::seq_len(20)),
        region = base::rep(base::c("A", "B"), each = 10),
        climatezone = base::rep(base::c("cold", "warm"), times = 10),
        zero_balance = stats::runif(20, min = -1, max = 1),
        zero_weight = stats::runif(20, min = 0.1, max = 1),
        signed_difference = stats::runif(20, min = -0.2, max = 0.2),
        signed_weight = stats::runif(20, min = 0.1, max = 1)
      )

    value_signed <-
      stats::weighted.mean(
        dplyr::pull(data_records, "signed_difference"),
        dplyr::pull(data_records, "signed_weight")
      )

    list_fit <-
      base::list(
        dbmem = base::list(basis = tibble::tibble(MEM1 = base::rep(0, 20))),
        selection = base::list(selected_names = base::character()),
        estimates = tibble::tibble(
          aggregation_level = "overall",
          profile = "signed",
          adjusted_balance = value_signed
        )
      )

    res <-
      compute_spatial_importance_subset_balance(
        data_records = data_records,
        result_spatial_importance = list_fit,
        data_subsets = tibble::tibble(
          subset_id = "all",
          model_id = dplyr::pull(data_records, "model_id")
        ),
        profile = "signed",
        n_bootstrap = 49L,
        seed = 900723L
      )

    res_reference <-
      compute_spatial_importance_bootstrap(
        data_records = data_records,
        result_spatial_importance = list_fit,
        profile = "signed",
        n_bootstrap = 49L,
        seed = 900723L
      )

    testthat::expect_equal(
      dplyr::pull(res, "lwr_95"),
      dplyr::pull(res_reference, "lwr_95")
    )
    testthat::expect_equal(
      dplyr::pull(res, "upr_95"),
      dplyr::pull(res_reference, "upr_95")
    )
    testthat::expect_equal(dplyr::pull(res, "n_bootstrap"), 49L)
  }
)

testthat::test_that(
  "compute_spatial_importance_subset_balance() checks its inputs",
  {
    data_records <-
      tibble::tibble(
        model_id = base::c("m1", "m2"),
        region = "A",
        climatezone = base::c("cold", "warm"),
        zero_balance = base::c(0.1, -0.2),
        zero_weight = base::c(1, 1)
      )

    list_fit <-
      base::list(
        dbmem = base::list(basis = tibble::tibble(MEM1 = base::c(0, 0))),
        selection = base::list(selected_names = base::character()),
        estimates = tibble::tibble(
          aggregation_level = "overall",
          profile = "zero_truncated",
          adjusted_balance = 0.5
        )
      )

    testthat::expect_error(
      compute_spatial_importance_subset_balance(
        data_records = data_records,
        result_spatial_importance = list_fit,
        data_subsets = tibble::tibble(subset_id = "x", model_id = "m9")
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      compute_spatial_importance_subset_balance(
        data_records = data_records,
        result_spatial_importance = list_fit,
        data_subsets = tibble::tibble(subset_id = "x", model_id = "m1")
      ),
      regexp = "does not reproduce"
    )
  }
)
