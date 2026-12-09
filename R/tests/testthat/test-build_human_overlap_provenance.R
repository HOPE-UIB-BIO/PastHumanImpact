testthat::test_that("build_human_overlap_provenance() lists the sources", {
  list_fixture <-
    build_overlap_run_results_fixture()

  res <-
    build_human_overlap_provenance(
      fingerprint_runs = c(rec_ov = "a1", slice_ov = "b2"),
      fingerprint_single_runs = c(rec_spd = "c3", outcomes = "d4"),
      fingerprint_inputs = "e5",
      config = list(
        n_bootstrap = 1999L,
        seed = 1234L,
        temporal_block_length = 3L
      ),
      data_shared_units = list_fixture[["shared_units"]]
    )

  testthat::expect_named(res, c("item", "role", "value"))

  testthat::expect_identical(
    dplyr::pull(res, "item"),
    c(
      "rec_ov", "slice_ov", "rec_spd", "outcomes", "inputs", "n_bootstrap",
      "seed", "temporal_block_length", "n_shared_units_spatial_h1",
      "n_shared_units_temporal_h1"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "role"),
    c(
      "overlap_run", "overlap_run", "single_proxy_run", "single_proxy_run",
      "single_proxy_inputs", "setting", "setting", "setting", "shared_units",
      "shared_units"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "value"),
    c("a1", "b2", "c3", "d4", "e5", "1999", "1234", "3", "2", "1")
  )
})

testthat::test_that("build_human_overlap_provenance() checks the config", {
  list_fixture <-
    build_overlap_run_results_fixture()

  testthat::expect_error(
    build_human_overlap_provenance(
      fingerprint_runs = c(rec_ov = "a1"),
      fingerprint_single_runs = c(rec_spd = "c3"),
      fingerprint_inputs = "e5",
      config = list(n_bootstrap = 1999L),
      data_shared_units = list_fixture[["shared_units"]]
    ),
    "provenance inputs"
  )
})
