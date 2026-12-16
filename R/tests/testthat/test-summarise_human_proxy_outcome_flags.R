build_outcome_flag_inputs <- function() {
  data_cells <-
    tibble::tibble(
      analysis = c("spatial_h1", "spatial_h1", "temporal_h1", "h2"),
      human_proxy = c("kk10", "spd", "spd", "hyde_3_5_land_use"),
      age_window = c("native", "native", "common_cohort", "native"),
      outcome_class = c("human", "climate", "climate", "climate"),
      class_changes_between_profiles = c(TRUE, FALSE, FALSE, TRUE)
    )

  data_design <-
    tibble::tibble(
      analysis = c("spatial_h1", "spatial_h1", "spatial_h1", "temporal_h1"),
      human_proxy = c("kk10", "kk10", "spd", "spd"),
      age_window = c("native", "native", "native", "common_cohort"),
      record_set = c(
        "all_records", "all_records", "all_records", "shared_records"
      ),
      design_variant = c(
        "radius_50km_support", "native_window_extension",
        "proxy_rank_within_unit", "climate_principal_components"
      ),
      is_reported = c(TRUE, TRUE, FALSE, TRUE),
      # The extension and the unreported variant must not raise a flag.
      class_changes = c(TRUE, TRUE, TRUE, FALSE)
    )

  data_robustness <-
    tibble::tibble(
      analysis = c("spatial_h1", "spatial_h1", "temporal_h1"),
      human_proxy = c("kk10", "spd", "spd"),
      age_window = c("native", "native", "common_cohort"),
      is_headline_profile = c(TRUE, FALSE, TRUE),
      class_changed = c(TRUE, TRUE, FALSE)
    )

  data_h2_metrics <-
    tibble::tibble(
      analysis = "h2",
      human_proxy = "hyde_3_5_land_use",
      age_window = c("native", "native"),
      profile = c("zero_truncated", "signed"),
      group_set = c(
        "all_estimable_groups_converged", "all_estimable_groups_converged"
      ),
      lwr_95 = c(-0.2, -0.3),
      upr_95 = c(0.1, -0.1)
    )

  list(
    data_cells = data_cells,
    data_design = data_design,
    data_robustness = data_robustness,
    data_h2_metrics = data_h2_metrics
  )
}

testthat::test_that(
  "summarise_human_proxy_outcome_flags() flags each kind of instability",
  {
    list_inputs <-
      build_outcome_flag_inputs()

    res <-
      summarise_human_proxy_outcome_flags(
        data_cells = list_inputs[["data_cells"]],
        data_design = list_inputs[["data_design"]],
        data_robustness = list_inputs[["data_robustness"]],
        data_h2_metrics = list_inputs[["data_h2_metrics"]]
      )

    testthat::expect_equal(base::nrow(res), 4L)

    testthat::expect_equal(
      dplyr::pull(res, "flag_text"),
      c("P, D, R", "", "", "P, NC")
    )

    testthat::expect_equal(
      dplyr::pull(res, "flag_converged"),
      c(FALSE, FALSE, FALSE, TRUE)
    )

    testthat::expect_equal(
      dplyr::pull(res, "is_stable"),
      c(FALSE, TRUE, TRUE, FALSE)
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_outcome_flags() works without H2 metrics",
  {
    list_inputs <-
      build_outcome_flag_inputs()

    res <-
      summarise_human_proxy_outcome_flags(
        data_cells = dplyr::filter(
          list_inputs[["data_cells"]],
          .data[["analysis"]] != "h2"
        ),
        data_design = list_inputs[["data_design"]],
        data_robustness = list_inputs[["data_robustness"]]
      )

    testthat::expect_false(base::any(dplyr::pull(res, "flag_converged")))

    testthat::expect_error(
      summarise_human_proxy_outcome_flags(
        data_cells = dplyr::select(
          list_inputs[["data_cells"]],
          -"class_changes_between_profiles"
        ),
        data_design = list_inputs[["data_design"]],
        data_robustness = list_inputs[["data_robustness"]]
      ),
      regexp = "data_cells"
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_outcome_flags() needs no H1 check tables for H2",
  {
    list_inputs <-
      build_outcome_flag_inputs()

    res <-
      summarise_human_proxy_outcome_flags(
        data_cells = dplyr::filter(
          list_inputs[["data_cells"]],
          .data[["analysis"]] == "h2"
        ),
        data_h2_metrics = list_inputs[["data_h2_metrics"]]
      )

    testthat::expect_equal(dplyr::pull(res, "flag_text"), "P, NC")
  }
)
