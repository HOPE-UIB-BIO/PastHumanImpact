testthat::test_that("design-sensitivity profiles cover every variant", {
  data_profiles <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv"),
      show_col_types = FALSE
    )

  data_selected <-
    data_profiles |>
    dplyr::filter(
      .data[["configuration_reference"]] ==
        "human_proxy_h1_design_sensitivity"
    )

  data_variants <-
    data_selected |>
    dplyr::mutate(
      design_variant = stringr::str_extract(
        .data[["human_predictor_specification"]],
        "(?<=__)[a-z0-9_]+$"
      )
    ) |>
    dplyr::count(.data[["design_variant"]])

  testthat::expect_equal(base::nrow(data_selected), 49L)
  testthat::expect_true(
    base::all(dplyr::pull(data_selected, "profile_role") == "sensitivity")
  )
  testthat::expect_true(
    base::all(dplyr::pull(data_selected, "proxy_support") == "spd_buffer")
  )
  testthat::expect_setequal(
    dplyr::pull(data_selected, "human_proxy"),
    c("spd", "kk10", "hyde_3_5_land_use")
  )
  testthat::expect_equal(
    dplyr::pull(data_variants, "n"),
    c(12L, 9L, 12L, 4L, 12L)
  )
  testthat::expect_equal(
    data_selected |>
      dplyr::filter(
        stringr::str_ends(
          .data[["human_predictor_specification"]],
          "__proxy_log_hyde_fixed_floor"
        )
      ) |>
      dplyr::pull("human_proxy") |>
      base::unique(),
    "hyde_3_5_land_use"
  )
  testthat::expect_invisible(validate_analysis_profiles(data_profiles))
})

testthat::test_that("design-sensitivity pipelines are registered", {
  data_profiles <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv"),
      show_col_types = FALSE
    ) |>
    dplyr::filter(
      .data[["configuration_reference"]] ==
        "human_proxy_h1_design_sensitivity"
    )

  data_contracts <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
      show_col_types = FALSE
    )

  data_runs <-
    data_contracts |>
    dplyr::filter(
      .data[["pipeline_id"]] %in% dplyr::pull(data_profiles, "profile_id")
    )

  testthat::expect_equal(base::nrow(data_runs), 49L)
  testthat::expect_equal(
    dplyr::pull(data_runs, "store_relative_path"),
    stringr::str_c(
      "sensitivity_analyses/human_proxy_h1_design_sensitivity/",
      dplyr::pull(data_runs, "pipeline_id")
    )
  )
  testthat::expect_equal(
    dplyr::pull(data_runs, "script_profile"),
    dplyr::pull(data_runs, "pipeline_id")
  )
  testthat::expect_true(
    base::all(
      c(
        "h1_human_proxy_design_sensitivity_inputs",
        "h1_human_proxy_design_sensitivity_outcomes"
      ) %in%
        dplyr::pull(data_contracts, "pipeline_id")
    )
  )
  testthat::expect_invisible(
    withr::with_dir(
      new = here::here(),
      code = validate_pipeline_contract_registry(data_contracts)
    )
  )
})
