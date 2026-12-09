testthat::test_that(
  "resolve_human_proxy_h1_inputs_store() follows the configuration",
  {
    profiles <-
      tibble::tibble(
        profile_id = c("run_baseline", "run_strict"),
        configuration_reference = c(
          "human_proxy_h1",
          "human_proxy_h1_pollen_target_300_min_150"
        )
      )

    contracts <-
      tibble::tibble(
        script = c("R/inputs.R", "R/inputs.R", "R/run.R"),
        store_relative_path = c(
          "h1/human_proxy_inputs",
          "h1/strict/human_proxy_inputs",
          "h1/run_strict"
        ),
        script_profile = c(
          "target_150_min_25",
          "target_300_min_150",
          "run_strict"
        )
      )

    res <-
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_strict",
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      )

    testthat::expect_type(res, "character")

    testthat::expect_length(res, 1L)

    testthat::expect_equal(res, "h1/strict/human_proxy_inputs")

    testthat::expect_equal(
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_baseline",
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      "h1/human_proxy_inputs"
    )
  }
)

testthat::test_that(
  "resolve_human_proxy_h1_inputs_store() validates the profile",
  {
    profiles <-
      tibble::tibble(
        profile_id = c("run_baseline", "run_other"),
        configuration_reference = c("human_proxy_h1", "main")
      )

    contracts <-
      tibble::tibble(
        script = "R/inputs.R",
        store_relative_path = "h1/human_proxy_inputs",
        script_profile = "target_150_min_25"
      )

    testthat::expect_error(
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_missing",
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      regexp = "run_missing"
    )

    testthat::expect_error(
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_other",
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      regexp = "main"
    )

    testthat::expect_error(
      resolve_human_proxy_h1_inputs_store(
        profile_id = c("run_baseline", "run_other"),
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_baseline",
        data_profiles = dplyr::select(profiles, -"configuration_reference"),
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      regexp = "contract"
    )
  }
)

testthat::test_that(
  "resolve_human_proxy_h1_inputs_store() needs a registered store",
  {
    profiles <-
      tibble::tibble(
        profile_id = "run_strict",
        configuration_reference = "human_proxy_h1_pollen_target_300_min_150"
      )

    contracts <-
      tibble::tibble(
        script = "R/inputs.R",
        store_relative_path = "h1/human_proxy_inputs",
        script_profile = "target_150_min_25"
      )

    testthat::expect_error(
      resolve_human_proxy_h1_inputs_store(
        profile_id = "run_strict",
        data_profiles = profiles,
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script_inputs = "R/inputs.R"
      ),
      regexp = "0 contract rows"
    )
  }
)
