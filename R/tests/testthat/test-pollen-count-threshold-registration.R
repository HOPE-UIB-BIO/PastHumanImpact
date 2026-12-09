testthat::test_that("every pollen-count filter has its upstream stores", {
  data_filters <-
    load_pollen_count_filters(
      here::here("R", "analyses", "00_profiles", "pollen_count_filters.csv")
    )

  data_contracts <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
      show_col_types = FALSE
    )

  vec_scripts <-
    c(
      "R/analyses/01_data_preparation/04_pollen/pipeline.R",
      stringr::str_c(
        "R/analyses/01_data_preparation/03_archaeological_proxies/",
        c("events", "spd"),
        "/pipeline.R"
      ),
      "R/analyses/01_data_preparation/05_paps/pipeline.R",
      "R/analyses/01_data_preparation/06_predictors/pipeline.R",
      stringr::str_c(
        "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/01_inputs/",
        "pipeline.R"
      )
    )

  data_stores <-
    tidyr::expand_grid(
      pollen_count_filter_id = dplyr::pull(
        data_filters,
        "pollen_count_filter_id"
      ),
      script = vec_scripts
    ) |>
    dplyr::mutate(
      store_relative_path = purrr::map2_chr(
        .x = .data[["script"]],
        .y = .data[["pollen_count_filter_id"]],
        .f = ~ resolve_pipeline_profile_store(
          data_contracts = data_contracts,
          script = .x,
          script_profile = .y
        )
      )
    )

  testthat::expect_equal(
    data_stores |>
      dplyr::filter(.data[["pollen_count_filter_id"]] == "target_150_min_25") |>
      dplyr::pull("store_relative_path"),
    c(
      "data_preparation/pollen",
      "data_preparation/events",
      "data_preparation/spd",
      "data_preparation/paps",
      "data_preparation/predictors",
      "analyses_h1/human_proxy_inputs"
    )
  )

  testthat::expect_equal(
    data_stores |>
      dplyr::filter(
        .data[["pollen_count_filter_id"]] == "target_300_min_150"
      ) |>
      dplyr::pull("store_relative_path"),
    c(
      "data_preparation/pollen_target_300_min_150",
      "data_preparation/events_target_300_min_150",
      "data_preparation/spd_target_300_min_150",
      "data_preparation/paps_target_300_min_150",
      "data_preparation/predictors_target_300_min_150",
      "analyses_h1/pollen_target_300_min_150/human_proxy_inputs"
    )
  )
})

testthat::test_that("pollen-count sensitivity H1 runs are registered", {
  data_filters <-
    load_pollen_count_filters(
      here::here("R", "analyses", "00_profiles", "pollen_count_filters.csv")
    )

  data_profiles <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv"),
      show_col_types = FALSE
    )

  data_contracts <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
      show_col_types = FALSE
    )

  data_variant <-
    data_profiles |>
    dplyr::filter(
      .data[["configuration_reference"]] ==
        "human_proxy_h1_pollen_target_300_min_150"
    )

  testthat::expect_equal(base::nrow(data_variant), 2L)

  testthat::expect_true(
    base::all(dplyr::pull(data_variant, "human_proxy") == "spd")
  )

  testthat::expect_true(
    base::all(dplyr::pull(data_variant, "profile_role") == "sensitivity")
  )

  vec_stores <-
    data_contracts |>
    dplyr::filter(
      .data[["script_profile"]] %in% dplyr::pull(data_variant, "profile_id")
    ) |>
    dplyr::pull("store_relative_path")

  testthat::expect_setequal(
    vec_stores,
    stringr::str_c(
      "analyses_h1/pollen_target_300_min_150/",
      stringr::str_remove(
        dplyr::pull(data_variant, "profile_id"),
        "_pollen_target_300_min_150$"
      )
    )
  )

  testthat::expect_equal(
    resolve_human_proxy_h1_inputs_store(
      profile_id = dplyr::first(dplyr::pull(data_variant, "profile_id")),
      data_profiles = data_profiles,
      data_filters = data_filters,
      data_contracts = data_contracts,
      script_inputs = stringr::str_c(
        "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/01_inputs/",
        "pipeline.R"
      )
    ),
    "analyses_h1/pollen_target_300_min_150/human_proxy_inputs"
  )

  testthat::expect_invisible(
    validate_target_pipeline_style(
      path_pipeline = here::here(
        "R/analyses/91_sensitivity_analyses/pollen_count_threshold/pipeline.R"
      ),
      runner =
        "R/analyses/91_sensitivity_analyses/pollen_count_threshold/00_run.R"
    )
  )
})
