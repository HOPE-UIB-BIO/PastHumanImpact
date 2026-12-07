testthat::test_that("filter_human_proxy_group_set() returns each set", {
  data_status <-
    build_group_set_status_fixture()

  data_common <-
    select_human_proxy_common_groups(data_status = data_status)

  testthat::expect_identical(
    select_group_set_keys_fixture(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "all_estimable_groups"
    ),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Cold", "spd_native:Polar")
  )
  testthat::expect_identical(
    select_group_set_keys_fixture(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "common_groups"
    ),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Cold")
  )
  # The converged common groups stay identical across proxies.
  testthat::expect_identical(
    select_group_set_keys_fixture(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "common_groups_converged"
    ),
    c("kk10_native:Arid", "spd_native:Arid")
  )
  testthat::expect_identical(
    select_group_set_keys_fixture(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "all_estimable_groups_converged"
    ),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Polar")
  )
})

testthat::test_that("filter_human_proxy_group_set() validates input", {
  data_status <-
    build_group_set_status_fixture()

  data_common <-
    select_human_proxy_common_groups(data_status = data_status)

  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "some_groups"
    ),
    regexp = "`group_set` must be one of"
  )
  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = dplyr::select(
        data_status, -"has_accepted_predictor_model"
      ),
      data_common_groups = data_common,
      group_set = "common_groups"
    ),
    regexp = "`data_status` must contain"
  )
  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = data_status,
      data_common_groups = dplyr::select(data_common, -"region"),
      group_set = "common_groups"
    ),
    regexp = "`data_common_groups` must contain"
  )
})
