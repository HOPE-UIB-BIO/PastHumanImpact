testthat::test_that("diagnose_human_overlap_record_retention() classifies", {
  data_overlap_status <-
    tibble::tibble(
      profile_id = "ov",
      dataset_id = c("1", "2", "3", "4"),
      status = c(
        "estimated", "insufficient_residual_df", "estimated",
        "insufficient_unique_ages"
      )
    )

  data_single_status <-
    tibble::tibble(
      profile_id = "ov",
      proxy_role = c(base::rep("demography", 4L), base::rep("land_use", 3L)),
      dataset_id = c("1", "2", "3", "4", "1", "2", "4"),
      status = c(
        "estimated", "estimated", "estimated", "insufficient_unique_ages",
        "estimated_residual_temporal_dependence", "estimated",
        "insufficient_unique_ages"
      )
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c("1", "2", "3", "4"),
      region = c("Europe", "Europe", "Asia", "Asia")
    )

  res <-
    diagnose_human_overlap_record_retention(
      data_overlap_status = data_overlap_status,
      data_single_status = data_single_status,
      data_meta = data_meta
    )

  testthat::expect_named(res, c("records", "summary"))

  testthat::expect_named(
    res[["records"]],
    c(
      "profile_id", "dataset_id", "region", "overlap_status",
      "demography_status", "land_use_status", "is_estimable_overlap",
      "is_estimable_both_single", "retention_class"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res[["records"]], "retention_class"),
    c(
      "estimable_in_all_models", "dropped_by_overlap_model",
      "estimable_only_in_overlap_model",
      "not_estimable_in_both_single_proxy_runs"
    )
  )

  testthat::expect_true(
    base::is.na(dplyr::pull(res[["records"]], "land_use_status")[3])
  )

  data_all <-
    res[["summary"]] |>
    dplyr::filter(.data[["region"]] == "all")

  testthat::expect_equal(base::sum(dplyr::pull(data_all, "n_records")), 4L)

  testthat::expect_equal(
    res[["summary"]] |>
      dplyr::filter(
        .data[["region"]] == "Europe",
        .data[["retention_class"]] == "dropped_by_overlap_model"
      ) |>
      dplyr::pull("n_records"),
    1L
  )
})

testthat::test_that("diagnose_human_overlap_record_retention() validates", {
  testthat::expect_error(
    diagnose_human_overlap_record_retention(
      data_overlap_status = tibble::tibble(dataset_id = "1"),
      data_single_status = tibble::tibble(),
      data_meta = tibble::tibble()
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    diagnose_human_overlap_record_retention(
      data_overlap_status = tibble::tibble(
        profile_id = "ov",
        dataset_id = "1",
        status = "estimated"
      ),
      data_single_status = tibble::tibble(
        profile_id = "ov",
        proxy_role = "population",
        dataset_id = "1",
        status = "estimated"
      ),
      data_meta = tibble::tibble(dataset_id = "1", region = "Asia")
    ),
    regexp = "contract"
  )
})
