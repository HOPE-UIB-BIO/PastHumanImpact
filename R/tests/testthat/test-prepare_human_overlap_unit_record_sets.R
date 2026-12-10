testthat::test_that(
  "prepare_human_overlap_unit_record_sets() stacks both record sets",
  {
    data_units <-
      tibble::tibble(
        profile_id = base::rep("slice_ov", 3L),
        region = c("Europe", "Europe", "Asia"),
        age = c(2000L, 3000L, 2000L),
        human_common = c(0.1, 0.2, 0.3),
        is_main_shared_unit = c(FALSE, TRUE, TRUE)
      )

    res <-
      prepare_human_overlap_unit_record_sets(
        data_unit_values = data_units
      )

    testthat::expect_named(
      res,
      c(
        "record_set",
        "profile_id",
        "region",
        "age",
        "human_common",
        "is_main_shared_unit"
      )
    )

    testthat::expect_identical(
      dplyr::pull(res, "record_set"),
      c(
        base::rep("all_estimable", 3L),
        base::rep("main_shared", 2L)
      )
    )

    testthat::expect_identical(
      dplyr::pull(res, "human_common"),
      c(0.1, 0.2, 0.3, 0.2, 0.3)
    )
  }
)

testthat::test_that(
  "prepare_human_overlap_unit_record_sets() keeps an empty shared set",
  {
    data_units <-
      tibble::tibble(
        region = "Europe",
        age = 2000L,
        is_main_shared_unit = FALSE
      )

    res <-
      prepare_human_overlap_unit_record_sets(
        data_unit_values = data_units
      )

    testthat::expect_identical(
      dplyr::pull(res, "record_set"),
      "all_estimable"
    )
  }
)

testthat::test_that(
  "prepare_human_overlap_unit_record_sets() checks inputs",
  {
    testthat::expect_error(
      prepare_human_overlap_unit_record_sets(
        data_unit_values = tibble::tibble(region = "Europe")
      ),
      "unit record-set inputs"
    )

    testthat::expect_error(
      prepare_human_overlap_unit_record_sets(
        data_unit_values = tibble::tibble(is_main_shared_unit = "yes")
      ),
      "unit record-set inputs"
    )
  }
)
