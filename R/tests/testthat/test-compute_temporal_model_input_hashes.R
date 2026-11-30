data_input_fixture <-
  tibble::tibble(
    analysis = base::rep("pap_temporal", 6L),
    variable = base::rep(c("n0", "roc"), each = 3L),
    region = "Europe",
    climatezone = "Arid",
    dataset_id = base::rep(c("1", "1", "2"), 2L),
    age = base::rep(c(500, 1000, 500), 2L),
    value = c(1, 2, 3, 0.1, 0.2, 0.3),
    n_records = 2L
  )

vec_output_names <-
  c("analysis", "variable", "region", "climatezone", "input_data_hash")

testthat::test_that(
  "compute_temporal_model_input_hashes() returns one row per model",
  {
    res <-
      compute_temporal_model_input_hashes(data_model = data_input_fixture)

    vec_hashes <-
      dplyr::pull(res, input_data_hash)

    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_named(res, vec_output_names)
    testthat::expect_equal(base::nrow(res), 2L)
    testthat::expect_type(vec_hashes, "character")
    testthat::expect_false(base::any(base::is.na(vec_hashes)))
    testthat::expect_equal(base::length(base::unique(vec_hashes)), 2L)
  }
)

testthat::test_that(
  "compute_temporal_model_input_hashes() ignores row order",
  {
    res_sorted <-
      compute_temporal_model_input_hashes(data_model = data_input_fixture) |>
      dplyr::arrange(.data[["variable"]])

    res_reversed <-
      compute_temporal_model_input_hashes(
        data_model = data_input_fixture[base::rev(base::seq_len(6L)), ]
      ) |>
      dplyr::arrange(.data[["variable"]])

    testthat::expect_equal(res_sorted, res_reversed)
  }
)

testthat::test_that(
  "compute_temporal_model_input_hashes() changes only the changed model",
  {
    data_changed <-
      dplyr::mutate(
        data_input_fixture,
        value = dplyr::if_else(
          .data[["variable"]] == "roc" & .data[["age"]] == 1000,
          0.25,
          .data[["value"]]
        )
      )

    data_dropped <-
      dplyr::filter(
        data_input_fixture,
        !(.data[["variable"]] == "roc" & .data[["dataset_id"]] == "2")
      )

    vec_old <-
      compute_temporal_model_input_hashes(data_model = data_input_fixture) |>
      dplyr::arrange(.data[["variable"]]) |>
      dplyr::pull(input_data_hash)

    vec_changed <-
      compute_temporal_model_input_hashes(data_model = data_changed) |>
      dplyr::arrange(.data[["variable"]]) |>
      dplyr::pull(input_data_hash)

    vec_dropped <-
      compute_temporal_model_input_hashes(data_model = data_dropped) |>
      dplyr::arrange(.data[["variable"]]) |>
      dplyr::pull(input_data_hash)

    testthat::expect_equal(vec_changed[1], vec_old[1])
    testthat::expect_false(vec_changed[2] == vec_old[2])
    testthat::expect_equal(vec_dropped[1], vec_old[1])
    testthat::expect_false(vec_dropped[2] == vec_old[2])
  }
)

testthat::test_that(
  "compute_temporal_model_input_hashes() validates inputs",
  {
    testthat::expect_error(
      compute_temporal_model_input_hashes(data_model = "not a data frame"),
      regexp = "data frame"
    )
    testthat::expect_error(
      compute_temporal_model_input_hashes(
        data_model = dplyr::select(data_input_fixture, -"region")
      ),
      regexp = "columns"
    )
    testthat::expect_error(
      compute_temporal_model_input_hashes(
        data_model = dplyr::select(data_input_fixture, -"age")
      ),
      regexp = "columns"
    )
    testthat::expect_error(
      compute_temporal_model_input_hashes(
        data_model = data_input_fixture,
        model_columns = character()
      ),
      regexp = "model_columns"
    )
  }
)

testthat::test_that(
  "compute_temporal_model_input_hashes() handles empty input",
  {
    res <-
      compute_temporal_model_input_hashes(
        data_model = data_input_fixture[0, ]
      )

    testthat::expect_equal(base::nrow(res), 0L)
    testthat::expect_named(res, vec_output_names)
  }
)
