build_human_proxy_run_fixture <- function(n_records = 24L) {
  vec_ages <-
    base::seq(2000, 7000, by = 500)

  data_meta <-
    tibble::tibble(
      dataset_id = stringr::str_c("d", base::seq_len(n_records)),
      region = base::rep(base::c("A", "B"), each = n_records / 2),
      climatezone = base::rep(base::c("cold", "warm"), times = n_records / 2),
      long = base::rep(base::seq(0, 22, length.out = n_records / 2), 2),
      lat = base::rep(base::c(45, 55), each = n_records / 2) +
        base::rep(base::c(0, 1), times = n_records / 2)
    )

  data_record_units <-
    data_meta |>
    dplyr::select(dplyr::all_of("dataset_id")) |>
    dplyr::mutate(
      window_id = "common_cohort_2000_7000",
      age_min_bp = 2000,
      age_max_bp = 7000,
      data_merge = purrr::map(
        .x = base::seq_len(n_records),
        .f = ~ {
          vec_trend <-
            base::seq_along(vec_ages) / base::length(vec_ages)

          tibble::tibble(
            age = vec_ages,
            r1 = vec_trend + stats::rnorm(base::length(vec_ages), sd = 0.3),
            r2 = stats::rnorm(base::length(vec_ages)),
            temp_annual = vec_trend + stats::rnorm(base::length(vec_ages)),
            temp_cold = stats::rnorm(base::length(vec_ages)),
            prec_summer = stats::rnorm(base::length(vec_ages)),
            prec_win = stats::rnorm(base::length(vec_ages)),
            spd__spd_buffer = base::sqrt(
              vec_trend + stats::runif(base::length(vec_ages))
            )
          )
        }
      )
    ) |>
    dplyr::relocate(dplyr::all_of("window_id"))

  data_record_climate <-
    select_shared_climate_predictors(
      data_units = data_record_units,
      unit_columns = base::c("window_id", "dataset_id")
    )

  data_slice_units <-
    prepare_hvarpart_timebin_data(
      data_source = data_record_units |>
        dplyr::select(dplyr::all_of(base::c("dataset_id", "data_merge"))),
      data_meta = data_meta
    ) |>
    dplyr::mutate(slice_set = "common_set", .before = 1L)

  data_slice_climate <-
    select_shared_climate_predictors(
      data_units = data_slice_units,
      unit_columns = base::c("slice_set", "region", "age")
    )

  data_profiles <-
    tibble::tibble(
      profile_id = base::c("record_run", "slice_run"),
      analytical_unit = base::c("within_dataset", "time_slice"),
      human_proxy = "spd",
      proxy_support = "spd_buffer",
      age_window = "common_cohort"
    )

  data_windows <-
    tibble::tibble(
      human_proxy = "spd",
      age_window = "common_cohort",
      window_id = "common_cohort_2000_7000",
      age_min_bp = 2000,
      age_max_bp = 7000
    )

  data_specifications <-
    build_human_proxy_h1_specifications(
      data_profiles = data_profiles,
      data_windows = data_windows,
      event_columns = "fi"
    )

  list_config <-
    base::list(
      seed = 900723L,
      permutations = 9L,
      alpha = 0.05,
      min_unique_ages = 10L,
      min_temporal_residual_df = 3L,
      temporal_distances_years = 500,
      min_unique_locations = 5L,
      min_spatial_residual_df = 3L,
      spatial_distances_km = 1000,
      n_bootstrap = 19L,
      temporal_block_length = 3L,
      common_slice_set = "common_set",
      native_slice_set = "native_set",
      max_cor = 0.8,
      max_vif = 5
    )

  res <-
    base::list(
      meta = data_meta,
      record_units = data_record_units,
      record_climate = data_record_climate,
      slice_units = data_slice_units,
      slice_climate = data_slice_climate,
      specifications = data_specifications,
      config = list_config
    )

  return(res)
}
