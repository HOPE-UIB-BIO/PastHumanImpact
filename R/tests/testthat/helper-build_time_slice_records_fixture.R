build_time_slice_records_fixture <- function(
  n_records = 30L,
  ages = c(2000, 2500, 3000)
) {
  base::set.seed(900723)

  vec_ids <-
    base::as.character(base::seq_len(n_records))

  data_meta <-
    tibble::tibble(
      dataset_id = vec_ids,
      lat = stats::runif(n_records, min = 45, max = 60),
      long = stats::runif(n_records, min = 0, max = 30),
      region = "Europe"
    )

  data_record_units <-
    tibble::tibble(
      dataset_id = vec_ids,
      data_merge = purrr::map(
        .x = vec_ids,
        .f = ~ tibble::tibble(
          age = ages,
          n0 = stats::rnorm(base::length(ages)),
          roc = stats::rnorm(base::length(ages)),
          temp_annual = stats::rnorm(base::length(ages)),
          temp_cold = stats::rnorm(base::length(ages)),
          prec_summer = stats::rnorm(base::length(ages)),
          prec_win = stats::rnorm(base::length(ages)),
          spd__spd_buffer = stats::runif(base::length(ages))
        )
      )
    )

  data_specification <-
    tibble::tibble(
      model_id = "time_slice_spd_run",
      model_label = "spd (spd_buffer, common_cohort window)",
      human_candidates = list("spd__spd_buffer"),
      human_preference = list("spd__spd_buffer"),
      exploratory = FALSE,
      analytical_unit = "time_slice",
      human_proxy = "spd",
      proxy_support = "spd_buffer",
      age_window = "common_cohort",
      window_id = "common_cohort_2000_2500",
      age_min_bp = 2000,
      age_max_bp = 2500
    )

  config <-
    list(
      climate_candidates = c(
        "temp_annual",
        "temp_cold",
        "prec_summer",
        "prec_win"
      ),
      max_cor = 0.8,
      max_vif = 5,
      seed = 1234L,
      permutations = 9L,
      alpha = 0.05,
      min_unique_locations = 5L,
      min_spatial_residual_df = 3L,
      spatial_distances_km = c(250, 500)
    )

  res <-
    list(
      data_record_units = data_record_units,
      data_meta = data_meta,
      data_specification = data_specification,
      config = config,
      response_vars = c("n0", "roc")
    )

  return(res)
}
