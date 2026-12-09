build_design_sensitivity_reference_fixture <- function() {
  res <-
    tibble::tibble(
      model_id = c("ref_spd_common", "ref_kk10_native", "ref_kk10_slice"),
      model_label = c("spd", "kk10", "kk10 slice"),
      human_candidates = list("spd__b", "kk10__b", "kk10__b"),
      human_preference = list("spd__b", "kk10__b", "kk10__b"),
      exploratory = FALSE,
      analytical_unit = c("within_dataset", "within_dataset", "time_slice"),
      human_proxy = c("spd", "kk10", "kk10"),
      proxy_support = "spd_buffer",
      age_window = c("common_cohort", "native", "native"),
      window_id = c("common_2000_8000", "native_500_8000", "native_500_8000"),
      age_min_bp = c(2000, 500, 500),
      age_max_bp = 8000
    )

  return(res)
}
