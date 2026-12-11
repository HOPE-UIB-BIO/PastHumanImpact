#' @title Build inputs for the per-group run selection
#' @description
#' Small run tables and a support map for testing
#' `select_human_proxy_group_metric_runs()`: common-cohort comparison runs
#' at two supports, native runs at two supports plus an events run, and a
#' support map that links each proxy support to its gridded support.
#' @return
#' A list with `data_comparison_runs`, `data_runs`, and `data_support_map`.
build_group_metric_run_inputs_fixture <- function() {
  data_comparison_runs <-
    tibble::tibble(
      gridded_support = c(
        "spd_buffer", "spd_buffer", "radius_50km", "spd_buffer"
      ),
      profile_id = c("spd_cc", "kk10_cc", "kk10_r50_cc", "spd_nat"),
      analysis = "spatial_h1",
      human_proxy = c("spd", "kk10", "kk10", "spd"),
      proxy_support = c(
        "spd_buffer", "spd_buffer", "radius_50km", "spd_buffer"
      ),
      age_window = c(
        "common_cohort", "common_cohort", "common_cohort", "native"
      )
    )

  data_runs <-
    tibble::tibble(
      profile_id = c(
        "spd_cc", "spd_nat", "kk10_nat", "kk10_r50_nat", "events_nat"
      ),
      analysis = "spatial_h1",
      human_proxy = c("spd", "spd", "kk10", "kk10", "events"),
      proxy_support = c(
        "spd_buffer", "spd_buffer", "spd_buffer", "radius_50km",
        "not_applicable"
      ),
      age_window = c(
        "common_cohort", "native", "native", "native", "native"
      ),
      store = "path"
    )

  data_support_map <-
    tibble::tribble(
      ~comparison, ~human_proxy, ~proxy_support, ~gridded_support,
      "main_proxies", "spd", "spd_buffer", "spd_buffer",
      "main_proxies", "spd", "spd_buffer", "radius_50km",
      "main_proxies", "kk10", "spd_buffer", "spd_buffer",
      "main_proxies", "kk10", "radius_50km", "radius_50km",
      "supplementary", "events", "not_applicable", "not_applicable"
    )

  res <-
    list(
      data_comparison_runs = data_comparison_runs,
      data_runs = data_runs,
      data_support_map = data_support_map
    )

  return(res)
}
