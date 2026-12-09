build_pollen_count_filters_fixture <- function() {
  res <-
    tibble::tibble(
      pollen_count_filter_id = c("target_150_min_25", "target_300_min_150"),
      min_n_grains = c(25, 150),
      target_n_grains = c(150, 300),
      percentage_samples = c(50, 50),
      maximum_age_extrapolation = c(3000, 3000),
      min_n_levels = c(5, 5),
      filter_role = c("canonical", "sensitivity"),
      h1_configuration_reference = c(
        "human_proxy_h1",
        "human_proxy_h1_pollen_target_300_min_150"
      ),
      h1_inputs_table_folder = c("Inputs", "Inputs_pollen_target_300_min_150"),
      description = c("Baseline", "Stricter")
    )

  return(res)
}
