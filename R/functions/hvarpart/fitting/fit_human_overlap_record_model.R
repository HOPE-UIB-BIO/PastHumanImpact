#' @title Fit one time-controlled demography and land-use overlap model
#' @description
#' Fit the overlap model of one record (spatial H1): demography, land use,
#' and climate as separate focal groups with standardised age (time) as the
#' structural control, under the same age and residual-df rules as the
#' single-proxy runs.
#' @param data_dataset
#' One record's data frame with the age, response, and predictor columns.
#' @param response_vars
#' Character vector of response columns.
#' @param predictor_vars
#' Named list with exactly the groups `demography`, `land_use`, and
#' `climate`.
#' @param age_col
#' Age column.
#' @param min_unique_ages
#' Minimum number of unique ages.
#' @param min_residual_df
#' Minimum residual degrees of freedom of the full model.
#' @return
#' A list with `status`, `n_samples`, `n_unique_ages`, `design_rank`,
#' `residual_df`, `overlap_hvarpart` (`NULL` unless estimated), and
#' `total_adjusted_r_squared` (`NA` unless estimated).
#' @details
#' Ages are checked first (`"incomplete_ages"`, `"repeated_ages"`,
#' `"insufficient_unique_ages"`). The design is then checked with
#' `diagnose_temporal_hvarpart_design()`, with both proxies in its human
#' group, so rank and residual df count every predictor of the overlap
#' model. A proxy that is constant or not finite gives
#' `"missing_predictor_group"`. Other statuses are those of the design
#' check (`"no_response_variation"`, `"rank_deficient"`,
#' `"insufficient_residual_df"`, ...). An estimable record is fitted with
#' `fit_human_overlap_hvarpart()` with the groups `demography`, `land_use`,
#' `climate`, and `time` and has status `"estimated"`. Residual Moran
#' diagnostics are not computed.
#' @examples
#' \dontrun{
#' fit_human_overlap_record_model(
#'   data_dataset = data_record,
#'   response_vars = c("n0", "n1"),
#'   predictor_vars = list(
#'     demography = "spd__spd_buffer",
#'     land_use = "kk10__spd_buffer",
#'     climate = "temp_annual"
#'   )
#' )
#' }
fit_human_overlap_record_model <- function(
  data_dataset,
  response_vars,
  predictor_vars,
  age_col = "age",
  min_unique_ages = 10L,
  min_residual_df = 5L
) {
  assertthat::assert_that(
    is.data.frame(data_dataset),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.list(predictor_vars),
    setequal(names(predictor_vars), c("demography", "land_use", "climate")),
    length(predictor_vars) == 3L,
    assertthat::is.string(age_col),
    age_col %in% names(data_dataset),
    is.numeric(data_dataset[[age_col]]),
    msg = "Overlap record model inputs do not satisfy the contract."
  )

  vec_ages <-
    data_dataset[[age_col]]

  n_unique_ages <-
    dplyr::n_distinct(vec_ages[is.finite(vec_ages)])

  initial_status <-
    dplyr::case_when(
      any(!is.finite(vec_ages)) ~ "incomplete_ages",
      anyDuplicated(vec_ages) > 0L ~ "repeated_ages",
      n_unique_ages < min_unique_ages ~ "insufficient_unique_ages",
      .default = NA_character_
    )

  if (
    !is.na(initial_status)
  ) {
    res <-
      list(
        status = initial_status,
        n_samples = nrow(data_dataset),
        n_unique_ages = n_unique_ages,
        design_rank = NA_integer_,
        residual_df = NA_integer_,
        overlap_hvarpart = NULL,
        total_adjusted_r_squared = NA_real_
      )

    return(res)
  }

  data_time <-
    scale_temporal_age(
      data_source = data_dataset,
      age_col = age_col,
      output_col = "time"
    )

  vec_human <-
    c(predictor_vars[["demography"]], predictor_vars[["land_use"]])

  # Both proxies form the human group of the canonical design check, so
  #   rank and residual df count every predictor of the overlap model.
  design <-
    diagnose_temporal_hvarpart_design(
      data_source = data_time,
      response_vars = response_vars,
      predictor_vars = list(
        human = vec_human,
        climate = predictor_vars[["climate"]],
        time = "time"
      ),
      age_col = age_col,
      min_unique_ages = min_unique_ages,
      min_residual_df = min_residual_df
    )

  vec_active_human <-
    design[["predictor_vars"]][["human"]]

  vec_demography <-
    intersect(predictor_vars[["demography"]], vec_active_human)

  vec_land_use <-
    intersect(predictor_vars[["land_use"]], vec_active_human)

  status <-
    dplyr::case_when(
      design[["status"]] == "no_response_variation" ~ design[["status"]],
      length(vec_demography) == 0L || length(vec_land_use) == 0L ~
        "missing_predictor_group",
      design[["status"]] == "estimable" ~ "estimated",
      .default = design[["status"]]
    )

  if (
    status != "estimated"
  ) {
    res <-
      list(
        status = status,
        n_samples = design[["n_rows"]],
        n_unique_ages = design[["n_unique_ages"]],
        design_rank = as.integer(design[["design_rank"]]),
        residual_df = as.integer(design[["residual_df"]]),
        overlap_hvarpart = NULL,
        total_adjusted_r_squared = NA_real_
      )

    return(res)
  }

  fit_overlap <-
    fit_human_overlap_hvarpart(
      data_source = design[["data"]],
      response_vars = design[["response_vars"]],
      predictor_vars = list(
        demography = vec_demography,
        land_use = vec_land_use,
        climate = design[["predictor_vars"]][["climate"]],
        time = design[["predictor_vars"]][["time"]]
      ),
      time_series = TRUE
    )

  res <-
    list(
      status = status,
      n_samples = design[["n_rows"]],
      n_unique_ages = design[["n_unique_ages"]],
      design_rank = as.integer(design[["design_rank"]]),
      residual_df = as.integer(design[["residual_df"]]),
      overlap_hvarpart = fit_overlap[["overlap_hvarpart"]],
      total_adjusted_r_squared = fit_overlap[["total_adjusted_r_squared"]]
    )

  return(res)
}
