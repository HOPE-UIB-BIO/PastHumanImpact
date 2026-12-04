#' @title Resolve the sampler initialisation of temporal models
#' @description
#' Make sure a temporal-model configuration carries an `init` column, the
#' rule for the starting values of the MCMC chains. Configurations saved
#' before the column existed receive the fallback value, which is what their
#' models were fitted with.
#' @param data_config
#' Data frame with a `model_id` column.
#' @param default_init
#' Character scalar used where `init` is missing: `"random"` (brms random
#' starting values) or `"zero"` (all unconstrained parameters start at zero).
#' @return
#' `data_config` with a character `init` column whose values are `"random"`
#' or `"zero"`. Existing non-missing values are kept.
#' @details
#' Configurations read from CSV files may store `init` as an empty value;
#' those are replaced by `default_init` as well.
#' @examples
#' \dontrun{
#' data_config_init <- resolve_temporal_model_init(data_config = data_config)
#' }
resolve_temporal_model_init <- function(
  data_config,
  default_init = "random"
) {
  vec_allowed_init <-
    c("random", "zero")

  assertthat::assert_that(
    is.data.frame(data_config),
    "model_id" %in% names(data_config),
    msg = "`data_config` must be a data frame with a `model_id` column."
  )

  assertthat::assert_that(
    is.character(default_init),
    length(default_init) == 1L,
    default_init %in% vec_allowed_init,
    msg = "`default_init` must be \"random\" or \"zero\"."
  )

  vec_init_saved <-
    if (
      "init" %in% names(data_config)
    ) {
      as.character(data_config[["init"]])
    } else {
      rep(NA_character_, times = nrow(data_config))
    }

  vec_init <-
    dplyr::if_else(
      is.na(vec_init_saved) | !nzchar(vec_init_saved),
      default_init,
      vec_init_saved
    )

  if (
    !all(vec_init %in% vec_allowed_init)
  ) {
    cli::cli_abort(
      c(
        "Temporal-model `init` values must be \"random\" or \"zero\".",
        "x" = "Found: {.val {setdiff(unique(vec_init), vec_allowed_init)}}"
      )
    )
  }

  res_config <-
    data_config |>
    dplyr::mutate(init = vec_init)

  return(res_config)
}
