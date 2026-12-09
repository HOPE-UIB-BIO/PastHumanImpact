#' @title Classify whether sensitivity rows are reported
#' @description
#' Add a flag and a reason to the rows of a sensitivity table, so rows that
#' are computed but must not be read as results are marked, not dropped.
#' @param data_rows
#' Data frame with the `key_columns`, and without `is_reported` or
#' `not_reported_reason`.
#' @param data_rules
#' Data frame with the `key_columns` and `not_reported_reason`, one row per
#' rule. A missing (`NA`) key matches every value of that column.
#' @param key_columns
#' Character vector of columns the rules are matched on. Default
#' `c("analysis", "design_variant", "human_proxy")`.
#' @return
#' `data_rows` with `is_reported` (logical, `FALSE` when a rule matches) and
#' `not_reported_reason` (character, `NA` when reported).
#' @details
#' A row takes the reason of the first rule that matches it. A missing key
#' in `data_rows` never matches a rule value.
#' @examples
#' \dontrun{
#' classify_human_proxy_reporting_status(
#'   data_rows = data_changes,
#'   data_rules = data_rules
#' )
#' }
classify_human_proxy_reporting_status <- function(
  data_rows,
  data_rules,
  key_columns = c("analysis", "design_variant", "human_proxy")
) {
  assertthat::assert_that(
    is.character(key_columns),
    length(key_columns) > 0L,
    is.data.frame(data_rows),
    all(key_columns %in% names(data_rows)),
    !any(c("is_reported", "not_reported_reason") %in% names(data_rows)),
    is.data.frame(data_rules),
    all(c(key_columns, "not_reported_reason") %in% names(data_rules)),
    msg = "Reporting-status inputs do not satisfy the contract."
  )

  list_matches <-
    purrr::map(
      .x = seq_len(nrow(data_rules)),
      .f = ~ purrr::map(
        .x = key_columns,
        .f = function(col) {
          vec_rule <-
            data_rules[[col]][.x]

          vec_match <-
            is.na(vec_rule) |
            dplyr::coalesce(data_rows[[col]] == vec_rule, FALSE)

          return(vec_match)
        }
      ) |>
        purrr::reduce(.f = `&`)
    )

  vec_reason <-
    purrr::map2(
      .x = list_matches,
      .y = data_rules[["not_reported_reason"]],
      .f = ~ dplyr::if_else(.x, .y, NA_character_)
    ) |>
    purrr::reduce(
      .f = dplyr::coalesce,
      .init = rep(NA_character_, nrow(data_rows))
    )

  res <-
    data_rows |>
    dplyr::mutate(
      is_reported = is.na(vec_reason),
      not_reported_reason = vec_reason
    )

  return(res)
}
