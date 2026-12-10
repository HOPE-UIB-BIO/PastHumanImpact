#' @title Count the human proxies that make each record human-dominant
#' @description
#' Combine the record-level zero-truncated human-climate balances of several
#' single-proxy spatial H1 runs into one row per record, counting how many of
#' the selected human proxies give the record a positive balance (a larger
#' human than climate share).
#' @param data_record_balances
#' Long data frame with one row per human proxy and record, and columns
#' `human_proxy`, `dataset_id`, `region` (continental group), `climatezone`
#' (region), `long`, `lat`, and `zero_balance` (the record's zero-truncated
#' human share minus climate share, between -1 and 1).
#' @param proxies
#' Character vector of the human proxies to count, without duplicates. Rows
#' of other proxies are ignored. Every proxy must be present in
#' `data_record_balances`.
#' @return
#' A tibble with one row per record, ordered by `dataset_id`, and columns
#' `dataset_id`, `region`, `climatezone`, `long`, `lat`, `n_proxies` (integer,
#' the length of `proxies`), `n_human_dominant` (integer, the number of
#' proxies with `zero_balance > 0`), and `human_dominant_proxies` (the
#' human-dominant proxies in the order of `proxies`, separated by `", "`; an
#' empty string when there are none).
#' @details
#' A balance of exactly zero (equal human and climate shares, or no positive
#' contribution of either) does not count as human-dominant. The function
#' aborts when a record lacks a row for one of the proxies, has more than one
#' row for a proxy, has a balance that is not finite, or has continental
#' group, region, or coordinates that differ between proxies. The caller
#' therefore supplies only records shared by all proxies.
#' @examples
#' \dontrun{
#' aggregate_human_proxy_record_agreement(
#'   data_record_balances = data_balances,
#'   proxies = c("spd", "kk10", "hyde_3_5_land_use")
#' )
#' }
aggregate_human_proxy_record_agreement <- function(
  data_record_balances,
  proxies
) {
  vec_metadata_columns <-
    c("region", "climatezone", "long", "lat")

  vec_required_columns <-
    c("human_proxy", "dataset_id", vec_metadata_columns, "zero_balance")

  assertthat::assert_that(
    is.data.frame(data_record_balances),
    msg = "'data_record_balances' must be a data frame."
  )

  assertthat::assert_that(
    all(vec_required_columns %in% names(data_record_balances)),
    msg = stringr::str_c(
      "'data_record_balances' must contain the columns ",
      stringr::str_c(vec_required_columns, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.character(proxies),
    length(proxies) > 0L,
    !anyNA(proxies),
    !anyDuplicated(proxies),
    msg = "'proxies' must be a non-empty character vector without duplicates."
  )

  vec_absent_proxies <-
    base::setdiff(
      x = proxies,
      y = data_record_balances[["human_proxy"]]
    )

  assertthat::assert_that(
    length(vec_absent_proxies) == 0L,
    msg = stringr::str_c(
      "'proxies' are absent from 'data_record_balances': ",
      stringr::str_c(vec_absent_proxies, collapse = ", "),
      "."
    )
  )

  data_selected <-
    data_record_balances |>
    dplyr::filter(.data[["human_proxy"]] %in% proxies) |>
    dplyr::select(dplyr::all_of(vec_required_columns))

  vec_non_finite_records <-
    data_selected |>
    dplyr::filter(!is.finite(.data[["zero_balance"]])) |>
    dplyr::pull("dataset_id") |>
    unique()

  if (
    length(vec_non_finite_records) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every record balance must be finite.",
        "i" = "Records with a non-finite balance: {vec_non_finite_records}."
      )
    )
  }

  # A record counts only when it has exactly one balance for every proxy;
  #    otherwise the count would not be out of the same number of proxies.
  data_proxy_counts <-
    data_selected |>
    dplyr::count(
      .data[["dataset_id"]],
      .data[["human_proxy"]],
      name = "n_rows"
    ) |>
    dplyr::summarise(
      n_proxies_present = dplyr::n(),
      n_rows_max = max(.data[["n_rows"]]),
      .by = "dataset_id"
    )

  vec_incomplete_records <-
    data_proxy_counts |>
    dplyr::filter(
      .data[["n_proxies_present"]] != length(proxies) |
        .data[["n_rows_max"]] != 1L
    ) |>
    dplyr::pull("dataset_id")

  if (
    length(vec_incomplete_records) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every record needs exactly one balance for each proxy.",
        "i" = "Incomplete or duplicated records: {vec_incomplete_records}."
      )
    )
  }

  data_metadata <-
    data_selected |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(c("dataset_id", vec_metadata_columns)))
    )

  vec_inconsistent_records <-
    data_metadata |>
    dplyr::count(.data[["dataset_id"]], name = "n_versions") |>
    dplyr::filter(.data[["n_versions"]] > 1L) |>
    dplyr::pull("dataset_id")

  if (
    length(vec_inconsistent_records) > 0L
  ) {
    cli::cli_abort(
      c(
        "Group, region, and coordinates of a record must agree by proxy.",
        "i" = "Records with differing values: {vec_inconsistent_records}."
      )
    )
  }

  data_counts <-
    data_selected |>
    dplyr::mutate(
      proxy_order = match(
        x = .data[["human_proxy"]],
        table = proxies
      ),
      is_human_dominant = .data[["zero_balance"]] > 0
    ) |>
    dplyr::arrange(.data[["dataset_id"]], .data[["proxy_order"]]) |>
    dplyr::summarise(
      n_human_dominant = base::as.integer(
        sum(.data[["is_human_dominant"]])
      ),
      human_dominant_proxies = stringr::str_c(
        .data[["human_proxy"]][.data[["is_human_dominant"]]],
        collapse = ", "
      ),
      .by = "dataset_id"
    )

  res <-
    data_metadata |>
    dplyr::left_join(
      data_counts,
      by = dplyr::join_by("dataset_id"),
      relationship = "one-to-one",
      unmatched = "error"
    ) |>
    dplyr::mutate(
      n_proxies = length(proxies),
      .after = "lat"
    ) |>
    dplyr::arrange(.data[["dataset_id"]]) |>
    tibble::as_tibble()

  return(res)
}
