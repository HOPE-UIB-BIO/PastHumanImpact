# Test helper: the "profile:climate zone" keys of one group set in the
#   native window, sorted by profile and climate zone.
select_group_set_keys_fixture <- function(
  data_status,
  data_common_groups,
  group_set
) {
  res <-
    filter_human_proxy_group_set(
      data_status = data_status,
      data_common_groups = data_common_groups,
      group_set = group_set
    ) |>
    dplyr::filter(.data[["age_window"]] == "native") |>
    dplyr::arrange(.data[["profile_id"]], .data[["climatezone"]]) |>
    dplyr::mutate(
      key = stringr::str_c(.data[["profile_id"]], ":", .data[["climatezone"]])
    ) |>
    dplyr::pull("key")

  return(res)
}
