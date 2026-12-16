#----------------------------------------------------------#
#
#                     GlobalHumanImpact
#
#     H2 PAP interrelationships per group, per human proxy
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Draws, for every main human proxy (SPD, KK10 land use, HYDE 3.5 land use)
#   over its native window, the H2 figure of the manuscript: one panel per
#   H2 group (one region within one continental group) with the dbRDA
#   trajectory of the PAP interrelationships through time, the arrows of the
#   human proxy and of the climate predictors of that group, and the
#   zero-truncated human-minus-climate balance of the group. Reads the
#   public target data_h2_proxy_fits of the store analyses_h2/human_proxies
#   and the processed metadata. The dbRDA uses the climate predictors
#   selected for each group and its human proxy, the predictors of its H2
#   model. Checks every drawn group balance against the exported group
#   balances of the H2 balance figure.

#----------------------------------------------------------#
# 0. Setup -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

source(
  here::here(
    "R/analyses/01_data_preparation/01_metadata/02_metadata.R"
  )
)

runner_h2_proxies <-
  "R/analyses/04_h2_multidimensional_shifts/human_proxies/00_run.R"

store_h2_proxies <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h2/human_proxies"
  )

path_figures <-
  here::here("Outputs", "Figures", "H2", "Proxies")

path_tables <-
  here::here("Outputs", "Tables", "H2", "Proxies")

vec_proxies <-
  c("spd", "kk10", "hyde_3_5_land_use")


#----------------------------------------------------------#
# 1. Load inputs -----
#----------------------------------------------------------#

data_fits <-
  load_target_store_value(
    store = store_h2_proxies,
    target_name = "data_h2_proxy_fits",
    runner = runner_h2_proxies
  ) |>
  dplyr::filter(
    .data[["human_proxy"]] %in% vec_proxies,
    .data[["age_window"]] == "native",
    !purrr::map_lgl(.data[["varhp"]], is.null),
    !purrr::map_lgl(.data[["m2"]], is.null)
  )

data_group_balances_exported <-
  readr::read_csv(
    file = file.path(path_tables, "h2_human_proxies__group_balances.csv"),
    show_col_types = FALSE,
    progress = FALSE
  ) |>
  dplyr::filter(
    .data[["age_window"]] == "native",
    .data[["group_set"]] == "all_estimable_groups"
  )


#----------------------------------------------------------#
# 2. Build and save one figure per proxy -----
#----------------------------------------------------------#

# The grid of the figure: continental groups by the eleven regions, filled
#    row by row, as in the manuscript figure.
data_grid <-
  tidyr::expand_grid(
    region = vec_regions,
    climatezone = data_climate_zones[["climatezone_label"]]
  ) |>
  dplyr::mutate(position = dplyr::row_number())

list_checks <-
  vec_proxies |>
  rlang::set_names() |>
  purrr::map(
    .f = ~ {
      proxy_i <- .x

      # The dbRDA of a group uses the predictors of its H2 model: the
      #    climate predictors selected for that group and the human proxy.
      data_output <-
        data_fits |>
        dplyr::filter(.data[["human_proxy"]] == proxy_i) |>
        dplyr::mutate(
          data_response_dist = .data[["m2"]],
          data_merge = purrr::pmap(
            .l = list(
              .data[["data_merge"]],
              .data[["climate_predictors"]],
              .data[["human_predictor"]]
            ),
            .f = ~ dplyr::select(
              ..1,
              dplyr::all_of(c("age", ..2, ..3))
            )
          )
        )

      vec_human_predictor <-
        unique(dplyr::pull(data_output, "human_predictor"))

      assertthat::assert_that(
        length(vec_human_predictor) == 1L,
        nrow(data_output) > 0L,
        msg = "Each proxy needs fitted groups with one human predictor."
      )

      data_importance <-
        compute_hvarpart_importance(
          data_source = data_output |>
            dplyr::mutate(analysis = proxy_i) |>
            dplyr::select(
              dplyr::all_of(c("analysis", "region", "climatezone", "varhp"))
            ),
          id_cols = c("analysis", "region", "climatezone")
        )

      summary_zero_truncated <-
        summarise_hvarpart_importance(
          data_importance = data_importance,
          group_vars = c("analysis", "region", "climatezone"),
          profile = "zero_truncated"
        ) |>
        dplyr::mutate(
          region = factor(.data[["region"]], levels = vec_regions)
        ) |>
        prepare_climatezone_factor()

      summary_signed <-
        summarise_hvarpart_importance(
          data_importance = data_importance,
          group_vars = c("analysis", "region", "climatezone"),
          profile = "signed"
        ) |>
        dplyr::mutate(
          region = factor(.data[["region"]], levels = vec_regions)
        ) |>
        prepare_climatezone_factor()

      # Panels of groups without a fit are drawn empty.
      vec_empty_positions <-
        data_grid |>
        dplyr::anti_join(
          data_output |>
            dplyr::distinct(.data[["region"]], .data[["climatezone"]]) |>
            prepare_climatezone_factor() |>
            dplyr::mutate(
              climatezone = as.character(.data[["climatezone"]])
            ),
          by = dplyr::join_by("region", "climatezone")
        ) |>
        dplyr::pull("position")

      list_plots <-
        build_hvarpart_h2_figure(
          output_h2 = data_output,
          data_meta = data_meta,
          summary_zero_truncated = summary_zero_truncated,
          summary_signed = summary_signed,
          human_predictor = vec_human_predictor,
          empty_positions = vec_empty_positions
        )

      purrr::walk(
        .x = c("png", "pdf"),
        .f = ~ ggplot2::ggsave(
          filename = file.path(
            path_figures,
            stringr::str_c(
              "h2_human_proxies__interrelationships__", proxy_i,
              "__native.", .x
            )
          ),
          plot = list_plots[["main_plot"]],
          width = image_width_vec[["3col"]] * 0.9,
          height = 200,
          units = image_units,
          bg = "white"
        )
      )

      # The balance drawn in each panel must equal the exported balance of
      #    its group in the H2 balance figure, up to the rounding of the
      #    stored contributions.
      res_check <-
        compute_hvarpart_importance_balance(
          data_summary = summary_zero_truncated,
          group_vars = c("analysis", "region", "climatezone")
        ) |>
        dplyr::select(
          dplyr::all_of(c("region", "climatezone")),
          balance = "importance_balance"
        ) |>
        dplyr::mutate(
          region = as.character(.data[["region"]]),
          climatezone = as.character(.data[["climatezone"]])
        ) |>
        dplyr::full_join(
          data_group_balances_exported |>
            dplyr::filter(.data[["human_proxy"]] == proxy_i) |>
            prepare_climatezone_factor() |>
            dplyr::mutate(
              climatezone = as.character(.data[["climatezone"]])
            ) |>
            dplyr::select(
              region = "continental_group",
              "climatezone",
              balance_exported = "balance"
            ),
          by = dplyr::join_by("region", "climatezone")
        )

      res_check
    }
  )


#----------------------------------------------------------#
# 3. Check the drawn balances -----
#----------------------------------------------------------#

data_check <-
  dplyr::bind_rows(list_checks, .id = "human_proxy") |>
  dplyr::mutate(
    is_same = dplyr::coalesce(
      abs(.data[["balance"]] - .data[["balance_exported"]]) <= 1e-3,
      FALSE
    )
  )

n_checked <-
  nrow(data_check)

n_differing <-
  sum(!dplyr::pull(data_check, "is_same"))

if (
  n_differing > 0L
) {
  cli::cli_abort(
    c(
      "The H2 group panels do not match the exported group balances.",
      "i" = "Groups differing or missing: {n_differing} of {n_checked}."
    )
  )
}

cli::cli_inform(
  c(
    "v" = "All {n_checked} drawn group balances match the exported table."
  )
)
