#' @title Build the colours of the human-proxy agreement classes
#' @description
#' Return one colour per agreement class, from no human proxy giving a
#' record a larger human than climate share to every proxy doing so.
#' @param n_proxies
#' Positive whole number, the number of human proxies compared.
#' @return
#' A named character vector of `n_proxies + 1` colours, named
#' `"0 of <n>"` to `"<n> of <n>"`. The first class takes the climate colour
#' (`palette_predictors[["climate"]]`) and the last the human colour
#' (`palette_predictors[["human"]]`).
#' @details
#' The classes between the two ends are interpolated in CIE Lab space, so
#' lightness rises steadily from the dark teal to the light gold.
#' @examples
#' \dontrun{
#' build_human_proxy_agreement_colours(n_proxies = 3L)
#' }
build_human_proxy_agreement_colours <- function(n_proxies) {
  assertthat::assert_that(
    is.numeric(n_proxies),
    length(n_proxies) == 1L,
    isTRUE(is.finite(n_proxies)),
    isTRUE(n_proxies >= 1),
    isTRUE(n_proxies == round(n_proxies)),
    msg = "'n_proxies' must be one positive whole number."
  )

  n_proxies_int <-
    base::as.integer(n_proxies)

  vec_class_levels <-
    stringr::str_c(
      base::seq.int(
        from = 0L,
        to = n_proxies_int
      ),
      " of ",
      n_proxies_int
    )

  vec_interior_steps <-
    base::seq(
      from = 0,
      to = 1,
      length.out = n_proxies_int + 1L
    )[
      -c(1L, n_proxies_int + 1L)
    ]

  vec_interior_colours <-
    if (
      length(vec_interior_steps) > 0L
    ) {
      scales::seq_gradient_pal(
        low = palette_predictors[["climate"]],
        high = palette_predictors[["human"]],
        space = "Lab"
      )(vec_interior_steps)
    } else {
      character()
    }

  res <-
    c(
      palette_predictors[["climate"]],
      vec_interior_colours,
      palette_predictors[["human"]]
    ) |>
    base::unname() |>
    rlang::set_names(vec_class_levels)

  return(res)
}
