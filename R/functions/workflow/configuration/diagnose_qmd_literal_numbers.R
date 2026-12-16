#' @title Find hand-typed numbers in the prose of a Quarto document
#' @description
#' Report every token in the prose of a `.qmd` file that contains a digit
#' after code, inline R expressions, and markup have been removed. The
#' result shows numbers that were typed by hand instead of computed inline.
#' @param path_qmd
#' Character scalar path to an existing `.qmd` file.
#' @param allowed_patterns
#' Character vector of regular expressions for literal text that may stay
#' in the prose, for example proxy names or ISO dates. Matches are removed
#' before digits are searched. Default: no allowed patterns.
#' @return
#' A tibble with one row per digit-bearing token and the columns `line`
#' (integer line number in the file), `token` (character, the
#' whitespace-delimited token that contains a digit), and `text`
#' (character, the full source line). Zero rows when the prose holds no
#' hand-typed number.
#' @details
#' Removed before the search, in this order: the YAML front matter at the
#' top of the file; fenced blocks (lines between two lines that start with
#' three backticks, including R chunks); ordered-list markers at the start
#' of a line (`1.` or `1)`); HTML comments on one line;
#' inline R expressions (a backtick, `r`, a space, and the code up to the
#' closing backtick); other inline code spans; Quarto shortcodes; link
#' targets in parentheses after `]`; cross-reference labels and
#' references (`{#fig-x}`, `@fig-x`); LaTeX commands starting with a
#' backslash; then every match of `allowed_patterns`. Line numbers refer
#' to the original file. Each line is read on its own, so an inline R
#' expression or an HTML comment that wraps across lines, and a fence
#' written with tildes, are not removed and can report false or missed
#' tokens.
#' @examples
#' \dontrun{
#' diagnose_qmd_literal_numbers(
#'   path_qmd = "Manuscript/memo.qmd",
#'   allowed_patterns = c("KK10", "HYDE 3\\.5")
#' )
#' }
diagnose_qmd_literal_numbers <- function(
  path_qmd,
  allowed_patterns = character()
) {
  assertthat::assert_that(
    is.character(path_qmd),
    length(path_qmd) == 1L,
    !is.na(path_qmd),
    msg = "`path_qmd` must be one non-missing character path."
  )

  assertthat::assert_that(
    file.exists(path_qmd),
    msg = "`path_qmd` must point to an existing file."
  )

  assertthat::assert_that(
    is.character(allowed_patterns),
    !anyNA(allowed_patterns),
    msg = "`allowed_patterns` must be a character vector without NA."
  )

  vec_lines <-
    readr::read_lines(path_qmd)

  vec_line_index <-
    seq_along(vec_lines)

  vec_yaml_end <-
    which(vec_lines == "---")

  flag_yaml <-
    if (
      length(vec_yaml_end) >= 2L && vec_yaml_end[1] == 1L
    ) {
      vec_line_index <= vec_yaml_end[2]
    } else {
      rep(FALSE, length(vec_lines))
    }

  flag_fence_line <-
    stringr::str_detect(vec_lines, "^\\s*```")

  flag_in_fence <-
    (cumsum(flag_fence_line) %% 2L == 1L) | flag_fence_line

  vec_prose <-
    dplyr::if_else(
      flag_yaml | flag_in_fence,
      "",
      vec_lines
    )

  vec_markup_patterns <-
    c(
      "^\\s*[0-9]+[.)]\\s",
      "<!--.*?-->",
      "`r [^`]*`",
      "`[^`]*`",
      "\\{\\{<.*?>\\}\\}",
      "\\]\\([^)]*\\)",
      "\\{#[^}]*\\}",
      "@[A-Za-z]+-[A-Za-z0-9_-]+",
      "\\\\[A-Za-z]+"
    )

  vec_prose_clean <-
    c(vec_markup_patterns, allowed_patterns) |>
    purrr::reduce(
      .f = ~ stringr::str_remove_all(.x, .y),
      .init = vec_prose
    )

  res <-
    tibble::tibble(
      line = vec_line_index,
      token = stringr::str_extract_all(
        vec_prose_clean,
        "\\S*[0-9]\\S*"
      ),
      text = vec_lines
    ) |>
    tidyr::unnest_longer(
      col = "token",
      keep_empty = FALSE
    ) |>
    dplyr::mutate(
      token = as.character(.data[["token"]])
    ) |>
    dplyr::select("line", "token", "text")

  return(res)
}
