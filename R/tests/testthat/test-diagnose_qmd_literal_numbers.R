path_fixture <-
  base::tempfile(fileext = ".qmd")

base::writeLines(
  text = c(
    "---",
    "title: \"Memo 2026\"",
    "date: 2026-12-11",
    "---",
    "",
    "```{r}",
    "#| label: setup",
    "n_records <- 580",
    "```",
    "",
    "The cohort has `r n_records` records.",
    "The memo lists 42 records by hand.",
    "Use `table_2.csv` and KK10 values.",
    "See [the issue](https://github.com/x/y/issues/351) and @fig-outcome.",
    "<!-- note 12 -->",
    "{{< include part_3.qmd >}}",
    "\\newpage",
    "HYDE 3.5 land use on 2026-11-16.",
    "2. Keep 7 proxies.",
    "  10) Nested item."
  ),
  con = path_fixture
)

testthat::test_that("diagnose_qmd_literal_numbers() finds prose numbers", {
  res <-
    diagnose_qmd_literal_numbers(path_qmd = path_fixture)

  testthat::expect_equal(
    dplyr::pull(res, line),
    c(12L, 13L, 18L, 18L, 19L)
  )

  testthat::expect_equal(
    dplyr::pull(res, token),
    c("42", "KK10", "3.5", "2026-11-16.", "7")
  )

  testthat::expect_equal(
    dplyr::pull(res, text)[1],
    "The memo lists 42 records by hand."
  )
})

testthat::test_that("diagnose_qmd_literal_numbers() drops allowed text", {
  res <-
    diagnose_qmd_literal_numbers(
      path_qmd = path_fixture,
      allowed_patterns = c(
        "KK10",
        "HYDE 3\\.5",
        "[0-9]{4}-[0-9]{2}-[0-9]{2}"
      )
    )

  testthat::expect_equal(
    dplyr::pull(res, token),
    c("42", "7")
  )

  testthat::expect_equal(
    dplyr::pull(res, line),
    c(12L, 19L)
  )
})

testthat::test_that("diagnose_qmd_literal_numbers() returns a tibble", {
  res <-
    diagnose_qmd_literal_numbers(path_qmd = path_fixture)

  testthat::expect_s3_class(res, "tbl_df")

  testthat::expect_named(res, c("line", "token", "text"))

  testthat::expect_type(dplyr::pull(res, line), "integer")

  testthat::expect_type(dplyr::pull(res, token), "character")
})

testthat::test_that("diagnose_qmd_literal_numbers() handles clean prose", {
  path_clean <-
    base::tempfile(fileext = ".qmd")

  base::writeLines(
    text = c(
      "---",
      "title: \"Memo 7\"",
      "---",
      "Climate leads in `r n_units` units.",
      "```{r}",
      "x <- 1",
      "```"
    ),
    con = path_clean
  )

  res <-
    diagnose_qmd_literal_numbers(path_qmd = path_clean)

  testthat::expect_equal(base::nrow(res), 0L)

  testthat::expect_named(res, c("line", "token", "text"))
})

testthat::test_that("diagnose_qmd_literal_numbers() validates input", {
  testthat::expect_error(
    diagnose_qmd_literal_numbers(path_qmd = 1),
    "one non-missing character path"
  )

  testthat::expect_error(
    diagnose_qmd_literal_numbers(
      path_qmd = base::tempfile(fileext = ".qmd")
    ),
    "existing file"
  )

  testthat::expect_error(
    diagnose_qmd_literal_numbers(
      path_qmd = path_fixture,
      allowed_patterns = NA_character_
    ),
    "without NA"
  )

  testthat::expect_error(
    diagnose_qmd_literal_numbers(
      path_qmd = path_fixture,
      allowed_patterns = 1
    ),
    "without NA"
  )
})
