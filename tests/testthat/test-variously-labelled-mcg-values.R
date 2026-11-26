df <- tibble::tibble(
  q1n1 = c(1, 2, 3, 4) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n2 = c(1, 2, 3, 4) |> haven::labelled(c(ch1b=1, ch2b=2, ch3 = 3, ch4=4)),
  age  = c(2, 1, 1, 1) |> haven::labelled(c("18-39" = 1, "40+" = 2), label = "age"),
)

dfq <- tibble::tribble(
  ~Title,                               ~Type, ~RowVar,
  "mcg with variously labelled values", "mcg", "q1n1 q1n2",
)
mapping_file = list(Questions = dfq, Macro = list(ColVar = "age"))
warning_subtext <-
  "The following values have multiple value labels. Only the first ones are used:
1: ch1  &  ch1b
2: ch2  &  ch2b"
testthat::expect_warning(
  m <- Tabula$new(
    df,
    mapping_file,
  ),
  warning_subtext
)
test_that("mcg table with variously labelled values is reproduced and emits a warning", {
  testthat::expect_snapshot(m)
})
m$opts$da$error_out <- "safe"
testthat::expect_no_warning(m$calc_crosstabs())
testthat::expect_true(
  m$qrows[[1]]$log$warn |>
    stringr::str_detect(warning_subtext)
)
