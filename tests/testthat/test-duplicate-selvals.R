df <- tibble::tibble(
  q0   = c(1, 1, 1, 2, 1) |> haven::labelled(c("selval1" = 1, "selval2" = 2)),
  q1_1 = c(1, 2, 3, 4, 5) |> haven::labelled(label = "q1 scale var 1"),
  age  = c(2, 1, 3, 3, 2) |> haven::labelled(c("18-39" = 1, "40-59" = 2, "60+" = 3), label = "age"),
)

dfq <- tibble::tribble(
  ~Title,                          ~Type, ~RowVar, ~SelVar, ~SelVal,
  "cat with duplicated `SelVal`s", "cat", "q1_1",  "q0",    "1 1:Other_title",
)
mapping_file = list(Questions = dfq, Macro = list(ColVar = "age"))

m <- Tabula$new(
  df,
  mapping_file,
  verbose = TRUE,
)
testthat::expect_equal(
  m$get_crosstabs_data()$tab_table$TabName,
  c("CAT#_row_2_1@1", "CAT#_row_2_1@2")
)
