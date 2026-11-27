df <- tibble::tibble(
  q1_1 = c(1, 0, 0, NA) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 1"),
  q1_2 = c(1, 1, 0, NA) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 2"),
  q1_3 = c(1, 0, 1, NA) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 3"),
  q1_4 = c(1, 0, 1, NA) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 4"),
  q1_5 = c(0, 0, 0, NA) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 5"),
  q1_6 = c(0, 0, 0, 0) |> haven::labelled(c(Selected = 1, Unselected = 0), label = "Choice 5"),
  q1n1 = c(1, 2, 3, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n2 = c(2,-2, 4, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n3 = c(3,-2,-2, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n4 = c(4,-2,-2, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n5 = c(0, 2, 3, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  q1n6 = c(0, NA, 3, NA) |> haven::labelled(c(ch1=1, ch2=2, ch3 = 3, ch4=4)),
  age = c(2, 1, 1, NA) |> haven::labelled(c("18-39" = 1, "40+" = 2), label = "age"),
  gew = c(0.5, 1.2, 0.4, NA)
)

dfq <- tibble::tribble(
  ~Title,                              ~Type, ~RowVar,               ~Unguelt,    ~Exclusive, ~RvEmp, ~MdgMissValid, ~MdgMissLab,
  "mcg with invalids",                 "mcg", "q1n1 q1n2 q1n3 q1n4", "3, 4, -2",  NA, NA, NA, NA,
  "mcg with invalids & exclusive",     "mcg", "q1n1 q1n2 q1n3 q1n4", "3, 4, -2",  "1", NA, NA, NA,
  "mcg with NA & exclusive",           "mcg", "q1n1 q1n2 q1n3 q1n6", NA,          "1 2", NA, NA, NA,
  "mdg with invalids",                 "mdg", "q1_1 q1_2",           "q1_3 q1_4", NA, NA, NA, NA,
  "mdg with invalids & exclusive",     "mdg", "q1_1 q1_2",           "q1_3 q1_4", "q1_1", NA, NA, NA,
  "mdg with invalids & RvEmp",         "mdg", "q1_1 q1_2 q1_5",      "q1_3 q1_4", NA, "EXCLUDE", NA, NA,
  "mdg with invalids, RvEmp & MdgMissValid",     "mdg", "q1_1 q1_2 q1_6",           "q1_3 q1_4", NA, "EXCLUDE", "TRUE", "label for no entry cases",
  "mdg with invalids, exclusive & RvEmp", "mdg", "q1_1 q1_2 q1_5", "q1_3 q1_4", "q1_1", "EXCLUDE", NA, NA,
  "mdg with invalids, exclusive, RvEmp & MdgMissValid",     "mdg", "q1_1 q1_2 q1_6",           "q1_3 q1_4", "q1_1", "EXCLUDE", "TRUE", "label for no entry cases",
  "mcg with non-labelled non-exclusively occurring value",     "mcg", "q1n5 q1n2 q1n3 q1n4", NA,  "0 1", NA, NA, NA,
  "mcg with 1 non-labelled non-exclusively occurring and 1 labelled non-occurring value",     "mcg", "q1n5 q1n2 q1n3 q1n4", NA,  "0", NA, NA, NA,
)
mapping_file = list(Questions = dfq, Macro = list(ColVar = "age"))
m_rm_invalids <- Tabula$new(
  df,
  mapping_file,
)
test_that("mcg tables with invalids & Exclusive are reproduced", {
  testthat::expect_snapshot(m_rm_invalids)
})


# Throw error if RowVar & Unguelt have common mdg variables:
dfq <- tibble::tribble(
  ~Title,                              ~Type, ~RowVar,               ~Unguelt,    ~Exclusive,
  "mdg with invalids",                 "mdg", "q1_1 q1_2 q1_3",      "q1_3 q1_4", NA,
)
mapping_file = list(Questions = dfq)
error_string <- "These variables occur in RowVar & Unguelt:
q1_3
Please make sure that they are only specified once!"
testthat::expect_error(
  m_rm_invalids <- Tabula$new(
    df,
    mapping_file,
  ),
  error_string
)


# global filter:
m_filter <- m_rm_invalids$clone(deep = TRUE)
# here we can't use SPSS syntax because this is transformed to R syntax in Tabula$new():
m_filter$opts$ct$l_macro_scenario$Filter <- "age == 1 & !age == 0"
m_filter$calc_crosstabs(2)
test_that("a table is reproduced with a global filter", {
  testthat::expect_snapshot(m_filter$qrows$`2`$qtabs)
})

