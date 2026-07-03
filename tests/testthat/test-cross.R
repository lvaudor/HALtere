#' data=extract_publications("BIOEENVIS", nmax=+Inf)
#'
#' cross_by_group(data_ref_authors %>% dplyr::filter(id_ref==1))
test_that ("cross_by_group works",{
  data_ref_authors=HALtere:::tidy_ref_authors("Lise Vaudor", "../../inst/data_HALtere")
  expect_true("tbl_df" %in% class(data_ref_authors))
})
test_that("cross works", {
  result=HALtere::cross("Lise Vaudor","../../inst/data_HALtere", type="people")
  expect_true("tbl_df" %in% class(result))
})
