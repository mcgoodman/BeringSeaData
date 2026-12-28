
test_that("GAP API wrappers work and return warnings for empty results", {

  skip_if_gap_down()

  expect_equal(get_species_codes("Gadus chalcogrammus"), c("Gadus chalcogrammus" = 21740L))

  hauls <- get_hauldata(survey = "SEBS", years = 2023L)
  expect_equal(nrow(hauls), 376L)
  
  expect_warning(empty <- get_catch(-1L), "may not be available on the AFSC GAP API")
  expect_equal(nrow(empty), 0L)

})
