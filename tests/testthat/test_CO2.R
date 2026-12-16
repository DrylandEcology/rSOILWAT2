test_that("lookup_annual_CO2a() respects the order of names", {
  ref <- rSOILWAT2::sw2_tr_CO2a
  id <- ref[, "Year"] == 2000

  for (x in list(
    c("CMIP6_historical", "CMIP5_RCP45"),
    "CMIP6_historical|CMIP5_RCP45"
  )) {
    res <- expect_no_warning(lookup_annual_CO2a(2000, 2000, name_co2 = x))
    expect_identical(res[[1L, "CO2ppm"]], ref[id, "CMIP6_historical"])
  }

  res <- lookup_annual_CO2a(
    start = 2000,
    end = 2000,
    name_co2 = c("CMIP5_RCP45", "CMIP6_historical")
  )
  expect_identical(res[[1L, "CO2ppm"]], ref[id, "CMIP5_RCP45"])
})


test_that("lookup_annual_CO2a() warns about multiple matches", {
  expect_warning(
    lookup_annual_CO2a(2000, 2000, name_co2 = "historical"),
    "matches multiple columns"
  )
})
