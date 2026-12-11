
# see sw_meteo_obtain
vars_mm <- c(
  "metadata",
  "rawdata",
  "weatherDF",
  "vals_missing",
  "desc_rsds",
  "use_cloudCoverMonthly",
  "use_windSpeedMonthly",
  "use_humidityMonthly",
  "use_shortWaveRadMonthly",
  "dailyInputFlags"
)

expect_obtained_meteo <- function(x) {
  expect_false(inherits(!!x, "try-error"))

  expect_named(!!x, expected = vars_mm, ignore.order = TRUE)

  wd <- dbW_dataframe_to_weatherData(x[["weatherDF"]])
  expect_true(dbW_check_weatherData(wd))
  expect_identical(nrow(x[["weatherDF"]]), nrow(x[["vals_missing"]]))
}


test_that("Weather data extraction from Daymet", {
  skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("daymetr")

  #--- Daymet weather for "Mccracken Mesa" location
  mm_xy <- c(longitude = -109.3378, latitude = 37.44671)

  dm_raw <- suppressMessages(
    try(
      sw_download_DayMet(
        longitude = mm_xy[["longitude"]],
        latitude = mm_xy[["latitude"]],
        years = 2015:2023
      ),
      silent = TRUE
    )
  )

  # Skip if the remote service is unavailable or returns no records
  skip_if(
    inherits(dm_raw, "try-error") ||
      length(dm_raw[["data"]][["tmax..deg.c."]]) == 0L,
    "Daymet download failed or returned no data"
  )

  mm_dm <- suppressMessages(
    try(
      rSOILWAT2::sw_meteo_obtain_DayMet(
        x = mm_xy,
        start_year = 2015,
        end_year = 2023,
        rawdata = dm_raw
      ),
      silent = TRUE
    )
  )

  expect_obtained_meteo(mm_dm)
})


test_that("Weather data extraction from SCAN", {
  skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("soilDB")

  #--- SCAN station "Mccracken Mesa"
  scan_raw <- suppressMessages(
    try(
      sw_download_SCAN(
        nrcs_site_code = 2140, # SCAN station code
        years = 2015:2023
      ),
      silent = TRUE
    )
  )

  # Skip if the remote service is unavailable or returns no records
  skip_if(
    inherits(scan_raw, "try-error") || NROW(scan_raw[["TMAX"]]) == 0L,
    "SCAN download failed or returned no data"
  )

  mm_scan <- suppressMessages(
    try(
      rSOILWAT2::sw_meteo_obtain_SCAN(
        x = 2140,
        start_year = 2015,
        end_year = 2023,
        rawdata = scan_raw
      ),
      silent = TRUE
    )
  )

  expect_obtained_meteo(mm_scan)
})
