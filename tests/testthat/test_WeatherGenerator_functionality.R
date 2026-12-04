
#---INPUTS
dir_test_data <- file.path("..", "test_data")
temp <- list.files(dir_test_data, pattern = "Ex")
temp <- sapply(strsplit(temp, "_", fixed = TRUE), function(x) x[[1]])
tests <- unique(temp)
test_that("Test data availability", {
  expect_gt(length(tests), 0)
})



#---TESTS
test_that("Weather generator: estimate input parameters", {

  weatherGenerator_dataColumns <- c("DOY", "Tmax_C", "Tmin_C", "PPT_cm")

  for (k in seq_along(tests)) {
    test_dat <- readRDS(
      file.path(dir_test_data, paste0(tests[k], "_weather.rds"))
    )

    test_df <- data.frame(dbW_weatherData_to_dataframe(test_dat, valNA = NULL))

    if (anyNA(test_df[, weatherGenerator_dataColumns(), drop = FALSE])) {
      # We have NAs that propagate
      # --> warnings: "Insufficient weather data to estimate values [...]"
      res <- suppressWarnings(
        dbW_estimate_WGen_coefs(test_df, propagate_NAs = TRUE)
      )
      expect_true(all(is.na(res[["mkv_woy"]][, -1])))
      expect_true(all(is.na(res[["mkv_doy"]][, -1])))

      # We have NAs that we impute
      # --> messages: "Impute missing [...]"
      res <- suppressMessages(
        dbW_estimate_WGen_coefs(
          test_df,
          propagate_NAs = FALSE,
          imputation_type = "mean"
        )
      )

    } else {
      res <- dbW_estimate_WGen_coefs(test_df)
    }

    # Check that generated weather generator inputs pass requirements
    # no NAs:
    expect_false(anyNA(res[["mkv_doy"]]))
    expect_false(anyNA(res[["mkv_woy"]]))

    # validity tests ok
    sw_in <- rSOILWAT2::sw_exampleData
    expect_equal(
      swMarkov_Prob(sw_in) <- res[["mkv_doy"]],
      res[["mkv_doy"]]
    )
    expect_equal(
      swMarkov_Conv(sw_in) <- res[["mkv_woy"]],
      res[["mkv_woy"]]
    )
  }


  # Check temperature correction factor settings
  varcf_wet <- c("CF_Tmax_wet", "CF_Tmin_wet")
  varcf_dry <- c("CF_Tmax_dry", "CF_Tmin_dry")

  res <- dbW_estimate_WGen_coefs(test_df, type_cftemp = "all")
  expect_equal(
    unname(colSums(res[["mkv_woy"]][, c(varcf_wet, varcf_dry)] == 0)),
    c(0, 0, 0, 0)
  )

  res <- dbW_estimate_WGen_coefs(test_df, type_cftemp = "dry")
  expect_equal(
    unname(colSums(res[["mkv_woy"]][, c(varcf_wet, varcf_dry)] == 0)),
    c(53, 53, 0, 0)
  )

  res <- dbW_estimate_WGen_coefs(test_df, type_cftemp = "wet")
  expect_equal(
    unname(colSums(res[["mkv_woy"]][, c(varcf_wet, varcf_dry)] == 0)),
    c(0, 0, 53, 53)
  )

  res <- dbW_estimate_WGen_coefs(test_df, type_cftemp = "none")
  expect_equal(
    unname(colSums(res[["mkv_woy"]][, c(varcf_wet, varcf_dry)] == 0)),
    c(53, 53, 53, 53)
  )
})


test_that("Weather generator: generate and impute weather", {
  digits <- 9L

  for (k in seq_along(tests)) {
    test_dat <- readRDS(
      file.path(dir_test_data, paste0(tests[k], "_weather.rds"))
    )
    years <- get_years_from_weatherData(test_dat)
    n <- length(test_dat)

    test_dat1_df <- dbW_weatherData_to_dataframe(test_dat)

    wout <- list()

    # Case 1: generate weather for dataset and impute missing wgen parameters
    wout[[1L]] <- suppressMessages(
      dbW_generateWeather(
        test_dat,
        imputation_type = "mean",
        imputation_span = 5,
        digits = digits,
        seed = 123
      )
    )

    # weather generator is exactly reproducible
    tmp <- suppressMessages(
      dbW_generateWeather(
        test_dat,
        imputation_type = "mean",
        imputation_span = 5,
        digits = digits,
        seed = 123
      )
    )
    expect_equal(tmp, wout[[1L]], tolerance = 10 ^ (-digits))


    # Case 1b: generate weather for missing days via impute weather function
    wout[[2L]] <- suppressMessages(
      dbW_imputeWeather(
        test_dat,
        use_wg = TRUE,
        seed = 123,
        method_after_wg = "none"
      )
    )

    # Expect that weather generator is equivalent between the two functions
    expect_equal(
      dbW_weatherData_to_dataframe(wout[[2L]]),
      dbW_weatherData_to_dataframe(wout[[1L]]),
      tolerance = 10 ^ (-digits)
    )

    # Case 3: generate weather based on partial dataset,
    #   use estimated weather generator coefficients from full dataset
    wgen_coeffs <- suppressMessages(
      dbW_estimate_WGen_coefs(
        test_dat,
        imputation_type = "mean",
        imputation_span = 5
      )
    )

    wout[[3L]] <- dbW_generateWeather(
      test_dat[(n - 5):n],
      years = years[length(years)] + 0:10 - 5,
      wgen_coeffs = wgen_coeffs
    )

    # Case 4: generate weather based only on estimated weather generator
    #   coefficients from full dataset
    x_empty <- weatherHistory()
    wout[[4L]] <- dbW_generateWeather(
      x_empty,
      years = years[length(years)] + 30:40,
      wgen_coeffs = wgen_coeffs
    )


    #--- Expectations
    for (ke in seq_along(wout)) {

      # Expect valid weather history object
      expect_true(dbW_check_weatherData(wout[[ke]]))

      wdf <- dbW_weatherData_to_dataframe(wout[[ke]])
      wdf <- wdf[, weatherGenerator_dataColumns(), drop = FALSE]

      #--- Expect no missing data in implemented variables
      expect_false(any(is_missing_weather(wdf)))
    }


    #--- Expect that values remain unchanged
    # for wgen-variables: on days where all wgen-variables are non-missing
    ids_wgen <- which(
      colnames(test_dat1_df) %in% weatherGenerator_dataColumns()
    )
    # indices of weather generator variables
    #   * for days where at least one variable is missing (is_missing_wgen)
    #   * for days where no variable is missing (isnot_missing_wgen)
    tmp <- apply(
      !is_missing_weather(test_dat1_df[, ids_wgen, drop = FALSE]),
      MARGIN = 1L,
      FUN = all
    )
    isnot_missing_wgen <- as.matrix(
      data.frame(
        row = rep(which(tmp), times = length(ids_wgen)),
        col = rep(ids_wgen, each = sum(tmp))
      )
    )

    # for non-wgen variables: any non-missing value remain unchanged
    ids_nowgen <- which(
      !colnames(test_dat1_df) %in% weatherGenerator_dataColumns()
    )
    isnot_missing_nowgen <- which(
      !is_missing_weather(test_dat1_df[, ids_nowgen, drop = FALSE]),
      arr.ind = TRUE
    )
    isnot_missing_nowgen[, "col"] <- ids_nowgen[isnot_missing_nowgen[, "col"]]

    isnot_missing <- rbind(isnot_missing_wgen, isnot_missing_nowgen)


    for (ke in 1:2) {
      expect_equal(
        test_dat1_df[isnot_missing],
        dbW_weatherData_to_dataframe(wout[[ke]])[isnot_missing],
        tolerance = 10 ^ (-digits)
      )
    }
  }
})


test_that("LOCF: generate and impute weather", {
  x0 <- dbW_weatherData_to_dataframe(
    readRDS(file.path(dir_test_data, "Ex1_weather.rds"))
  )
  x0 <- x0[x0[, "Year"] %in% 1980:1981, , drop = FALSE]
  expect_false(any(is_missing_weather(x0[, weatherGenerator_dataColumns()])))

  #--- Impute a few missing values
  x <- x0
  ids <- c(10L, 11L, 400L) # at most 3 missing days per calendar year
  x[ids, c("Tmax_C", "Tmin_C", "PPT_cm", "cloudCov_pct")] <- NA

  res1 <- dbW_generateWeather(x, method = "locf", return_weatherDF = TRUE)

  # Missing values are replaced by the last observation (day 9 or 399)
  for (vn in c("Tmax_C", "Tmin_C", "cloudCov_pct")) {
    expect_identical(res1[ids, vn], x0[c(9L, 9L, 399L), vn])
  }

  # Missing precipitation is set to 0
  expect_identical(res1[ids, "PPT_cm"], rep(0, length(ids)))

  # Observed values remain unchanged
  vns <- weatherGenerator_dataColumns()
  expect_equal(res1[-ids, vns], x0[-ids, vns], ignore_attr = TRUE)

  # LOCF is equivalent via `dbW_imputeWeather()` for imputed variables
  res2 <- dbW_imputeWeather(
    x,
    method_wg = "locf",
    method_after_wg = "none",
    return_weatherDF = TRUE
  )
  vns <- c(vns, "cloudCov_pct")
  expect_equal(res2[, vns], res1[, vns])

  # `dbW_imputeWeather()` retains observed values of other variables
  # (whereas `SOILWAT2` re-calculates relative humidity on days with
  # imputed air temperature from vapor pressure)
  vno <- setdiff(
    colnames(x0)[apply(!is_missing_weather(x0), MARGIN = 2L, FUN = any)],
    c("Year", "DOY", vns)
  )
  expect_equal(res2[, vno], x0[, vno], ignore_attr = TRUE)

  # `dbW_imputeWeather()` uses LOCF also if only other variables are missing
  x <- x0
  x[50L, "cloudCov_pct"] <- NA
  res3 <- dbW_imputeWeather(
    x,
    method_wg = "locf",
    method_after_wg = "fail",
    return_weatherDF = TRUE
  )
  expect_identical(res3[50L, "cloudCov_pct"], x0[49L, "cloudCov_pct"])

  #--- LOCF fails if more than 3 days per calendar year are missing
  x <- x0
  x[10:13, "Tmax_C"] <- NA
  expect_error(
    dbW_generateWeather(x, method = "locf"),
    "more than 3 days missing"
  )
  expect_error(
    dbW_imputeWeather(x, method_wg = "locf"),
    "more than 3 days missing"
  )
})


test_that("LOCF: warn about missing days outside the output period", {
  x0 <- dbW_weatherData_to_dataframe(
    readRDS(file.path(dir_test_data, "Ex1_weather.rds"))
  )
  x0 <- x0[x0[, "Year"] %in% 1980:1981, , drop = FALSE]

  # Inputs as in `dbW_generateWeather()`, but output starts on day 100
  sw_in <- rSOILWAT2::sw_exampleData
  swYears_EndYear(sw_in) <- 1981L
  swYears_StartYear(sw_in) <- 1980L
  swYears_FDOFY(sw_in) <- 100L
  swWeather_UseLOCF(sw_in) <- TRUE
  sw_in@weather@use_cloudCoverMonthly <- FALSE
  sw_in@weather@use_humidityMonthly <- FALSE
  sw_in@weather@use_windSpeedMonthly <- FALSE
  dif <- calc_dailyInputFlags(x0)
  dif[weatherGenerator_dataColumns()] <- TRUE
  sw_in@weather@dailyInputFlags <- dif

  #--- 5 missing days before the output period: 3 imputed, 2 remain missing
  x <- x0
  x[10:14, "Tmax_C"] <- NA
  wd <- dbW_dataframe_to_weatherData(x)

  expect_warning(
    .Call(C_rSW2_processAllWeather, wd, sw_in),
    "2 days outside the output period"
  )
  res <- dbW_weatherData_to_dataframe(
    suppressWarnings(
      .Call(C_rSW2_processAllWeather, wd, sw_in)
    )
  )
  expect_equal(
    res[10:12, "Tmax_C"],
    rep(x0[9L, "Tmax_C"], 3L),
    ignore_attr = TRUE
  )
  expect_true(all(is.na(res[13:14, "Tmax_C"])))

  # Observed days after the gap keep their values
  expect_equal(res[15:99, "Tmax_C"], x0[15:99, "Tmax_C"], ignore_attr = TRUE)

  #--- The same days inside the output period: error
  swYears_FDOFY(sw_in) <- 1L
  expect_error(
    .Call(C_rSW2_processAllWeather, wd, sw_in),
    "more than 3 days missing"
  )

  #--- At most 3 missing days before the output period: no warning
  x <- x0
  x[10:12, "Tmax_C"] <- NA
  swYears_FDOFY(sw_in) <- 100L
  expect_no_warning(
    .Call(C_rSW2_processAllWeather, dbW_dataframe_to_weatherData(x), sw_in)
  )
})


test_that("Weather generator (integration tests): compare input/output", {
  skip_if_not(
    isTRUE(as.logical(Sys.getenv("RSOILWAT_INTEGRATIONTESTS", "false")))
  )

  tag <- "IntegrationTest-WeatherGenerator"

  dir_inttests <- file.path("..", "rSOILWAT_IntegrationTestOutput")
  dir.create(dir_inttests, showWarnings = FALSE)

  time_steps <- c("Year", "Month", "Week", "Day")


  #--- Load observed weather data
  obs_weather <- readRDS(file.path(dir_test_data, "Ex1_weather.rds"))
  obs_df <- dbW_weatherData_to_dataframe(obs_weather)


  #--- Generate weather data with N repeats
  N <- 100
  wgen_df <- list()
  set.seed(127)

  # Prepare rSOILWAT2 input object with no weather data
  sw_in <- readRDS(file.path(dir_test_data, "Ex1_input.rds"))
  swWeather_UseMarkov(sw_in) <- TRUE
  res <- dbW_estimate_WGen_coefs(obs_df, imputation_type = "mean")
  swMarkov_Prob(sw_in) <- res[["mkv_doy"]]
  swMarkov_Conv(sw_in) <- res[["mkv_woy"]]
  set_WeatherHistory(sw_in) <- weatherHistory()

  wgen_df <- replicate(
    N,
    {
      res <- sw_exec(inputData = sw_in)

      out <- lapply(
        time_steps,
        function(it) {
          temp <- slot(slot(res, "TEMP"), it)

          data.frame(
            if (it == "Year") {
              temp[, "Year", drop = FALSE]
            } else {
              temp[, c("Year", it)]
            },
            Tmax_C = temp[, "max_C"],
            Tmin_C = temp[, "min_C"],
            PPT_cm = slot(slot(res, "PRECIP"), it)[, "ppt"]
          )
        }
      )

      names(out) <- time_steps
      out
    },
    simplify = FALSE
  )


  #--- Comparison
  suppressMessages(
    compare_weather(
      ref_weather = obs_df,
      weather = wgen_df,
      N = N,
      path = dir_inttests,
      tag = tag
    )
  )
  expect_length(
    list.files(
      path = dir_inttests,
      pattern = tag
    ),
    n = 5L
  )
})


test_that("Weather: fix dataset", {
  #--- Check: fixedValue, interpolatedLienar, substituteData
  x0 <- x <- dbW_weatherData_to_dataframe(rSOILWAT2::weatherData)

   tmp <- x[, "Year"] == 1981
   ids_to_interp <- tmp & x[, "DOY"] >= 144 & x[, "DOY"] <= 145
   x[ids_to_interp, -(1:2)] <- NA

   tmp <- x[, "Year"] == 1980
   ids_to_sub <- tmp & x[, "DOY"] >= 153 & x[, "DOY"] <= 244
   x[ids_to_sub, -(1:2)] <- NA

   xf <- dbW_fixWeather(x, x0, return_weatherDF = TRUE)

   expect_identical(
     xf[["weatherData"]][!ids_to_interp, ],
     as.data.frame(x0)[!ids_to_interp, ]
   )

   expect_gt(sum(!is.na(xf[["meta"]])), 0L)

   expect_setequal(
     names(table(xf[["meta"]])),
     c("fixedValue", "interpolateLinear (<= 7 days)", "substituteData")
   )


   #--- Check: all values missing in - all values missing out
   x <- dbW_weatherData_to_dataframe(rSOILWAT2::weatherData)
   x[, weather_dataColumns()] <- NA

   xf <- dbW_fixWeather(x, return_weatherDF = TRUE)
   expect_true(all(is.na(x[, weather_dataColumns()])))
   expect_identical(sum(!is.na(xf[["meta"]])), 0L)
})
