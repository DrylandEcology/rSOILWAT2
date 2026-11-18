

#--- Maintenance inputs ------
#  Copy "Ex1_input.rds" to "versioned_swInputData/" (with updated name)
#  if significant changes occurred.

tol <- sqrt(.Machine[["double.eps"]])

test_that("Upgrade old rSOILWAT2 input objects", {
  #--- Locate versioned `swInputData` objects
  dir_test_data <- file.path("..", "test_data", "versioned_swInputData")
  fnames_vdata <- list.files(
    dir_test_data,
    pattern = "Ex1_input_v",
    full.names = TRUE
  )

  expect_gt(length(fnames_vdata), 0L)

  sw_weather <- readRDS(file.path("..", "test_data", "Ex1_weather.rds"))


  # Upgrade `swInputData`
  for (k in seq_along(fnames_vdata)) {
    xold <- readRDS(fnames_vdata[[k]])

    if (!suppressWarnings(check_version(xold))) {
      expect_error(validObject(xold))
    }

    xnew <- sw_upgrade(xold)

    expect_true(validObject(xnew))

    # Quick patches
    ids <- which(xnew@cloud@Cloud["SnowDensity_kg/m^3", ] < tol)
    xnew@cloud@Cloud["SnowDensity_kg/m^3", ids] <- 1

    # Test that simulation does not fail with upgraded object
    expect_no_error(suppressWarnings(sw_exec(xnew, weatherList = sw_weather)))
  }
})



test_that("Upgrade old swCloud objects", {
  xnew <- get_swCloud(rSOILWAT2::sw_exampleData)

  # Before v6.7.0: `Cloud` had five rows (without "ShortWR")
  xold <- xnew
  xold@Cloud <- xnew@Cloud[-6L, , drop = FALSE]
  expect_error(validObject(xold))

  xupg <- sw_upgrade(xold)
  expect_true(validObject(xupg))
  expect_identical(xupg@Cloud[1:5, ], xnew@Cloud[1:5, ])
  expect_all_true(is.na(xupg@Cloud["ShortWR", ]))

  # `sw_exec()` fails gracefully with an outdated object
  sw_in <- rSOILWAT2::sw_exampleData
  sw_in@cloud <- xold
  expect_error(sw_exec(sw_in, quiet = TRUE))
})



#--- Maintenance weather ------
#  Copy "Ex1_weather.rds" to "versioned_weatherData/" (with updated name)
#  if significant changes occurred.

test_that("Upgrade old rSOILWAT2 weather objects", {
  #--- Locate versioned `weatherData` objects
  dir_test_data <- file.path("..", "test_data", "versioned_weatherData")
  fnames_vdata <- list.files(
    dir_test_data,
    pattern = "Ex1_weather_v",
    full.names = TRUE
  )

  tmp <- gsub("Ex1_weather_v", "", basename(fnames_vdata), fixed = TRUE)
  tmp <- gsub(".rds", "", tmp, fixed = TRUE)
  vs <- as.numeric_version(tmp)

  expect_gt(length(fnames_vdata), 0L)


  for (k in seq_along(fnames_vdata)) {
    x <- readRDS(fnames_vdata[k])

    if (!check_version(vs[k]) && k < length(fnames_vdata)) {
      # Expect weather data to be outdated if old version and not last object
      expect_false(dbW_check_weatherData(x))
    }

    # Upgrade weather data, i.e., lists of class `swWeatherData`
    expect_true(dbW_check_weatherData(upgrade_weatherHistory(x)))

    # Upgrade weather data frames
    expect_true(
      dbW_check_weatherData(
        dbW_dataframe_to_weatherData(
          upgrade_weatherDF(
            dbW_weatherData_to_dataframe(x)
          )
        )
      )
    )
  }


  #--- upgrade_weatherColumns
  expect_named(
    upgrade_weatherColumns(
      data.frame(DOY = 1:2, Tmax_C = runif(2), dummy = runif(2))
    ),
    c("DOY", "Tmax_C", "dummy")
  )

  expect_named(
    upgrade_weatherColumns(
      data.frame(DOY = 1:2, Tmax_C = runif(2), specHavg_pct = NA)
    ),
    c("DOY", "Tmax_C", "specHavg_gPERkg")
  )

  expect_error(
    upgrade_weatherColumns(
      data.frame(DOY = 1:2, Tmax_C = runif(2), specHavg_pct = runif(2))
    )
  )
})


test_that("Upgrade v1 rSOILWAT2 vegetation biomass", {
  x1 <- swProd()
  b1 <- slot(x1, "MonthlyVeg")
  b2 <- slot(swProd2FromProd1(x1), "MonthlyVeg")

  expect_equal(b2[["treeNL"]], b1[["Trees"]])
  expect_equal(b2[["shrub"]], b1[["Shrubs"]])
  expect_equal(b2[["forbs"]], b1[["Forbs"]])
  expect_equal(b2[["grassC3"]], b1[["Grasses"]])
})
