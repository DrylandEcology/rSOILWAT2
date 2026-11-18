###############################################################################
#rSOILWAT2
#    Copyright (C) {2009-2018}  {Ryan Murphy, Daniel Schlaepfer,
#    William Lauenroth, John Bradford}
#
#    This program is free software: you can redistribute it and/or modify
#    it under the terms of the GNU General Public License as published by
#    the Free Software Foundation, either version 3 of the License, or
#    any later version.
#
#    This program is distributed in the hope that it will be useful,
#    but WITHOUT ANY WARRANTY; without even the implied warranty of
#    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#    GNU General Public License for more details.
#
#    You should have received a copy of the GNU General Public License
#    along with this program.  If not, see <http://www.gnu.org/licenses/>.
###############################################################################


# Author: Ryan J. Murphy (2013); Daniel R Schlaepfer (2013-2018)
###############################################################################

#######################Monthly Scaling Params#################################

#' Class \code{"swMonthlyScalingParams"}
#'
#' The methods listed below work on this class and the proper slot of the class
#'   \code{\linkS4class{swInputData}}.
#'
#' @param ... Arguments to the helper constructor function.
#'  Dots can either contain objects to copy into slots of that class
#'  (must be named identical to the corresponding slot) or
#'  be one object of that class (in which case it will be copied and
#'  any missing slots will take their default values).
#'  If dots are missing, then corresponding values of
#'  \code{rSOILWAT2::sw_exampleData}
#'  (i.e., the \pkg{SOILWAT2} "testing" defaults) are copied.
#'
#' @seealso \code{\linkS4class{swInputData}}
#'
#' @examples
#' showClass("swMonthlyScalingParams")
#' x <- new("swMonthlyScalingParams")
#' x <- swMonthlyScalingParams()
#'
#' @name swMonthlyScalingParams-class
#' @export
setClass(
  "swMonthlyScalingParams",
  slots = c(MonthlyScalingParams = "matrix"),
  prototype = list(
    MonthlyScalingParams = array(
      NA_real_,
      dim = c(12, 8),
      dimnames = list(
        NULL,
        c("PPT", "MaxT", "MinT", "SkyCover", "Wind", "rH", "ActVP", "ShortWR")
      )
    )
  )
)

setValidity(
  "swMonthlyScalingParams",
  function(object) {
    val <- TRUE
    temp <- dim(object@MonthlyScalingParams)

    if (temp[2] != 8) {
      msg <- paste(
        "@MonthlyScalingParams must have exactly 8 columns ",
        "corresponding to PPT, MaxT, MinT, SkyCover, Wind, rH, ActVP, ShortWR"
      )
      val <- if (isTRUE(val)) msg else c(val, msg)
    }
    if (temp[1] != 12) {
      msg <- paste(
        "@MonthlyScalingParams must have exactly 12 rows",
        "corresponding months."
      )
      val <- if (isTRUE(val)) msg else c(val, msg)
    }

    val
   }
)

#' @rdname swMonthlyScalingParams-class
#' @export
swMonthlyScalingParams <- function(...) {
  def <- slot(rSOILWAT2::sw_exampleData, "weather")
  sns <- slotNames("swMonthlyScalingParams")
  dots <- list(...)
  if (length(dots) == 1 && inherits(dots[[1]], "swMonthlyScalingParams")) {
    # If dots are one object of this class, then convert to list of its slots
    dots <- attributes(unclass(dots[[1]]))
  }
  dns <- names(dots)

  if ("MonthlyScalingParams" %in% dns) {
    # Guarantee names
    dimnames(dots[["MonthlyScalingParams"]]) <- dimnames(
      def@MonthlyScalingParams
    )
  }

  # Copy from SOILWAT2 "testing" (defaults), but dot arguments take precedence
  tmp <- lapply(
    sns,
    function(sn) if (sn %in% dns) dots[[sn]] else slot(def, sn)
  )
  names(tmp) <- sns

  do.call("new", args = c("swMonthlyScalingParams", tmp))
}

sw_upgrade_MonthlyScalingParams <- function( # nolint: object_length_linter.
  MonthlyScalingParams,
  verbose = FALSE
) {
  if (verbose) {
    message("Upgrading object `MonthlyScalingParams`.")
  }

  #--- Add new columns (use default values)
  default <- swMonthlyScalingParams()
  vars_exp <- colnames(default@MonthlyScalingParams)
  vars_has <- colnames(MonthlyScalingParams)

  if (all(vars_exp %in% vars_has)) {
    MonthlyScalingParams
  } else {
    res <- default@MonthlyScalingParams
    res[, vars_has] <- MonthlyScalingParams[, vars_has]
    res
  }
}


#' @rdname sw_upgrade
setMethod(
  "sw_upgrade",
  signature = "swMonthlyScalingParams",
  definition = function(object, verbose = FALSE) {
    tmp <- try(validObject(object), silent = TRUE)
    if (inherits(tmp, "try-error")) {
      if (verbose) {
        message("Upgrading object of class `swMonthlyScalingParams`.")
      }

      object@MonthlyScalingParams <- suppressWarnings(
        sw_upgrade_MonthlyScalingParams(object@MonthlyScalingParams)
      )

      #--- Check validity and return
      validObject(object)
    }

    object
  }
)



#####################WEATHERSETUP.IN###################################

#' Class \code{"swWeather"}
#'
#' The methods listed below work on this class and the proper slot of the class
#'   \code{\linkS4class{swInputData}}.
#'
#' @param object An object of class \code{\linkS4class{swWeather}}.
#' @param value A value to assign to a specific slot of the object.
#' @param ... Arguments to the helper constructor function.
#'  Dots can either contain objects to copy into slots of that class
#'  (must be named identical to the corresponding slot) or
#'  be one object of that class (in which case it will be copied and
#'  any missing slots will take their default values).
#'  If dots are missing, then corresponding values of
#'  \code{rSOILWAT2::sw_exampleData}
#'  (i.e., the \pkg{SOILWAT2} "testing" defaults) are copied.
#'
#' @section Imputation of missing weather:
#' The method to impute missing daily weather values corresponds to
#' the option of `SOILWAT2` input file `"weathsetup.in"`:
#'   * use historical data only (option 0): all of `use_weathergenerator`,
#'     `use_weathergenerator_only`, and `use_LOCF` are `FALSE`
#'   * weather generator for missing values (option 1):
#'     `use_weathergenerator` is `TRUE`
#'   * weather generator for all weather (option 2):
#'     `use_weathergenerator` and `use_weathergenerator_only` are `TRUE`
#'   * last-observation-carried-forward `"LOCF"` for missing values
#'     (option 3; missing precipitation is set to 0): `use_LOCF` is `TRUE`
#'
#' The weather generator and `LOCF` are mutually exclusive;
#' replacement methods `swWeather_UseMarkov<-`, `swWeather_UseMarkovOnly<-`,
#' and `swWeather_UseLOCF<-` turn off the other method
#' if a method is turned on.
#'
#' @section Mean monthly inputs:
#' Mean monthly values (see [`swCloud-class`]) are used instead of daily
#' weather inputs if the corresponding flag is turned on:
#'   * `use_cloudCoverMonthly`: sky cover
#'   * `use_windSpeedMonthly`: wind speed
#'   * `use_humidityMonthly`: relative humidity
#'   * `use_shortWaveRadMonthly`: downward surface shortwave radiation
#'     (units and definition as described by `desc_rsds`);
#'     mean monthly shortwave radiation is converted by `SOILWAT2` to
#'     a daily clearness index which is scaled by
#'     the monthly scaling parameter `"ShortWR"`
#'
#' @seealso \code{\linkS4class{swInputData}}
#'
#' @examples
#' showClass("swWeather")
#' x <- new("swWeather")
#' x <- swWeather()
#'
#' @md
#' @name swWeather-class
#' @export
setClass(
  "swWeather",
  slots = c(
    UseSnow = "logical",
    pct_SnowDrift = "numeric",
    pct_SnowRunoff = "numeric",
    use_weathergenerator = "logical",
    use_weathergenerator_only = "logical",
    FirstYear_Historical = "integer",
    use_cloudCoverMonthly = "logical",
    use_windSpeedMonthly = "logical",
    use_humidityMonthly = "logical",
    use_shortWaveRadMonthly = "logical",
    desc_rsds = "integer",
    dailyInputFlags = "logical",
    correctWeatherValues = "logical",
    isRelHumidInputOverIce = "logical",
    use_LOCF = "logical"
  ),
  # TODO: this class should not contain `swMonthlyScalingParams` but
  # instead be a composition, i.e., have a slot of that class
  contains = "swMonthlyScalingParams",
  prototype = list(
    UseSnow = NA,
    pct_SnowDrift = NA_real_,
    pct_SnowRunoff = NA_real_,
    use_weathergenerator = NA,
    use_weathergenerator_only = NA,
    FirstYear_Historical = NA_integer_,
    use_cloudCoverMonthly = NA,
    use_windSpeedMonthly = NA,
    use_humidityMonthly = NA,
    use_shortWaveRadMonthly = NA,
    desc_rsds = NA_integer_,
    # NOTE: 14 must be
    # equal to rSW2_glovars[["kSOILWAT2"]][["kINT"]][["MAX_INPUT_COLUMNS"]]
    dailyInputFlags = rep(NA, 14L),
    # NOTE: 3 must be
    # equal to rSW2_glovars[["kSOILWAT2"]][["kINT"]][["NFIXWEATHER"]]
    correctWeatherValues = rep(NA, 3L),
    isRelHumidInputOverIce = NA,
    use_LOCF = NA
  )
)

setValidity(
  "swWeather",
  function(object) {
    val <- TRUE
    sns <- setdiff(slotNames("swWeather"), inheritedSlotNames("swWeather"))

    for (sn in sns) {
      n_exp <- switch(
        EXPR = sn,
        dailyInputFlags =
          rSW2_glovars[["kSOILWAT2"]][["kINT"]][["MAX_INPUT_COLUMNS"]],
        correctWeatherValues =
          rSW2_glovars[["kSOILWAT2"]][["kINT"]][["NFIXWEATHER"]],
        1L
      )

      n_has <- length(slot(object, sn))

      if (n_has != n_exp) {
        msg <- paste0(
          "@", sn, " has n = ", n_has, " instead of n = ", n_exp, " value(s)."
        )
        val <- if (isTRUE(val)) msg else c(val, msg)
      }
    }

    if (
      isTRUE(object@use_LOCF) &&
        (isTRUE(object@use_weathergenerator) ||
          isTRUE(object@use_weathergenerator_only))
    ) {
      msg <- paste(
        "@use_LOCF and @use_weathergenerator (or @use_weathergenerator_only)",
        "cannot both be TRUE."
      )
      val <- if (isTRUE(val)) msg else c(val, msg)
    }

    # `desc_rsds` must be 0, 1, or 2 if observed shortwave radiation is used
    # as daily or as mean monthly input
    # (see `SOILWAT2`'s `solar_radiation()`)
    id_rsds <- which(weather_dataColumns() == "shortWR")
    has_daily_rsds <- length(object@dailyInputFlags) >= id_rsds &&
      isTRUE(object@dailyInputFlags[[id_rsds]])
    has_monthly_rsds <- isTRUE(object@use_shortWaveRadMonthly)

    if (
      (has_daily_rsds || has_monthly_rsds) &&
        (length(object@desc_rsds) != 1L ||
          !isTRUE(object@desc_rsds %in% 0L:2L))
    ) {
      msg <- paste(
        "@desc_rsds must be 0, 1, or 2",
        "because shortwave radiation is used as input",
        if (has_monthly_rsds) {
          "(@use_shortWaveRadMonthly is TRUE)."
        } else {
          "(@dailyInputFlags['shortWR'] is TRUE)."
        }
      )
      val <- if (isTRUE(val)) msg else c(val, msg)
    }

    val
  }
)


#' @rdname swWeather-class
#' @export
swWeather <- function(...) {
  def <- slot(rSOILWAT2::sw_exampleData, "weather")
  sns <- setdiff(slotNames("swWeather"), inheritedSlotNames("swWeather"))
  dots <- list(...)
  if (length(dots) == 1 && inherits(dots[[1]], "swWeather")) {
    # If dots are one object of this class, then convert to list of its slots
    dots <- attributes(unclass(dots[[1]]))
  }
  dns <- setdiff(names(dots), inheritedSlotNames("swWeather"))

  # Fix "FirstYear_Historical"
  def@FirstYear_Historical <- -1L

  # Copy from SOILWAT2 "testing" (defaults), but dot arguments take precedence
  tmp <- lapply(
    sns,
    function(sn) if (sn %in% dns) dots[[sn]] else slot(def, sn)
  )
  names(tmp) <- sns

  do.call(
    "new",
    args = c(
      "swWeather",
      if ("MonthlyScalingParams" %in% dns) {
        swMonthlyScalingParams(dots[["MonthlyScalingParams"]])
      } else {
        do.call(swMonthlyScalingParams, dots)
      },
      tmp
    )
  )
}




#' @rdname sw_upgrade
setMethod(
  "sw_upgrade",
  signature = "swWeather",
  definition = function(object, verbose = FALSE) {
    tmp <- try(validObject(object), silent = TRUE)
    if (inherits(tmp, "try-error")) {
      # Upgrade `MonthlyScalingParams` with dedicated upgrade method first;
      # `swMonthlyScalingParams()` via `swWeather()` cannot handle
      # an increased number of columns in `MonthlyScalingParams` otherwise
      object@MonthlyScalingParams <- suppressWarnings(
        sw_upgrade_MonthlyScalingParams(
          object@MonthlyScalingParams,
          verbose = verbose
        )
      )

      if (verbose) {
        message("Upgrading object of class `swWeather`.")
      }
      object <- suppressWarnings(swWeather(object))
    }

    object
  }
)


#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_DaysRunningAverage",
  "swWeather",
  function(object) object@DaysRunningAverage
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_FirstYearHistorical",
  "swWeather",
  function(object) {
    .Deprecated() # `FirstYear_Historical` is no longer used by SOILWAT2.
    object@FirstYear_Historical
  }
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_pct_SnowDrift",
  "swWeather",
  function(object) object@pct_SnowDrift
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_pct_SnowRunoff",
  "swWeather",
  function(object) object@pct_SnowRunoff
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_UseMarkov",
  "swWeather",
  function(object) object@use_weathergenerator
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_UseMarkovOnly",
  "swWeather",
  function(object) object@use_weathergenerator_only
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_UseLOCF",
  "swWeather",
  function(object) object@use_LOCF
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_UseSnow",
  "swWeather",
  function(object) object@UseSnow
)

#' @rdname swWeather-class
#' @export
setMethod(
  "swWeather_MonScalingParams",
  "swWeather",
  function(object) object@MonthlyScalingParams
)

#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_DaysRunningAverage",
  signature = "swWeather",
  function(object, value) {
    object@DaysRunningAverage <- as.integer(value)
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_FirstYearHistorical",
  signature = "swWeather",
  function(object, value) {
    .Deprecated() # `FirstYear_Historical` is no longer used by SOILWAT2.
    object@FirstYear_Historical <- as.integer(value)
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_pct_SnowDrift",
  signature = "swWeather",
  function(object, value) {
    object@pct_SnowDrift <- as.numeric(value)
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_pct_SnowRunoff",
  signature = "swWeather",
  function(object, value) {
    object@pct_SnowRunoff <- as.numeric(value)
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_UseMarkov",
  signature = "swWeather",
  function(object, value) {
    object@use_weathergenerator <- as.logical(value)
    if (isTRUE(object@use_weathergenerator)) {
      object@use_LOCF <- FALSE
    }
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_UseMarkovOnly",
  signature = "swWeather",
  function(object, value) {
    object@use_weathergenerator_only <- as.logical(value)
    if (isTRUE(object@use_weathergenerator_only)) {
      object@use_weathergenerator <- TRUE
      object@use_LOCF <- FALSE
    }
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_UseLOCF",
  signature = "swWeather",
  function(object, value) {
    object@use_LOCF <- as.logical(value)
    if (isTRUE(object@use_LOCF)) {
      object@use_weathergenerator <- FALSE
      object@use_weathergenerator_only <- FALSE
    }
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_UseSnow",
  signature = "swWeather",
  function(object, value) {
    object@UseSnow <- as.logical(value)
    validObject(object)
    object
  }
)


#' @rdname swWeather-class
#' @export
setReplaceMethod(
  "swWeather_MonScalingParams",
  signature = "swWeather",
  function(object, value) {
    object@MonthlyScalingParams[] <- value
    validObject(object)
    object
  }
)
