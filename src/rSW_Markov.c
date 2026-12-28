/********************************************************/
/********************************************************/
/*  Source file: Markov.c
 *  Type: module; used by Weather.c
 *
 *  Application: SOILWAT - soilwater dynamics simulator
 *  Purpose: Read / write and otherwise manage the markov
 *           weather generation information.
 */
/********************************************************/
/********************************************************/

/* =================================================== */
/* =================================================== */
/*                INCLUDES / DEFINES                   */

#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>

#include "SOILWAT2/include/generic.h"
#include "SOILWAT2/include/filefuncs.h"
#include "SOILWAT2/include/Times.h"
#include "SOILWAT2/include/myMemory.h"
#include "SOILWAT2/include/SW_Main_lib.h"

#include "SOILWAT2/include/SW_Files.h"
#include "SOILWAT2/include/SW_Weather.h"
#include "SOILWAT2/include/SW_Markov.h"

#include "rSW_Markov.h"
#include "rSW_Weather.h"
#include "SW_R_lib.h"

#include <R.h>
#include <Rinternals.h>
#include <Rdefines.h>


/* =================================================== */
/*                  Local Variables                    */
/* --------------------------------------------------- */

static char *cSW_MKV[] = { "Prob", "Conv" };

static double valueOrNA(double value) {
	return missing(value) ? NA_REAL : value;
}



/* =================================================== */
/*             Global Function Definitions             */
/* --------------------------------------------------- */


SEXP onGet_MKV(void) {
	SEXP swMarkov;
	SEXP MKV;

	PROTECT(swMarkov = MAKE_CLASS("swMarkov"));
	PROTECT(MKV = NEW_OBJECT(swMarkov));
	SET_SLOT(MKV, install(cSW_MKV[0]), onGet_MKV_prob());
	SET_SLOT(MKV, install(cSW_MKV[1]), onGet_MKV_conv());

	UNPROTECT(2);
	return MKV;
}

void onSet_MKV(SEXP MKV, LOG_INFO* LogInfo) {
  SEXP MKV_prob, MKV_conv;

  SW_MKV_construct(SoilWatRun.WeatherIn->rng_seed, &SoilWatRun.MarkovIn);
  allocateMKV(&SoilWatRun.MarkovIn, LogInfo);
  if(LogInfo->stopRun) {
    return; // Exit function prematurely due to error
  }

  PROTECT(MKV_prob = GET_SLOT(MKV, install(cSW_MKV[0])));
  PROTECT(MKV_conv = GET_SLOT(MKV, install(cSW_MKV[1])));

  if (
      !onSet_MKV_prob(MKV_prob) &&
      SoilWatRun.WeatherIn->generateWeatherMethod == 2
  ) {
    LogError(
      LogInfo,
      LOGERROR,
      "Markov weather generator: "
      "rSOILWAT2 failed to pass `MKV_prob` values to SOILWAT2.\n"
    );

    UNPROTECT(2); // Unprotect the two protected variables before exiting
    return; // Exit function prematurely due to error
  }

  if (
      !onSet_MKV_conv(MKV_conv) &&
      SoilWatRun.WeatherIn->generateWeatherMethod == 2
  ) {
    LogError(
      LogInfo,
      LOGERROR,
      "Markov weather generator: "
      "rSOILWAT2 failed to pass `MKV_conv` values to SOILWAT2.\n"
    );
  }

  UNPROTECT(2);
}


SEXP onGet_MKV_prob(void) {
	int i;
	const int nitems = 5;
	SW_MARKOV_INPUTS *v = &SoilWatRun.MarkovIn;
	SEXP MKV_prob, MKV_prob_names, MKV_prob_names_y;
	double *p_MKV_prob;
	char *cMKC_prob[] = { "DOY", "p_wet_wet", "p_wet_dry", "avg_ppt", "std_ppt" };

	PROTECT(MKV_prob = allocMatrix(REALSXP,MAX_DAYS, nitems));
	p_MKV_prob = REAL(MKV_prob);

	for (i = 0; i < MAX_DAYS; i++) {
		p_MKV_prob[i + MAX_DAYS * 0] = (i + 1);       // Day of year
		p_MKV_prob[i + MAX_DAYS * 1] = valueOrNA(v->wetprob[i]); // probability of being wet today given a wet yesterday
		p_MKV_prob[i + MAX_DAYS * 2] = valueOrNA(v->dryprob[i]); // probability of being wet today given a dry yesterday
		p_MKV_prob[i + MAX_DAYS * 3] = valueOrNA(v->avg_ppt[i]); // mean precip (cm) of wet days
		p_MKV_prob[i + MAX_DAYS * 4] = valueOrNA(v->std_ppt[i]); // std dev. for precip of wet days
	}

	PROTECT(MKV_prob_names = allocVector(VECSXP, 2));
	PROTECT(MKV_prob_names_y = allocVector(STRSXP, nitems));

	for (i = 0; i < nitems; i++) {
		SET_STRING_ELT(MKV_prob_names_y, i, mkChar(cMKC_prob[i]));
	}

	SET_VECTOR_ELT(MKV_prob_names, 1, MKV_prob_names_y);
	setAttrib(MKV_prob, R_DimNamesSymbol, MKV_prob_names);

	UNPROTECT(3);
	return MKV_prob;
}

Bool onSet_MKV_prob(SEXP MKV_prob) {
	SW_MARKOV_INPUTS *v = &SoilWatRun.MarkovIn;
	const int nitems = 5;
	int i;
	double *p_MKV_prob;

	if (nrows(MKV_prob) != MAX_DAYS && ncols(MKV_prob) != nitems) {
		return FALSE;
	}

	p_MKV_prob = REAL(MKV_prob);

	for (i = 0; i < MAX_DAYS; i++) {
		v->wetprob[i] = p_MKV_prob[i + MAX_DAYS * 1];
		v->dryprob[i] = p_MKV_prob[i + MAX_DAYS * 2];
		v->avg_ppt[i] = p_MKV_prob[i + MAX_DAYS * 3];
		v->std_ppt[i] = p_MKV_prob[i + MAX_DAYS * 4];
	}
	return TRUE;
}


SEXP onGet_MKV_conv(void) {
	int i;
	const int nitems = 11;
	SW_MARKOV_INPUTS *v = &SoilWatRun.MarkovIn;
	SEXP MKV_conv, MKV_conv_names, MKV_conv_names_y;
	double *p_MKV_conv;
	char *cMKV_conv[] = { "WEEK", "wTmax_C", "wTmin_C", "var_wTmax",
		"cov_wTmaxmin", "cov_wTminmax", "var_wTmin",
		"cfmax_wet", "cfmax_dry", "cfmin_wet", "cfmin_dry" };

	PROTECT(MKV_conv = allocMatrix(REALSXP, MAX_WEEKS, nitems));
	p_MKV_conv = REAL(MKV_conv);

	for (i = 0; i < MAX_WEEKS; i++) {
		p_MKV_conv[i + MAX_WEEKS * 0] = (i + 1);
		p_MKV_conv[i + MAX_WEEKS * 1] = valueOrNA(v->wTempMax[i]);       // mean weekly maximum daily temp
		p_MKV_conv[i + MAX_WEEKS * 2] = valueOrNA(v->wTempMin[i]);       // mean weekly minimum daily temp
		p_MKV_conv[i + MAX_WEEKS * 3] = valueOrNA(v->tMaxVar[i]);    // mean weekly variance of maximum daily temp
		p_MKV_conv[i + MAX_WEEKS * 4] = valueOrNA(v->tMaxMinCovar[i]);    // mean weekly covariance of min/max daily temp
		p_MKV_conv[i + MAX_WEEKS * 5] = valueOrNA(v->tMaxMinCovar[i]);    // mean weekly covariance of min/max daily temp
		p_MKV_conv[i + MAX_WEEKS * 6] = valueOrNA(v->tMinVar[i]);    // mean weekly variance of minimum daily temp
		p_MKV_conv[i + MAX_WEEKS * 7] = valueOrNA(v->cfxw[i]);           // correction factor for tmax for wet days
		p_MKV_conv[i + MAX_WEEKS * 8] = valueOrNA(v->cfxd[i]);           // correction factor for tmax for dry days
		p_MKV_conv[i + MAX_WEEKS * 9] = valueOrNA(v->cfnw[i]);           // correction factor for tmin for wet days
		p_MKV_conv[i + MAX_WEEKS * 10] = valueOrNA(v->cfnd[i]);           // correction factor for tmin for dry days
	}
	PROTECT(MKV_conv_names = allocVector(VECSXP, 2));
	PROTECT(MKV_conv_names_y = allocVector(STRSXP, nitems));
	for (i = 0; i < nitems; i++) {
		SET_STRING_ELT(MKV_conv_names_y, i, mkChar(cMKV_conv[i]));
	}
	SET_VECTOR_ELT(MKV_conv_names, 1, MKV_conv_names_y);
	setAttrib(MKV_conv, R_DimNamesSymbol, MKV_conv_names);

	UNPROTECT(3);
	return MKV_conv;
}

Bool onSet_MKV_conv(SEXP MKV_conv) {
	SW_MARKOV_INPUTS *v = &SoilWatRun.MarkovIn;
	const int nitems = 11;
	int i;
	double *p_MKV_conv;


	if ((nrows(MKV_conv) != MAX_WEEKS) && (ncols(MKV_conv) != nitems)) {
		return FALSE;
	}

	p_MKV_conv = REAL(MKV_conv);

	for (i = 0; i < MAX_WEEKS; i++) {
		v->wTempMax[i] = p_MKV_conv[i + MAX_WEEKS * 1];    // mean weekly maximum daily temp
		v->wTempMin[i] = p_MKV_conv[i + MAX_WEEKS * 2];    // mean weekly minimum daily temp
		v->tMaxVar[i] = p_MKV_conv[i + MAX_WEEKS * 3]; // mean weekly variance of maximum daily temp
		v->tMaxMinCovar[i] = p_MKV_conv[i + MAX_WEEKS * 4]; // mean weekly covariance of min/max daily temp
		v->tMaxMinCovar[i] = p_MKV_conv[i + MAX_WEEKS * 5]; // mean weekly covariance of min/max daily temp
		v->tMinVar[i] = p_MKV_conv[i + MAX_WEEKS * 6]; // mean weekly variance of minimum daily temp
		v->cfxw[i] = p_MKV_conv[i + MAX_WEEKS * 7];        // correction factor for tmax for wet days
		v->cfxd[i] = p_MKV_conv[i + MAX_WEEKS * 8];        // correction factor for tmax for dry days
		v->cfnw[i] = p_MKV_conv[i + MAX_WEEKS * 9];        // correction factor for tmin for wet days
		v->cfnd[i] = p_MKV_conv[i + MAX_WEEKS * 10];       // correction factor for tmin for dry days
	}

	return TRUE;
}

SEXP rSW2_MKV_est_wgen_coeffs(
    SEXP weatherData,
    SEXP WET_limit_cm,
    SEXP type_cftemp,
    SEXP propagate_NAs,
    SEXP imputation_type,
    SEXP imputation_span,
    SEXP startYr,
    SEXP endYr
) {
    double wetLimitCM = asReal(WET_limit_cm);
    char *typeCFTemp = NULL;
    char *imputeType = NULL;
    IntU imputeSpan = (IntU) asInteger(imputation_span);
    Bool propMissing =
        (Bool) (asLogical(propagate_NAs) ? swTRUE : swFALSE);

    double *tempVals = NULL;
    size_t nActiveSites = 1;

    TimeInt startYear = asInteger(startYr);
    TimeInt endYear = asInteger(endYr);
    unsigned int nYears;

    SW_WEATHER_HIST *allHist = NULL;
    SW_WEATHER_HIST *prevPtr = SoilWatRun.RunIn.weathRunAllHist;

    LOG_INFO local_LogInfo;
    LOG_INFO siteLog;

    SEXP res = NULL;

    TimeInt savedStartYear = SoilWatDomain.startyr;
    TimeInt savedEndYear = SoilWatDomain.endyr;
    TimeInt savedEstStartYear =
        SoilWatDomain.SW_ConstInfo.WeatherIn.estYrStart;
    TimeInt savedEstEndYear =
        SoilWatDomain.SW_ConstInfo.WeatherIn.estYrEnd;

    sw_init_logs(current_sw_verbosity, &local_LogInfo);
    sw_init_logs(current_sw_verbosity, &siteLog);

    typeCFTemp = Str_Dup(CHAR(asChar(type_cftemp)), &local_LogInfo);
    if (local_LogInfo.stopRun) {
        goto report;
    }

    imputeType = Str_Dup(CHAR(asChar(imputation_type)), &local_LogInfo);
    if (local_LogInfo.stopRun) {
        goto report;
    }

    if (startYear == NA_INTEGER || endYear == NA_INTEGER ||
        endYear < startYear) {
        LogError(
            &local_LogInfo,
            LOGERROR,
            "Weather year range is invalid (%d - %d).",
            startYear,
            endYear
        );
        goto report;
    }

    nYears = (unsigned int) (endYear - startYear + 1);

    SoilWatDomain.startyr = startYear;
    SoilWatDomain.endyr = endYear;
    SoilWatDomain.SW_ConstInfo.WeatherIn.estYrStart = startYear;
    SoilWatDomain.SW_ConstInfo.WeatherIn.estYrEnd = endYear;

    rSW2_set_weather_history(
        weatherData,
        &allHist,
        startYear,
        nYears,
        &local_LogInfo
    );
    if (local_LogInfo.stopRun) {
        goto report;
    }

    SoilWatRun.RunIn.weathRunAllHist = allHist;

    SW_MKV_init_ptrs(&SoilWatRun.MarkovIn);
    allocateMKV(&SoilWatRun.MarkovIn, &local_LogInfo);
    if (local_LogInfo.stopRun) {
        goto report;
    }

    SW_MKV_est_weath_gen_coeff(
        &SoilWatDomain,
        &SoilWatRun,
        &SoilWatRun,
        tempVals,
        nActiveSites,
        wetLimitCM,
        typeCFTemp,
        imputeType,
        imputeSpan,
        propMissing,
        &siteLog,
        &local_LogInfo
    );
    if (local_LogInfo.stopRun) {
        goto report;
    }

    res = onGet_MKV();

report: {
    if (!isnull(SoilWatRun.MarkovIn.avg_ppt)) {
        deallocateMKV(&SoilWatRun.MarkovIn);
    }

    SoilWatRun.RunIn.weathRunAllHist = prevPtr;
    if (!isnull(allHist)) {
        deallocateAllWeather(&allHist);
    }

    SoilWatDomain.startyr = savedStartYear;
    SoilWatDomain.endyr = savedEndYear;
    SoilWatDomain.SW_ConstInfo.WeatherIn.estYrStart = savedEstStartYear;
    SoilWatDomain.SW_ConstInfo.WeatherIn.estYrEnd = savedEstEndYear;

    if (!isnull(typeCFTemp)) {
        free(typeCFTemp);
    }

    if (!isnull(imputeType)) {
        free(imputeType);
    }

    sw_write_warnings("(rMarkov) ", &local_LogInfo);
    sw_fail_on_error(rSW2_rank, &local_LogInfo);
}

    return res;
}
