/********************************************************/
/********************************************************/
/*	Source file: Sky.c
 Type: module - used by Weather.c
 Application: SOILWAT - soilwater dynamics simulator
 Purpose: Read / write and otherwise manage the
 information about the sky.
 */
/********************************************************/
/********************************************************/

/* =================================================== */
/* =================================================== */
/*                INCLUDES / DEFINES                   */

#include <stdio.h>
#include <stdlib.h>

#include "SOILWAT2/include/generic.h"
#include "SOILWAT2/include/filefuncs.h"

#include "SOILWAT2/include/SW_Defines.h"
#include "SOILWAT2/include/SW_Files.h"

#include "SOILWAT2/include/SW_Weather.h"
#include "SOILWAT2/include/SW_Sky.h"
#include "rSW_Sky.h"
#include "SW_R_lib.h"

#include <R.h>
#include <Rinternals.h>
#include <Rdefines.h>


/* =================================================== */
/*             Global Function Definitions             */
/* --------------------------------------------------- */

SEXP onGet_SW_SKY(void) {
	int i;

	SW_SKY_INPUTS *v = &SoilWatRun.RunIn.SkyRunIn;
	SEXP swCloud, SW_SKY;
	SEXP Cloud;
	SEXP Cloud_names, Cloud_names_x, Cloud_names_y;
	int k = 6;
  char *x_names[] = { "SkyCoverPCT", "WindSpeed_m/s", "HumidityPCT",
    "SnowDensity_kg/m^3", "RainEvents_per_day", "ShortWR" };
  char *y_names[] = { "January", "February", "March", "April", "May", "June",
    "July", "August", "September", "October", "November", "December" };
	double *p_Cloud;

	PROTECT(swCloud = MAKE_CLASS("swCloud"));
	PROTECT(SW_SKY = NEW_OBJECT(swCloud));
	PROTECT(Cloud = allocMatrix(REALSXP, k, 12));
	p_Cloud = REAL(Cloud);
	for (i = 0; i < 12; i++) { //i=columns
		p_Cloud[0 + k * i] = v->cloudcov[i];
		p_Cloud[1 + k * i] = v->windspeed[i];
		p_Cloud[2 + k * i] = v->r_humidity[i];
		p_Cloud[3 + k * i] = v->snow_density[i];
		p_Cloud[4 + k * i] = v->n_rain_per_day[i];
		p_Cloud[5 + k * i] = v->shortWaveRad[i];
	}

	PROTECT(Cloud_names = allocVector(VECSXP, 2));
	PROTECT(Cloud_names_x = allocVector(STRSXP, k));
	for (i = 0; i < k; i++) {
		SET_STRING_ELT(Cloud_names_x, i, mkChar(x_names[i]));
	}
	PROTECT(Cloud_names_y = allocVector(STRSXP, 12));
	for (i = 0; i < 12; i++) {
		SET_STRING_ELT(Cloud_names_y, i, mkChar(y_names[i]));
	}
	SET_VECTOR_ELT(Cloud_names, 0, Cloud_names_x);
	SET_VECTOR_ELT(Cloud_names, 1, Cloud_names_y);
	setAttrib(Cloud, R_DimNamesSymbol, Cloud_names);

	SET_SLOT(SW_SKY, install("Cloud"), Cloud);

	UNPROTECT(6);
	return SW_SKY;
}

void onSet_SW_SKY(SEXP sxp_SW_SKY, LOG_INFO* LogInfo) {
	int i, k = 6;
	SW_SKY_INPUTS *v = &SoilWatRun.RunIn.SkyRunIn;
	double *p_Cloud;
	SEXP Cloud;

	PROTECT(Cloud = GET_SLOT(sxp_SW_SKY, install("Cloud")));

	// Guard against outdated objects (e.g., fewer rows, see `sw_upgrade()`)
	if (!isMatrix(Cloud) || nrows(Cloud) != k || ncols(Cloud) != MAX_MONTHS) {
		LogError(
			LogInfo,
			LOGERROR,
			"Slot 'Cloud' of class 'swCloud' must be a %d x %d matrix "
			"(consider upgrading with `sw_upgrade()`).",
			k,
			MAX_MONTHS
		);
		UNPROTECT(1);
		return; // Exit function prematurely due to error
	}

	p_Cloud = REAL(Cloud);

	for (i = 0; i < 12; i++) { //i=columns
		v->cloudcov[i] = p_Cloud[0 + k * i];
		v->windspeed[i] = p_Cloud[1 + k * i];
		v->r_humidity[i] = p_Cloud[2 + k * i];
		v->snow_density[i] = p_Cloud[3 + k * i];
		v->n_rain_per_day[i] = p_Cloud[4 + k * i];
		v->shortWaveRad[i] = p_Cloud[5 + k * i];
	}

	UNPROTECT(1);
}
