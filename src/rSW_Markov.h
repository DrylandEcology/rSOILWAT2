#include <Rinternals.h> // for SEXP

/* =================================================== */
/*             Global Function Declarations            */
/* --------------------------------------------------- */
SEXP onGet_MKV(void);
void onSet_MKV(SEXP MKV, LOG_INFO* LogInfo);
SEXP onGet_MKV_prob(void);
Bool onSet_MKV_prob(SEXP MKV_prob);
SEXP onGet_MKV_conv(void);
Bool onSet_MKV_conv(SEXP MKV_conv);
SEXP rSW2_MKV_est_wgen_coeffs(
    SEXP weatherData,
    SEXP WET_limit_cm,
    SEXP type_cftemp,
    SEXP propagate_NAs,
    SEXP imputation_type,
    SEXP imputation_span,
    SEXP startYr,
    SEXP endYr
);
