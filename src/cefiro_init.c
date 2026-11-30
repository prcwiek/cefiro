#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

extern void calculate_shear_c(int *n, double *ws1, double *ws2, double *dir,
                              double *hl, double *hh,
                              double *records, double *wsl, double *wsh,
                              double *shear);

extern void calculate_coverage_c(int *n, int *n_unique_year_month,
                                 int *month,
                                 double *signal, double *coverage);

extern void signal_summary_c(int *n, int *n_unique_year_month,
                             int *month, 
                             double *signal, double *all_records, double *valid_records,
                             double *coverage,
                             double *mean_values, double *min_values, double *max_values);

extern void extrapolate_dir_shear_c(int *n,
                                    double *ws, double *dir,
                                    double *shear,
                                    double *hl, double *he,
                                    double *ws_extrapolated);

extern void calculate_aep_c(int *n,
                            double *c, double *k,
                            double *ws, double *p,
                            double *istep,
                            double *energy);

extern void signal_summary_daily_c(int *n, int *n_unique_year_month_day,
                             int *day,
                             double *signal, double *all_records, double *valid_records,
                             double *coverage,
                             double *mean_values, double *min_values, double *max_values);


static const R_CMethodDef cMethods[] = {
  {"calculate_shear_c", (DL_FUNC) &calculate_shear_c, 10},
  {"calculate_coverage_c", (DL_FUNC) &calculate_coverage_c, 5},
  {"signal_summary_c", (DL_FUNC) &signal_summary_c, 10},
  {"extrapolate_dir_shear_c", (DL_FUNC) &extrapolate_dir_shear_c, 7},
  {"calculate_aep_c", (DL_FUNC) &calculate_aep_c, 7},
  {"signal_summary_daily_c", (DL_FUNC) &signal_summary_daily_c, 10},
  {NULL, NULL, 0}
};

void R_init_cefiro(DllInfo *dll)
{
  R_registerRoutines(dll, cMethods, NULL, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
