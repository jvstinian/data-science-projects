#include <stddef.h>

double mean(size_t size, double data[size]);
void pinv_extended(size_t rows, size_t cols, double f_arr[cols][rows], double rcond, double f_arr_inv_out[rows][cols], double * s_out);
void simple_lm(unsigned int nobs, unsigned int nvars, double f_arr[nvars][nobs]);

int main();
