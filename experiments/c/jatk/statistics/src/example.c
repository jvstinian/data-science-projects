#include <stdio.h>
#include <statistics.h>
#include <mtwister/mtwister.h>
/*
#include <stdlib.h>
#include <string.h>
*/

int main() {
    double data[] = {1.0, 2.0, 3.0, 4.0, 5.0};
    double res = mean(5, data);
    printf("Mean: %f\n", res);
 
    size_t i;
    MTRand rng = seedRand(123);
    double data2[10000];
    for (i = 0; i < 10000; i++) {
        double urand = genRand(&rng);
        /*
        printf("Random number %lu: %f\n", i + 1, urand);
        */
        data2[i] = urand;
    }
    printf("Mean of uniformly randomly sampled data: %f\n", mean(10000, data2));
 
    double a[6*5] = {
         4.81,  1.21,  5.95, -6.98,  9.82, -5.04,
         9.23, -7.93, -7.02, -2.55, -6.41,  3.83,
        -6.80,  9.76,  8.40, -5.36, -6.00, -8.56,
         5.02,  6.09,  0.18,  0.31, -9.83,  2.34,
        -1.07,  7.04,  0.07,  4.19, -1.43,  4.53
    };
    simple_lm(6, 5, (double (*)[6]) a);

    double coefs[5] = { 1.0, 1.0, 1.0, 1.0, 1.0 };
    double xs[5][100];
    double ys[100];
    for (i = 0; i < 100; i++) {
        xs[0][i] = genRand(&rng);
        xs[1][i] = genRand(&rng);
        xs[2][i] = genRand(&rng);
        xs[3][i] = genRand(&rng);
        xs[4][i] = 1.0; /* const */
        ys[i] = xs[0][i] * coefs[0] +
                xs[1][i] * coefs[1] +
                xs[2][i] * coefs[2] +
                xs[3][i] * coefs[3] +
                xs[4][i] * coefs[4] +
                (genRand(&rng) - 0.5) / 10.0;
    }
    double pinv[100][5];
    double sv[5];
    pinv_extended(100, 5, xs, 1.0e-8, pinv, sv);
    double coefs_est[5] = { 0.0, 0.0, 0.0, 0.0, 0.0 };
    for (i = 0; i < 100; i++) {
        coefs_est[0] += pinv[i][0] * ys[i];
        coefs_est[1] += pinv[i][1] * ys[i];
        coefs_est[2] += pinv[i][2] * ys[i];
        coefs_est[3] += pinv[i][3] * ys[i];
        coefs_est[4] += pinv[i][4] * ys[i];
    }
    printf("Coefficient estimates: \n");
    for (i = 0; i < 5; i++) {
        printf("%lu: %f\n", i, coefs_est[i]);
    }

    return 0;
}
