/*
#define _POSIX_C_SOURCE 200809L
*/
#include <check.h>
#include <stdlib.h>
/*
#include <stdio.h>
#include <errno.h>
#include <string.h>
#include <assert.h>
*/
#include <statistics.h>


START_TEST (test_mean)
{
    double data[] = {1.0, 2.0, 3.0, 4.0, 5.0};
    double res = mean(5, data);
    
    ck_assert_double_eq_tol(res, 3.0, 1e-8);
}
END_TEST

Suite * environment_test_suite(void)
{
    Suite *s;
    TCase *tc_mean;

    s = suite_create("DataFrame Tests");

    tc_mean = tcase_create("Read example CSV");

    tcase_add_test(tc_mean, test_mean);
    suite_add_tcase(s, tc_mean);
    
    return s;
}

int main(void)
{
    int number_failed;
    Suite *s;
    SRunner *sr;

    s = environment_test_suite();
    sr = srunner_create(s);

    srunner_run_all(sr, CK_NORMAL);
    number_failed = srunner_ntests_failed(sr);
    srunner_free(sr);
    return (number_failed == 0) ? EXIT_SUCCESS : EXIT_FAILURE;
}

