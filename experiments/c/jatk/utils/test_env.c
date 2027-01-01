#include <check.h>
#include <stdlib.h>


START_TEST (test_float_memset_0)
{
    float f_exp = 0.0f;
    float f_act;
    memset(&f_act, 0, sizeof(float));
    ck_assert_float_eq(f_exp, f_act);
}
END_TEST

Suite * environment_test_suite(void)
{
    Suite *s;
    TCase *tc_float_memset_0;

    s = suite_create("Environment Tests");

    tc_float_memset_0 = tcase_create("Float memset to 0");

    tcase_add_test(tc_float_memset_0, test_float_memset_0);
    suite_add_tcase(s, tc_float_memset_0);
    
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

