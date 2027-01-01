#define _POSIX_C_SOURCE 200809L
#include <check.h>
#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <string.h>
#include <assert.h>
#include <string_parse.h>
#include <df.h>

#ifndef TEST_DATA_DIR
#define TEST_DATA_DIR "./"
#endif


START_TEST (test_read_csv)
{
    struct DataFrame* dfp;
    struct DataField fld1 = { "Date", STRING };
    struct DataField fld2 = { "Price", FLOAT };
    struct DataSchema* schema = schema_create(2u);
    ck_assert_msg(schema != NULL, "unable to create schema");

    schema_push(&schema, fld1);
    schema_push(&schema, fld2);

    dfp = dataframe_read_csv(TEST_DATA_DIR "example.txt", schema);
    ck_assert_msg(dfp != NULL, "could not read file into dataframe");

    ck_assert_uint_eq(dataframe_num_rows(dfp), 5);
    ck_assert_uint_eq(dataframe_num_cols(dfp), 2);

    dataframe_destroy(dfp);
    schema_destroy(schema);
}
END_TEST

Suite * environment_test_suite(void)
{
    Suite *s;
    TCase *tc_read_csv;

    s = suite_create("DataFrame Tests");

    tc_read_csv = tcase_create("Read example CSV");

    tcase_add_test(tc_read_csv, test_read_csv);
    suite_add_tcase(s, tc_read_csv);
    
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

