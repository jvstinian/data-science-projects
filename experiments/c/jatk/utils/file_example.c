#define _POSIX_C_SOURCE 200809L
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


int main(void) {
    struct DataFrame* dfp;
    struct DataField fld1 = { "Date", STRING };
    struct DataField fld2 = { "Price", FLOAT };
    struct DataSchema* schema = schema_create(2u);
    if (schema == NULL) {
        fprintf(stderr, "main: unable to create schema");
        return 1;
    }
    schema_push(&schema, fld1);
    schema_push(&schema, fld2);

    fflush(stdout);
    dfp = dataframe_read_csv(TEST_DATA_DIR "example.txt", schema);
    if (dfp == NULL) {
        fprintf(stderr, "main: could not read file into dataframe");
    } else {
        printf("Printing dataframe: \n");
        dataframe_print(dfp);
        dataframe_destroy(dfp);
    }
    schema_destroy(schema);
    return 0;
}
