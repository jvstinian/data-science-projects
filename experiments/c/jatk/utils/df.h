#ifndef INC_UTILS_CSV_H
#define INC_UTILS_CSV_H

/*
#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <string.h>
#include <assert.h>
*/
#include <stddef.h>

enum DataType {
    STRING,
    UINT32,
    INT32,
    UINT64,
    INT64,
    FLOAT,
    DOUBLE
};

size_t datatype_sizeof(enum DataType dtype);

struct DataField {
    char* field_name;
    enum DataType dtype;
};

struct DataSchema {
    size_t capacity;
    size_t length;
    struct DataField fields[1];
};

/* Data Schema */
struct DataSchema* schema_create(size_t cpty);
int schema_realloc(struct DataSchema** spp, size_t new_capacity);
int schema_push(struct DataSchema** spp, struct DataField val);
size_t schema_number_of_fields(const struct DataSchema* sp);
enum DataType schema_get_type(const struct DataSchema* sp, size_t idx);
struct DataSchema* schema_dup(struct DataSchema* sp);
void schema_destroy(struct DataSchema* sp);

#endif /* INC_UTILS_CSV_H */
