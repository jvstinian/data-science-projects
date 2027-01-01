#ifndef INC_UTILS_CSV_H
#define INC_UTILS_CSV_H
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
int schema_push(struct DataSchema** spp, struct DataField val);
size_t schema_number_of_fields(const struct DataSchema* sp);
enum DataType schema_get_type(const struct DataSchema* sp, size_t idx);
struct DataSchema* schema_dup(struct DataSchema* sp);
void schema_destroy(struct DataSchema* sp);

/* Dataframe */
struct DataFrame;
struct DataFrame* dataframe_create(size_t rcpty, struct DataSchema* sp);
void dataframe_destroy(struct DataFrame* dfp);
void dataframe_print(struct DataFrame* dfp);
int dataframe_header_check(struct DataFrame* dfp, DelimitedStringParser* sp);
int dataframe_parse_header(struct DataFrame* dfp, DelimitedStringParser* sp, const char* line);
int dataframe_parse_line(struct DataFrame* dfp, DelimitedStringParser* sp, size_t line_number, const char* line);
struct DataFrame* dataframe_read_file(const char* filename, struct DataSchema* sp);

#endif /* INC_UTILS_CSV_H */
