#ifndef INC_UTILS_STRING_PARSE_H
#define INC_UTILS_STRING_PARSE_H
#include <stddef.h>

char* str_find_quote(char* p, char quote_char, char escape_char);
int parse_delimited_string(char* input, char** outputs, size_t* length, size_t max_length, char delim_char, char quote_char, char escape_char);

typedef struct DelimitedStringParser DelimitedStringParser;

DelimitedStringParser* delimited_string_parser_create(const char* input, char delim_char, char quote_char, char escape_char, size_t max_length);
DelimitedStringParser* delimited_string_parser_empty(char delim_char, char quote_char, char escape_char, size_t capacity);
size_t delimited_string_parser_get_field_count(const DelimitedStringParser* string_parser);
const char* delimited_string_parser_get_field(const DelimitedStringParser* string_parser, size_t idx);
int delimited_string_parser_set_line(DelimitedStringParser* string_parser, const char* line);
void delimited_string_parser_destroy(DelimitedStringParser* string_parser);
int delimited_string_parser_execute(DelimitedStringParser* string_parser);

#endif /* INC_UTILS_STRING_PARSE_H */

