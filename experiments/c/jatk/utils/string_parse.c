#define _POSIX_C_SOURCE 200809L
#include <stdlib.h>
#include <string.h>
#include <assert.h>
#include <string_parse.h>


/* NOTE (JS): Removing const from input (p) and output. */
char* str_find_quote(char* p, char quote_char, char escape_char){
    char* ret = p;
    while ((ret != NULL) && (*ret != '\0')) {
        ret = strchr(ret, quote_char);
        if( ret != NULL ){
            /* Then *ret == quote_char */
            if (ret == p) {
                break;
            } else if( *(ret - 1) != escape_char) {
                break;
            } else {
                ret++;
            }
        }
    }
    if ((ret != NULL) && (*ret == '\0')) {
        ret = NULL;
    }
    return ret;
}


int parse_delimited_string(char* input, char** outputs, size_t* length, size_t max_length, char delim_char, char quote_char, char escape_char) {
    size_t idx = 0;

    char* start = input;
    char* end;

    while( (start != NULL) && (idx < max_length) ) {
        if (quote_char && (*start == quote_char)) {
            start += 1;
            end = str_find_quote(start, quote_char, escape_char);
            if(end == NULL) {
                return 2;
            } else {
                /* Then *end == quote_char */
                *end = '\0';
                end++; /* Have to increment to perform next search */
                end = strchr(end, delim_char);
                if(end != NULL) {
                    /* Then *end == delim_char */
                    end++;
                }
            }
        } else {
            end = strchr(start, delim_char);
            if(end != NULL) {
                /* Then *end == delim_char */
                *end = '\0';
                end++;
            }
        }
        outputs[idx] = start;
        idx++;
        start = end;
    }
    *length = idx;
    return 0;
}

typedef struct DelimitedStringParser {
    char* copy;
    char delim_char;
    char quote_char;
    char escape_char;
    size_t capacity;
    size_t length;
    char** fields;
} DelimitedStringParser;

/* NOTE: In this version, added the max_length argument */
DelimitedStringParser* delimited_string_parser_create(const char* input, char delim_char, char quote_char, char escape_char, size_t max_length){
    size_t nchars = strlen(input);
    char* copy = (char*) malloc(nchars + 1);
    if (copy == NULL) {
        return NULL;
    }
    strcpy(copy, input);

    size_t capacity = max_length;
    /* NOTE: In this version, we simply set the capacity using the max_length argument
    size_t idx;
    for (idx = 0; idx < nchars; idx++){
        if (input[idx] == delim_char) {
            capacity += 1;
        }
    }
    */

    char** fields = (char**) malloc(capacity * sizeof(char*));
    if (fields == NULL) {
        free(copy);
        return NULL;
    }

    DelimitedStringParser* ret;
    ret = (DelimitedStringParser*) malloc(sizeof(*ret));
    *ret = (DelimitedStringParser) { copy, delim_char, quote_char, escape_char, capacity, 0u, fields };
    return ret;
}

/* NOTE: This method was created for this version */
DelimitedStringParser* delimited_string_parser_empty(char delim_char, char quote_char, char escape_char, size_t capacity)
{
    assert(capacity > 0);
    char** fields = (char**) malloc(capacity * sizeof(char*));
    if (fields == NULL) {
        return NULL;
    }

    DelimitedStringParser* ret;
    ret = (DelimitedStringParser*) malloc(sizeof(*ret));
    *ret = (DelimitedStringParser) { NULL, delim_char, quote_char, escape_char, capacity, 0u, fields };
    return ret;
}

size_t delimited_string_parser_get_field_count(const DelimitedStringParser* string_parser) {
    return string_parser->length;
}

const char* delimited_string_parser_get_field(const DelimitedStringParser* string_parser, size_t idx) {
    return string_parser->fields[idx];
}

/* NOTE: This method was created for this version */
int delimited_string_parser_set_line(DelimitedStringParser* string_parser, const char* line)
{
    if (string_parser->copy != NULL) {
        free(string_parser->copy);
        string_parser->length = 0;
    }
    string_parser->copy = strdup(line);
    string_parser->length = 0;
    if (string_parser->copy == NULL) {
        return 3;
    }
    return 0;
}

void delimited_string_parser_destroy(DelimitedStringParser* string_parser) {
    if (string_parser->copy != NULL) {
        free(string_parser->copy);
    }
    free(string_parser->fields);
    free(string_parser);
}

int delimited_string_parser_execute(DelimitedStringParser* string_parser) {
    int ret;
    ret = parse_delimited_string(
        string_parser->copy,
        string_parser->fields,
        &string_parser->length,
        string_parser->capacity,
        string_parser->delim_char, 
        string_parser->quote_char, 
        string_parser->escape_char
    );
    return ret;
}

