#include <stdlib.h>
#include <string.h>
#include <assert.h>
#include <csv.h>

/*
enum DataType {
    STRING,
    UINT32,
    INT32,
    UINT64,
    INT64,
    FLOAT,
    DOUBLE
};
*/

size_t datatype_sizeof(enum DataType dtype) {
    switch (dtype) {
        case STRING:
            return sizeof(char*);
        case UINT32:
        case INT32:
            return 4;
        case UINT64:
        case INT64:
            return 8;
        case FLOAT:
            return sizeof(float);
        case DOUBLE:
            return sizeof(double);
    }
}


/* Defined in the header */
/*
struct DataField {
    char* field_name;
    enum DataType dtype;
};

struct DataSchema {
    size_t capacity;
    size_t length;
    struct DataField fields[1];
};
*/

/* Data Schema */
struct DataSchema* schema_create(size_t cpty){
    if (cpty < 1) {
        cpty = 1;
    }
	struct DataSchema* ret = malloc(sizeof(struct DataSchema) + (cpty-1)*sizeof(struct DataField));
	if (ret != NULL) {
		ret->capacity = cpty;
		ret->length = 0;
	}
	return ret;
}

int schema_realloc(struct DataSchema** spp, size_t new_capacity){
    *spp = realloc(*spp, sizeof(struct DataSchema) + (new_capacity-1)*sizeof(struct DataField));
    if (*spp == NULL) {
        return -1;
    }
    (*spp)->capacity = new_capacity;
	return 0;
}

int schema_push(struct DataSchema** spp, struct DataField val){
	(*spp)->fields[(*spp)->length] = val;
	(*spp)->length++;

	if ((*spp)->length >= (*spp)->capacity) {
		/* realloc */
		int newcap = 2 * (*spp)->capacity;
		*spp = realloc(*spp, sizeof(struct DataSchema) + (newcap-1)*sizeof(struct DataField));
		if (*spp == NULL) {
			return -1;
		}
		(*spp)->capacity = newcap;
	}
	return 0;
}

size_t schema_number_of_fields(const struct DataSchema* sp){
    return sp->length;
}

enum DataType schema_get_type(const struct DataSchema* sp, size_t idx){
    assert(idx < sp->length);
    return sp->fields[idx].dtype;
}

struct DataSchema* schema_dup(struct DataSchema* sp){
    size_t cpty = sp->capacity;
    if (cpty < 1) {
        cpty = 1;
    }
	struct DataSchema* ret = malloc(sizeof(struct DataSchema) + (cpty-1)*sizeof(struct DataField));
	if (ret != NULL) {
		ret->capacity = cpty;
		ret->length = sp->length;
        memcpy(ret->fields, sp->fields, sp->length*sizeof(struct DataField));
	}
	return ret;
}

void schema_destroy(struct DataSchema* sp) {
	free(sp);
}
